"""
Unit test suite for Vernier Python client SDK.
"""

import json
import unittest
from unittest.mock import patch
from vernier.sdk.python.vernier_client import VernierTracer, Span


class TestVernierPythonSDK(unittest.TestCase):

    def setUp(self):
        self.tracer = VernierTracer(service_name="payment-processor", disabled=True)

    def tearDown(self):
        self.tracer.close()

    def test_single_span_lifecycle(self):
        with self.tracer.span("charge_card", attributes={"amount": 49.99}) as s:
            self.assertEqual(s.name, "charge_card")
            self.assertEqual(s.service_name, "payment-processor")
            self.assertEqual(len(s.trace_id), 32)
            self.assertEqual(len(s.span_id), 16)
            self.assertIsNone(s.parent_id)
            self.assertEqual(s.attributes["amount"], 49.99)
            s.add_event("card_authorized", {"gateway": "stripe"})

        self.assertEqual(s.status_code, "OK")
        self.assertGreaterEqual(s.duration, 0)
        self.assertEqual(len(s.events), 1)

        d = s.to_dict()
        self.assertEqual(d["name"], "charge_card")
        self.assertEqual(d["status_code"], "ok")

    def test_finishing_twice_keeps_first_timestamp_and_exports_once(self):
        # Turn on queuing without starting the background worker or a network call.
        self.tracer.disabled = False
        self.addCleanup(setattr, self.tracer, "disabled", True)
        send = patch.object(self.tracer, "_send_batch")
        send.start()
        self.addCleanup(send.stop)
        with patch("vernier.sdk.python.vernier_client._current_time_nanos",
                   side_effect=[100, 130, 180]):
            item = self.tracer.start_span("once")
            self.tracer.finish_span(item, "ERROR", "first result")
            self.tracer.finish_span(item, "OK", "ignored")
        self.assertEqual(item.end_time, 130)
        self.assertEqual(item.duration, 30)
        self.assertEqual(item.status_code, "ERROR")
        self.assertEqual(item.status_message, "first result")
        self.assertEqual(self.tracer._queue.qsize(), 1)
        self.assertIs(self.tracer._queue.get_nowait(), item)

    def test_concurrent_finishing_exports_exactly_once(self):
        import threading
        self.tracer.disabled = False
        self.addCleanup(setattr, self.tracer, "disabled", True)
        item = self.tracer.start_span("concurrent")
        first_clock = threading.Event()
        second_clock = threading.Event()
        def clock():
            if threading.current_thread().name == "first-finisher":
                first_clock.set()
                second_clock.wait(0.2)
                return item.start_time + 10
            second_clock.set()
            return item.start_time + 20

        with patch("vernier.sdk.python.vernier_client._current_time_nanos", side_effect=clock):
            first = threading.Thread(name="first-finisher", target=self.tracer.finish_span,
                                     args=(item, "ERROR", "first"))
            second = threading.Thread(name="second-finisher", target=self.tracer.finish_span,
                                      args=(item, "OK", "second"))
            first.start()
            self.assertTrue(first_clock.wait(1))
            second.start()
            first.join(2)
            second.join(2)
        self.assertFalse(first.is_alive() or second.is_alive())
        self.assertEqual(self.tracer._queue.qsize(), 1)
        self.assertIs(self.tracer._queue.get_nowait(), item)
        self.assertEqual(item.duration, 10)
        self.assertEqual(item.status_message, "first")

    def test_flush_keeps_valid_spans_when_attributes_cannot_be_encoded(self):
        self.tracer.disabled = False
        self.addCleanup(setattr, self.tracer, "disabled", True)
        with self.tracer.span("first", attributes={"count": 2}):
            pass
        with self.tracer.span("not-json", attributes={"value": object()}):
            pass
        with self.tracer.span("not-finite", attributes={"value": float("nan")}):
            pass
        with self.tracer.span("last"):
            pass

        with patch("vernier.sdk.python.vernier_client.urllib.request.urlopen") as request:
            request.return_value.__enter__.return_value.status = 202
            with self.assertLogs("vernier", level="WARNING") as warnings:
                self.tracer.flush()
            self.assertEqual(len(warnings.output), 1)
            self.assertIn("2 Vernier spans", warnings.output[0])
            self.assertEqual(request.call_count, 1)
            payload = json.loads(request.call_args.args[0].data)
        self.assertEqual([span["name"] for span in payload], ["first", "last"])
        self.assertEqual(payload[0]["attributes"]["count"], 2)

    def test_flush_passes_the_caller_timeout_to_the_collector(self):
        self.tracer.disabled = False
        self.tracer.finish_span(self.tracer.start_span("bounded"))
        with patch("vernier.sdk.python.vernier_client.urllib.request.urlopen") as request:
            request.return_value.__enter__.return_value.status = 202
            self.tracer.flush(timeout_sec=0.125)
            self.assertEqual(request.call_args.kwargs["timeout"], 0.125)
            self.assertEqual(json.loads(request.call_args.args[0].data)[0]["name"], "bounded")

    def test_invalid_flush_timeout_leaves_queued_spans_available(self):
        self.tracer.disabled = False
        self.tracer.finish_span(self.tracer.start_span("kept"))
        with patch("vernier.sdk.python.vernier_client.urllib.request.urlopen") as request:
            request.return_value.__enter__.return_value.status = 202
            for invalid in (False, None, 0, -1, float("nan"), float("inf")):
                with self.subTest(timeout=invalid), self.assertRaisesRegex(ValueError, "timeout_sec"):
                    self.tracer.flush(timeout_sec=invalid)
            request.assert_not_called()
            self.tracer.flush()
            self.assertEqual(request.call_args.kwargs["timeout"], 3.0)
            self.assertEqual(json.loads(request.call_args.args[0].data)[0]["name"], "kept")

    def test_nested_span_context_propagation(self):
        with self.tracer.span("root_checkout") as root:
            self.assertIsNone(root.parent_id)
            with self.tracer.span("verify_funds") as child1:
                self.assertEqual(child1.trace_id, root.trace_id)
                self.assertEqual(child1.parent_id, root.span_id)
                with self.tracer.span("query_db") as grandchild:
                    self.assertEqual(grandchild.trace_id, root.trace_id)
                    self.assertEqual(grandchild.parent_id, child1.span_id)

    def test_exception_status_capture(self):
        with self.assertRaises(ValueError):
            with self.tracer.span("risky_operation") as s:
                raise ValueError("Insufficient balance")

        self.assertEqual(s.status_code, "ERROR")
        self.assertEqual(s.status_message, "Insufficient balance")
        self.assertEqual(s.attributes["error.type"], "ValueError")

    def test_traceparent_injection_replaces_stale_case_variants(self):
        carrier = {"TraceParent": "stale", "TRACEPARENT": "also stale",
                   "tracestate": "vendor=value", "Accept": "application/json"}
        with self.tracer.span("outbound") as span:
            self.tracer.inject_w3c(carrier)
            self.assertEqual(carrier, {
                "traceparent": f"00-{span.trace_id}-{span.span_id}-01",
                "tracestate": "vendor=value", "Accept": "application/json",
            })

    def test_w3c_traceparent_injection_and_extraction(self):
        carrier = {}
        with self.tracer.span("external_call") as s:
            self.tracer.inject_w3c(carrier, s)
            self.assertIn("traceparent", carrier)
            self.assertTrue(carrier["traceparent"].startswith("00-"))

        tid, pid = self.tracer.extract_w3c(carrier)
        self.assertEqual(tid, s.trace_id)
        self.assertEqual(pid, s.span_id)

    def test_w3c_header_name_is_case_insensitive(self):
        trace, parent = "1" * 32, "2" * 16
        for key in ("traceparent", "Traceparent", "TraceParent", "TRACEPARENT"):
            with self.subTest(header_name=key):
                self.assertEqual(
                    self.tracer.extract_w3c({key: f"00-{trace}-{parent}-01"}),
                    (trace, parent),
                )

    def test_w3c_duplicate_case_variants_are_ambiguous(self):
        first = f"00-{'1' * 32}-{'2' * 16}-01"
        second = f"00-{'3' * 32}-{'4' * 16}-01"
        for carrier in (
            {"traceparent": first, "Traceparent": second},
            {"TRACEPARENT": first, "TraceParent": first},
            {"traceparent": "", "TraceParent": second},
        ):
            with self.subTest(carrier=carrier):
                self.assertEqual(self.tracer.extract_w3c(carrier), (None, None))

    def test_w3c_invalid_v00_context_is_ignored(self):
        trace, parent = "1" * 32, "2" * 16
        for header in (
            f"00-{'0' * 32}-{parent}-01",
            f"00-{trace}-{'0' * 16}-01",
            f"00-{'g' * 32}-{parent}-01",
            f"00-{trace}-{parent}-0z",
            f"00-{trace}-{parent}-01-extra",
            f"ff-{trace}-{parent}-01",
        ):
            with self.subTest(header=header):
                self.assertEqual(self.tracer.extract_w3c({"traceparent": header}), (None, None))

    def test_w3c_future_version_reads_known_fields(self):
        trace, parent = "1" * 32, "2" * 16
        self.assertEqual(
            self.tracer.extract_w3c({"Traceparent": f"01-{trace}-{parent}-00-extra"}),
            (trace, parent),
        )


if __name__ == "__main__":
    unittest.main()
