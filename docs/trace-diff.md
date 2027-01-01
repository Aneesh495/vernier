# Parent-scoped structural trace comparison

Vernier compares two observed span forests, without assuming span IDs are
shared across different requests. Within each pair of matched parents, group
direct children by the exact tuple (service, operation, span kind). Sort
each group by start time, end time, then lexical span ID. Pair the first
occurrence in one group with the first in the other, and so on. Compare the
children of a pair recursively. Unpaired children and all their descendants
are added or removed, even if a similar operation exists elsewhere.

The comparison uses the same rule at a virtual root for explicitly rooted
spans. An orphan (its parent is absent) has unknown context and is retained
as unmatched with its descendants. Duplicate IDs and parent cycles make
this structural interpretation ambiguous, so the API rejects them rather
than silently inventing a result.

If d_a and d_b are the two nonnegative span durations, the absolute change
is exactly d_b - d_a. The displayed ratio is d_b / d_a when d_a > 0 and
unavailable (#f) for a zero baseline. These are duration differences of
the observed spans, not a causal latency attribution.

Within each forest, graph construction and traversal visit each span and
its known-parent edge once. Sibling group sorting costs at most
O(n log n) comparisons for n spans, with O(n) graph and result storage.
The matching rule is deterministic over input permutations with fixed
timestamps and IDs. It is ordinal alignment, not a minimum-edit-distance
or sequence alignment algorithm: inserting an earlier repeated sibling
can shift subsequent pairings. No production tracing claim is inferred.

Native tests exercise crossed same-name operations under distinct parents,
unmatched subtrees, repeated siblings, zero-baseline ratios, all 120
permutations of a five-span input, orphan contexts, different kinds, duplicate
IDs and cycles. The existing critical interval partition tests remain
independent.
