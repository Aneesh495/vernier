# Synthetic interval ownership and critical-branch convention

## Scope

Vernier's interval analysis accepts a trace record and returns a deterministic
wall-time partition and a selected branch. This page describes the implemented
algorithm for a single rooted tree of synthetic half-open intervals
`[start, end)`, with unique span IDs and children contained within their parent.
It is an accounting convention, not proof of causality, CPU utilization,
network delay, or the effect of speeding up a real operation. Timing and parent
links alone cannot establish those facts.

The total trace duration is the maximum end minus the minimum start across
the record (with a minimum reporting denominator of one). Disconnected spans,
clock inconsistencies, cycles and ambiguous roots are outside the containment
guarantee on this page.

## Deterministic branch

Starting from the selected root, choose the direct child with greatest end
time. If several children share that endpoint, choose the earliest start;
if still tied, choose the lexicographically smallest span ID. Continue down
the selected branch until a leaf. This is a local tie-breaking convention,
not a longest-path dynamic program over arbitrary dependency edges.

The returned branch is ordered by start time and span ID. Input permutation
does not affect the result for records within the stated scope with one root.

## Wall-time partition

A leaf contributes its complete nonempty interval. For an internal node:

- The prefix before the first child and suffix after the last child retain
  the existing `compute` label, meaning no direct child covers those periods.
  That label does not establish actual CPU execution.
- The union of direct child intervals is swept in chronological order.
  A gap between disjoint covered regions is labeled `wait` and assigned to
  the parent as an **unattributed gap**. It is only unobserved wall time.
- Each child recursively contributes its own intervals. Empty intervals
  contribute no duration.

For overlapping segments, the selected branch takes precedence. Within a
priority tier, earlier segment start wins; equal starts are ordered by span
ID. The lower-priority intervals are clipped against the higher-priority
intervals, preserving exclusive pieces on both sides when necessary.

For a contained tree, each node's prefix, gap, suffix and child intervals cover
the parent interval by induction. The overlap pass preserves the union while
making the returned half-open pieces disjoint. Therefore their exact integer
durations sum to the root's length. This does not imply a causal critical path.

Example, in synthetic ticks:

| Segment | Start | End | Label |
| --- | ---: | ---: | --- |
| Parent prefix | 100 | 120 | compute |
| Left child | 120 | 200 | compute |
| Parent gap | 200 | 300 | wait |
| Right child | 300 | 420 | compute |
| Parent suffix | 420 | 500 | compute |

The sum is 400 ticks, not the 300 observed in child intervals and outer
prefix/suffix alone. The missing 100 ticks are not attributed to a child.

## Attribution and evidence

Service attribution groups the final pieces by service name, sorts names
lexicographically, and divides each exact duration by the total trace
duration for display. Sum of integer attributions equals the partition
duration; rounded percentages need not sum to exactly 100.

The native RackUnit suite uses 1,296 ordered pairs of nonempty intervals within
an eight-unit root. It checks all 10,368 unit cells against a literal
coverage oracle, with one owner per cell and a wait label only for an
uncovered interior gap. A five-node equal-finish fixture checks all 120
input permutations, including nested ownership. Existing overlapping
sibling regressions remain in the standard test suite.

No empirical speed or production latency guarantee is asserted here.

## Construction cost for deep contained chains

The decomposition threads one immutable list of segments through the tree.
Appending the descendant list at every ancestor copies all descendant list
cells repeatedly. Keeping the accumulated list as the final argument of
`append` instead copies only the current parent's new segments. For a
400-node chain with two boundary segments per internal node, the old
construction copies 159,600 list cells in its final append operations;
the revised construction copies 798. This is an analytical count of those
list operations, not a measured wall-time speedup or a bound on every
other part of the analysis. Sorting and overlap resolution still follow.

A native 400-level synthetic chain is checked against an independent
unit-cell ownership formula: 799 positive, disjoint pieces, 800 covered
cells, and exactly two ticks attributed to each level.
