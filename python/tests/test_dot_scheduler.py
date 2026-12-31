"""Tests for the pure dependency-ready DOT scheduler."""

import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

from the_edge_agent.dot_scheduler import BlockedNode, ReadyScheduler

LEVELS = [["A", "B"], ["C", "D"]]
PREDS = {"A": [], "B": [], "C": ["A"], "D": ["B"]}


def make(
    policy="prune",
    max_parallel=4,
    levels=LEVELS,
    preds=PREDS,
    skipped=(),
):
    return ReadyScheduler(
        levels, preds, max_parallel=max_parallel, policy=policy, skipped=skipped
    )


def test_dependent_starts_while_unrelated_node_still_runs():
    s = make()
    assert s.start_ready() == ["A", "B"]
    s.record("A", True)
    assert s.start_ready() == ["C"]


def test_fifth_independent_node_takes_the_first_free_slot():
    s = make(levels=[list("ABCDE")], preds={k: [] for k in "ABCDE"})
    assert s.start_ready() == list("ABCD")
    s.record("C", True)
    assert s.start_ready() == ["E"]


def test_stop_policy_starts_nothing_after_a_failure():
    s = make("stop")
    s.start_ready()
    s.record("A", False)
    assert s.start_ready() == [] and not s.finished
    s.record("B", True)
    assert s.start_ready() == [] and s.finished
    assert s.not_started() == ["C", "D"]


def test_prune_policy_blocks_only_descendants_transitively():
    s = make(levels=LEVELS + [["E"]], preds={**PREDS, "E": ["C"]})
    s.start_ready()
    s.record("A", False)
    s.record("B", True)
    assert s.start_ready() == ["D"]
    assert s.take_blocked() == [
        BlockedNode("C", ("A",), ("failed",)),
        BlockedNode("E", ("C",), ("blocked",)),
    ]
    assert s.take_blocked() == []


def test_legacy_policy_continues_past_a_failure():
    s = make("legacy")
    s.start_ready()
    s.record("A", False)
    assert s.start_ready() == ["C"]


def test_skipped_nodes_satisfy_dependencies():
    s = make(skipped=["A", "B"])
    assert s.start_ready() == ["C", "D"]
    assert s.outcomes["A"] == "resume-skipped"


def test_rejects_invalid_max_parallel():
    with pytest.raises(ValueError):
        make(max_parallel=0)


def test_record_rejects_inactive_node():
    s = make()
    with pytest.raises(ValueError):
        s.record("A", True)
    s.start_ready()
    s.record("A", True)
    with pytest.raises(ValueError):
        s.record("A", True)


@settings(max_examples=300, deadline=None)
@given(data=st.data())
def test_random_dags_respect_order_capacity_and_terminate(data):
    size = data.draw(st.integers(0, 12), label="size")
    nodes = [f"N{i}" for i in range(size)]
    preds = {n: [] for n in nodes}
    for high in range(size):
        for low in range(high):
            if data.draw(st.booleans(), label=f"edge {low}->{high}"):
                preds[nodes[high]].append(nodes[low])
    depth = {}
    for n in nodes:
        depth[n] = 1 + max((depth[p] for p in preds[n]), default=-1)
    levels = [
        [n for n in nodes if depth[n] == d]
        for d in range(max(depth.values(), default=-1) + 1)
    ]
    max_parallel = data.draw(st.integers(1, 5), label="max_parallel")
    policy = data.draw(st.sampled_from(["stop", "prune", "legacy"]), label="policy")
    success = {n: data.draw(st.booleans(), label=f"success {n}") for n in nodes}

    s = make(policy, max_parallel=max_parallel, levels=levels, preds=preds)
    active, run, blocked = [], [], []
    failed = False
    while True:
        started = s.start_ready()
        if policy == "stop" and failed:
            assert started == []
        for n in started:
            assert n not in run
            assert all(p in s.outcomes for p in preds[n])
            if policy == "prune":
                assert all(s.outcomes[p] == "succeeded" for p in preds[n])
        active += started
        run += started
        assert len(active) <= max_parallel
        if not active:
            break
        assert not s.finished
        node = data.draw(st.sampled_from(active), label="complete")
        active.remove(node)
        s.record(node, success[node])
        failed = failed or not success[node]
        blocked += [b.node_id for b in s.take_blocked()]

    assert s.finished
    not_started = s.not_started()
    assert sorted(run + blocked + not_started) == sorted(nodes)


def test_start_ready_limit_leaves_the_other_ready_nodes_unstarted():
    s = make("stop")
    assert s.start_ready(limit=1) == ["A"]
    s.record("A", False)
    assert s.start_ready(limit=1) == [] and s.finished
    assert s.not_started() == ["B", "C", "D"]


def test_start_ready_limit_does_not_exceed_the_free_slots():
    s = make(max_parallel=1)
    assert s.start_ready(limit=2) == ["A"]
    assert s.start_ready(limit=2) == []
