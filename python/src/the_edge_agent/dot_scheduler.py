"""Pure dependency-ready scheduling for DOT graphs.

Decides which nodes to launch; it does no I/O. A node starts as soon as its
predecessors finish, instead of waiting for its whole topological wave.
"""

from dataclasses import dataclass
from typing import Collection, Literal, Mapping, Sequence

FailurePolicy = Literal["stop", "prune", "legacy"]


@dataclass(frozen=True)
class BlockedNode:
    """A node that cannot run because of its predecessors."""

    node_id: str
    predecessors: tuple[str, ...]  # the unsafe ones only
    outcomes: tuple[str, ...]  # same order as predecessors


class ReadyScheduler:
    """Tracks node outcomes and picks the next nodes to launch.

    Failure policies: ``stop`` starts nothing after the first failure,
    ``prune`` blocks every descendant of a failure, and ``legacy`` treats a
    failed predecessor as finished.
    """

    def __init__(
        self,
        levels: Sequence[Sequence[str]],
        predecessors: Mapping[str, Sequence[str]],
        *,
        max_parallel: int,
        policy: FailurePolicy,
        skipped: Collection[str] = (),
    ) -> None:
        if max_parallel < 1:
            raise ValueError(f"max_parallel must be at least 1, got {max_parallel}")
        # Topological order: a node always follows its predecessors.
        self._order = [node for level in levels for node in level]
        self._predecessors = predecessors
        self._max_parallel = max_parallel
        self._policy = policy
        self._active: set[str] = set()
        self._newly_blocked: list[BlockedNode] = []
        # succeeded | failed | blocked | resume-skipped
        self.outcomes: dict[str, str] = {
            node: "resume-skipped" for node in self._order if node in skipped
        }

    def start_ready(self, limit: int | None = None) -> list[str]:
        """Return the nodes to launch now, at most ``limit``, and mark them active."""
        free = self._max_parallel - len(self._active)
        if limit is not None:
            free = min(free, limit)
        started = self._ready()[:free]
        self._active.update(started)
        return started

    def record(self, node_id: str, success: bool) -> None:
        """Record the result of an active node."""
        if node_id not in self._active:
            raise ValueError(f"node is not active: {node_id}")
        self._active.remove(node_id)
        self.outcomes[node_id] = "succeeded" if success else "failed"
        if not success and self._policy == "prune":
            self._block_descendants()

    def take_blocked(self) -> list[BlockedNode]:
        """Return the nodes blocked since the last call."""
        blocked, self._newly_blocked = self._newly_blocked, []
        return blocked

    def not_started(self) -> list[str]:
        """Return, in plan order, the nodes that never started and are not blocked."""
        return [
            node
            for node in self._order
            if node not in self.outcomes and node not in self._active
        ]

    @property
    def finished(self) -> bool:
        """True when nothing is active and nothing can start."""
        return not self._active and not self._ready()

    def _ready(self) -> list[str]:
        if self._policy == "stop" and "failed" in self.outcomes.values():
            return []
        done = {"succeeded", "resume-skipped"}
        if self._policy == "legacy":
            done.add("failed")
        return [
            node
            for node in self.not_started()
            if all(
                self.outcomes.get(pred) in done
                for pred in self._predecessors.get(node, ())
            )
        ]

    def _block_descendants(self) -> None:
        # One pass in topological order reaches every transitive descendant.
        for node in self.not_started():
            unsafe = tuple(
                pred
                for pred in self._predecessors.get(node, ())
                if self.outcomes.get(pred) in ("failed", "blocked")
            )
            if unsafe:
                self.outcomes[node] = "blocked"
                self._newly_blocked.append(
                    BlockedNode(node, unsafe, tuple(self.outcomes[p] for p in unsafe))
                )
