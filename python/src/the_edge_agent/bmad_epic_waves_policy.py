"""Política de review do workflow bmad-epic-waves (módulo puro).

O padrão é revisar no fim do épico (``batch_end``) e adiar a suíte completa.
Quem passa ``max_review_cycles`` ou ``review_handoff`` sem ``review_mode``
continua em ``per_story``: em ``batch_end`` esses valores seriam ignorados sem
aviso.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any, Mapping

REVIEW_MODES = ("per_story", "batch_end")
_PER_STORY_FIELDS = ("max_review_cycles", "review_handoff")


def parse_flag(value: Any, default: bool, name: str) -> bool:
    """Lê um booleano da entrada. ``None`` e texto vazio contam como ausentes.

    ``bool("false")`` é verdadeiro, então um texto só vale quando é reconhecido.
    """
    if isinstance(value, str):
        text = value.strip().lower()
        if text in ("true", "1", "yes", "sim"):
            return True
        if text in ("false", "0", "no", "não", "nao"):
            return False
        if text:
            raise ValueError(f"{name} inválido: {value!r}; use true ou false")
        return default
    return default if value is None else bool(value)


@dataclass(frozen=True)
class ReviewPolicy:
    review_mode: str
    defer_tests: bool
    reason: str
    ignored_fields: tuple[str, ...]


def resolve_review_policy(state: Mapping[str, Any]) -> ReviewPolicy:
    """Resolve ``review_mode`` e ``defer_tests`` a partir da entrada do usuário.

    Uma chave com valor ``None`` ou texto vazio conta como ausente.
    """
    requested = str(state.get("review_mode") or "").strip().lower()
    provided = tuple(f for f in _PER_STORY_FIELDS if state.get(f) not in (None, ""))
    ignored: tuple[str, ...] = ()

    if requested:
        if requested not in REVIEW_MODES:
            raise ValueError(
                f"review_mode inválido: {state.get('review_mode')!r}; use 'per_story' ou 'batch_end'"
            )
        mode = requested
        reason = "review_mode informado na entrada"
        if mode == "batch_end":
            ignored = provided
    elif provided:
        mode = "per_story"
        reason = f"entrada sem review_mode, mas com {', '.join(provided)}"
    else:
        mode = "batch_end"
        reason = "padrão: review no fim do épico"

    defer_tests = parse_flag(state.get("defer_tests"), mode == "batch_end", "defer_tests")
    return ReviewPolicy(mode, defer_tests, reason, ignored)
