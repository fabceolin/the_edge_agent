"""Harness-agnostic CLI resolution for BMAD workflows and batch review.

Separates a harness specification into two orthogonal parts:

- ``family``: the CLI protocol / flag contract and default model-routing
  tables (``"agy"``, ``"claude"``, ``"codex"``).
- ``command``: the actual executable or wrapper script to invoke (e.g.
  ``"claude"``, ``"claude-b"``, ``"/home/ubuntu/.local/bin/claude-b"``,
  ``"codex-work"``, ``"agy-beta"``, or an arbitrary wrapper via
  ``"<family>:<command>"`` such as ``"claude:/opt/bin/my-wrapper"``).

This lets operators switch accounts, CLI wrappers, or custom binaries
(e.g. ``dev_harness: "claude-b"``, ``review_fallback_harness: "claude-b"``,
``batch_review_providers: ["claude", "claude-b"]``) without editing workflow
YAML files or duplicating ``settings.shell_providers`` blocks.
"""

from __future__ import annotations

import os
import re
from dataclasses import dataclass

SUPPORTED_HARNESS_FAMILIES: frozenset[str] = frozenset({"agy", "claude", "codex"})

DEFAULT_DEV_MODELS: dict[str, str] = {
    "agy": "gemini-4-neon-xhigh",
    "claude": "claude-opus-5",
    "codex": "gpt-5.6-sol",
}

DEFAULT_REVIEW_MODELS: dict[str, str] = {
    "agy": "claude-opus-5-5-high",
    "claude": "claude-opus-5",
    "codex": "gpt-5.6-sol",
}

_WRAPPER_SUFFIXES = (".exe", ".cmd", ".bat", ".sh")


@dataclass(frozen=True)
class HarnessSpec:
    """Resolved CLI harness specification."""

    family: str
    command: str
    raw: str

    @property
    def is_custom_command(self) -> bool:
        return self.command != self.family

    def label(self) -> str:
        return self.command


def _infer_family_from_executable(value: str) -> str | None:
    """Infer a canonical harness family from an executable name or path."""
    cleaned = value.strip()
    if not cleaned:
        return None
    base = os.path.basename(cleaned.replace("\\", "/")).lower()
    for suffix in _WRAPPER_SUFFIXES:
        if base.endswith(suffix) and len(base) > len(suffix):
            base = base[: -len(suffix)]
            break
    if base in SUPPORTED_HARNESS_FAMILIES:
        return base
    for family in ("agy", "claude", "codex"):
        if re.match(rf"^{family}(?:[-_.].+|\d.*)$", base):
            return family
    return None


def resolve_harness(
    raw: str | HarnessSpec | None = None,
    *,
    command: str = "",
    default_family: str = "agy",
    field_name: str = "harness",
) -> HarnessSpec:
    """Resolve a harness string into ``HarnessSpec(family, command, raw)``.

    Accepted forms for ``raw``:
    - Empty / ``None``: defaults to ``default_family`` (or infers family from
      ``command`` if ``command`` matches a known family prefix).
    - Canonical family: ``"agy"``, ``"claude"``, ``"codex"``.
    - Wrapper or path matching a family prefix: ``"claude-b"``, ``"claude_work"``,
      ``"codex2"``, ``"/home/ubuntu/.local/bin/claude-b"``, ``"agy-beta"``.
    - Explicit ``"<family>:<command>"`` syntax for arbitrary binary names:
      ``"claude:my-wrapper"``, ``"codex:/opt/bin/openai-cli"``.

    Passing a non-empty ``command`` overrides the resolved executable binary
    while preserving ``family``.

    Raises ``ValueError`` (fail-closed) for unrecognized harnesses.
    """
    default_fam = str(default_family or "agy").strip().lower()
    if default_fam not in SUPPORTED_HARNESS_FAMILIES:
        raise ValueError(
            f"default_family inválido: {default_family!r}; "
            "use 'agy', 'claude' ou 'codex'"
        )

    cmd_override = str(command or "").strip()

    if isinstance(raw, HarnessSpec):
        if cmd_override and cmd_override != raw.command:
            return HarnessSpec(
                family=raw.family,
                command=cmd_override,
                raw=raw.raw,
            )
        return raw

    raw_str = str(raw or "").strip()
    if not raw_str:
        if cmd_override:
            inferred = _infer_family_from_executable(cmd_override) or default_fam
            return HarnessSpec(family=inferred, command=cmd_override, raw=cmd_override)
        return HarnessSpec(family=default_fam, command=default_fam, raw=default_fam)

    # Explicit "<family>:<command>" form (ignoring Windows drive prefixes like "C:\...").
    if ":" in raw_str:
        prefix, rest = raw_str.split(":", 1)
        prefix_clean = prefix.strip().lower()
        rest_clean = rest.strip()
        is_windows_drive = len(prefix.strip()) == 1 and prefix.strip().isalpha() and rest.startswith(("\\", "/"))
        if not is_windows_drive:
            if prefix_clean in SUPPORTED_HARNESS_FAMILIES:
                if not rest_clean:
                    raise ValueError(
                        f"{field_name} inválido: {raw!r}; informe o executável após '{prefix_clean}:'"
                    )
                resolved_cmd = cmd_override or rest_clean
                return HarnessSpec(
                    family=prefix_clean,
                    command=resolved_cmd,
                    raw=raw_str,
                )
            raise ValueError(
                f"{field_name} inválido: {raw!r}; família '{prefix.strip()}' não suportada "
                "(use 'agy', 'claude', 'codex', um wrapper como 'claude-b' ou '<família>:<binário>')"
            )

    raw_lower = raw_str.lower()
    if raw_lower in SUPPORTED_HARNESS_FAMILIES:
        resolved_cmd = cmd_override or raw_lower
        return HarnessSpec(family=raw_lower, command=resolved_cmd, raw=raw_lower)

    inferred = _infer_family_from_executable(raw_str)
    if inferred is not None:
        resolved_cmd = cmd_override or raw_str
        return HarnessSpec(family=inferred, command=resolved_cmd, raw=raw_str)

    raise ValueError(
        f"{field_name} inválido: {raw!r}; use 'agy', 'claude', 'codex', "
        "um wrapper com esse prefixo (ex.: 'claude-b') ou '<família>:<binário>'"
    )


def default_dev_model(raw: str | HarnessSpec | None = None, *, default_family: str = "agy") -> str:
    """Return the default development/orchestration model for a harness."""
    spec = resolve_harness(raw, default_family=default_family, field_name="dev_harness")
    return DEFAULT_DEV_MODELS[spec.family]


def default_review_model(raw: str | HarnessSpec | None = None, *, default_family: str = "agy") -> str:
    """Return the default adversarial review model for a harness."""
    spec = resolve_harness(raw, default_family=default_family, field_name="review_harness")
    return DEFAULT_REVIEW_MODELS[spec.family]
