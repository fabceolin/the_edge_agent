"""Epic closure for the BMAD epic-waves example workflow.

One run can work on several epics. This module decides in code which of them are
complete, checks the retrospective document that the agent reports, and writes
``done`` for the complete epics only. The text of the agent never selects an epic.
"""

from __future__ import annotations

import re
import subprocess
from collections.abc import Collection, Mapping, Sequence
from dataclasses import dataclass
from datetime import date
from pathlib import Path
from typing import Any

import yaml

from the_edge_agent.bmad_epic_waves_batch_review import REDACTED
from the_edge_agent.bmad_epic_waves_integrate import mark_stories_done


def _git(repo: str | Path, *args: str) -> subprocess.CompletedProcess[str]:
    # A hook can print bytes that are not UTF-8.
    return subprocess.run(
        ["git", *args], cwd=repo, capture_output=True, encoding="utf-8", errors="replace", check=False
    )


# --------------------------------------------------------------------------
# decision
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class EpicClosure:
    """Each requested epic is in exactly one of the three fields."""

    closed: tuple[str, ...]  # epic keys that close now, in input order
    already_closed: tuple[str, ...]  # epic and retrospective already done
    # Epic key -> stories that keep it open. Empty when no story does: the suite
    # is red, the final review halted, or the epic has no story in the file.
    pending: dict[str, tuple[str, ...]]


def _status(value: Any) -> str:
    if isinstance(value, Mapping):
        value = value.get("status")
    return str(value or "").strip().lower()


def _belongs(story_key: str, epic_num: str) -> bool:
    # The whole first segment, as in discover_epic: epic 1 never matches 11-1-c.
    return story_key.split("-", 1)[0] == epic_num


def epic_story_statuses(development_status: Mapping[str, Any], epic_num: str) -> dict[str, str]:
    """Return ``{story_key: status}`` for every story of the epic, in file order."""
    return {
        str(key): _status(value)
        for key, value in development_status.items()
        if _belongs(str(key), epic_num)
    }


def compute_epic_closure(
    development_status: Mapping[str, Any],
    epic_nums: Sequence[str],
    *,
    unintegrated: Collection[str],
    suite_green: bool,
    review_halted: bool = False,
) -> EpicClosure:
    """Split the epics into the ones that close now, the closed ones and the open ones.

    An epic closes when it has stories in the file, all of them are ``done``, none is
    in ``unintegrated``, the suite is green and the final review did not halt. Stories
    outside the run count too.
    """
    closed: list[str] = []
    already_closed: list[str] = []
    pending: dict[str, tuple[str, ...]] = {}
    for num in dict.fromkeys(str(n) for n in epic_nums):
        epic_key = f"epic-{num}"
        if all(
            _status(development_status.get(key)) == "done"
            for key in (epic_key, f"{epic_key}-retrospective")
        ):
            already_closed.append(epic_key)
            continue
        stories = epic_story_statuses(development_status, num)
        blocking = [k for k, status in stories.items() if status != "done" or k in unintegrated]
        blocking += sorted(k for k in unintegrated if k not in stories and _belongs(k, num))
        if stories and not blocking and suite_green and not review_halted:
            closed.append(epic_key)
        else:
            pending[epic_key] = tuple(blocking)
    return EpicClosure(tuple(closed), tuple(already_closed), pending)


def closure_inputs(
    development_status: Mapping[str, Any],
    *,
    unintegrated: Collection[str],
    suite_green: bool,
    review_halted: bool,
) -> dict[str, Any]:
    """Return the inputs of the decision as plain data, for ``recheck_epic_closure``."""
    return {
        "development_status": {str(k): _status(v) for k, v in development_status.items()},
        "unintegrated": sorted(unintegrated),
        "suite_green": suite_green,
        "review_halted": review_halted,
    }


def recheck_epic_closure(
    repo: str | Path,
    sprint_status_rel: str,
    epic_nums: Sequence[str],
    closed: Sequence[str],
    inputs: Mapping[str, Any] | None,
) -> tuple[list[str], list[str]]:
    """Read the status file again and return ``(epics that can still close, problems)``.

    The retrospective agent runs for a long time after the decision. If a status of an
    epic of this run changed since then, no epic closes and each problem names one
    changed key. The file stays as it is, because the edit can belong to the user.
    A change in any other epic is ignored: another session can run in parallel.
    """
    if not inputs:
        return [], ["não há registro dos status anteriores à retrospectiva"]
    try:
        text = (Path(repo) / sprint_status_rel).read_text(encoding="utf-8")
        current = _parse(text)[1]
        after = {str(k): _status(v) for k, v in current.items()}
    except Exception as exc:  # noqa: BLE001 - an unreadable file proves nothing
        return [], [f"não foi possível ler {sprint_status_rel}: {exc}"]
    before = inputs["development_status"]
    own = {f"epic-{n}{suffix}" for n in epic_nums for suffix in ("", "-retrospective")}
    changed = [
        f"{key}: {before.get(key, 'ausente')} -> {after.get(key, 'ausente')}"
        for key in dict.fromkeys([*before, *after])
        if before.get(key) != after.get(key)
        and (key in own or any(_belongs(key, str(n)) for n in epic_nums))
    ]
    if changed:
        return [], changed
    now = compute_epic_closure(
        after,
        epic_nums,
        unintegrated=inputs["unintegrated"],
        suite_green=inputs["suite_green"],
        review_halted=inputs["review_halted"],
    )
    return [key for key in closed if key in now.closed], []


def next_run_arg(epic_keys: Collection[str]) -> str:
    """Return the explicit ``arg`` (``1,11``) that selects these epics in the next run.

    ``arg: all`` skips an epic without a candidate story, so it never closes an epic
    whose stories are all ``done``.
    """
    nums = {key.removeprefix("epic-") for key in epic_keys}
    return ",".join(sorted((n for n in nums if n.isdigit()), key=int))


def halted_review_steps(review: Mapping[str, Any], report_path: str, next_arg: str) -> str:
    """Return what the user must do after a final review that halted or left stories pending.

    Those stories are still in ``review``. Writing ``done`` by hand would skip the
    verdict that they need.
    """
    report = report_path or "(relatório do batch review)"
    command = str(review.get("rerun_command") or "")
    lines = [f"  Resolva o que o relatório mostra ({report}) e repita o review."]
    if command:
        lines += ["  Comando para repetir o review:", command]
        if REDACTED in command:
            lines.append(f"  Preencha o valor trocado por {REDACTED} antes de executar.")
    else:
        lines.append(
            '  O comando está na seção "Repetir o Review" do relatório. Se ela não existir, monte o comando '
            "com as opções de: python -m the_edge_agent.bmad_epic_waves_batch_review --help"
        )
    lines.append(
        "  Não grave 'done' à mão: isso pula essa verificação e pode fechar o épico com o problema aberto."
    )
    rerun = f'use arg: "{next_arg}" ("all" pula épicos sem story candidata)' if next_arg else "execute o workflow de novo"
    ending = "sem interrupção" if review.get("halt_reason") else "sem stories pendentes"
    lines.append(f"  Só depois de um review que termina {ending}, {rerun} para fechar o que estiver completo.")
    return "\n".join(lines)


# --------------------------------------------------------------------------
# retrospective document
# --------------------------------------------------------------------------


def retro_document_path(repo: str | Path, artifacts_dir: str, epic_key: str) -> str:
    """Return a path relative to ``repo`` for the document that no file uses yet."""
    base = f"{epic_key}-retro-{date.today().isoformat()}"
    name, count = f"{base}.md", 1
    while (Path(repo) / artifacts_dir / name).exists():
        count += 1
        name = f"{base}-{count}.md"
    return (Path(artifacts_dir) / name).as_posix()


def resolve_retro_document(
    repo: str | Path,
    output: str,
    *,
    sprint_status_rel: str = "",
    artifacts_dir: str = "",
    epic_key: str = "",
    since: str = "",
) -> tuple[str, str]:
    """Return ``(path relative to repo, "")``, or ``("", reason)`` without a valid document.

    The path in the last ``RETRO_DONE:`` line is only a claim. It must resolve to a
    file inside the repo that is committed in HEAD without later changes. It is never
    the status file, and it is inside ``artifacts_dir`` when that is set.

    With ``epic_key``, it must also be the retrospective of this run: "retro" is in the
    name, and the name has ``epic_key`` or the file changed after the commit ``since``.
    """
    claims = re.findall(r"RETRO_DONE:[ \t]*([^\r\n]*)", output or "")
    claim = claims[-1].strip(" \t*`\"'") if claims else ""
    if not claim:
        return "", "a saída do agente não tem a linha RETRO_DONE: <path>"
    root = Path(repo).resolve()
    try:
        path = (root / claim).resolve()
        if not path.is_relative_to(root):
            return "", f"o documento {claim} está fora do repositório"
        if not path.is_file():
            return "", f"o documento {claim} não existe"
        if sprint_status_rel and path == (root / sprint_status_rel).resolve():
            return "", f"{claim} é o arquivo de status, não um documento"
        if artifacts_dir and not path.is_relative_to((root / artifacts_dir).resolve()):
            return "", f"o documento {claim} está fora de {artifacts_dir}"
    except (OSError, RuntimeError, ValueError) as exc:
        return "", f"o caminho {claim!r} é inválido: {exc}"
    rel = path.relative_to(root).as_posix()
    if (
        _git(root, "cat-file", "-e", f"HEAD:./{rel}").returncode != 0
        or _git(root, "diff", "--quiet", "HEAD", "--", f":(literal){rel}").returncode != 0
    ):
        return "", f"o documento {rel} não está commitado no HEAD"
    if not path.read_bytes().strip():
        return "", f"o documento {rel} está vazio"
    if epic_key:
        name = path.name.lower()
        # "epics-1-2" is not the key of "epics-1-2-3-retro.md", but a date can follow it.
        named = re.search(rf"(?<![\w-]){re.escape(epic_key.lower())}(?!\w|-\d+(?:-\d+)*-retro)", name)
        changed = bool(since) and _git(
            root, "diff", "--quiet", since, "HEAD", "--", f":(literal){rel}"
        ).returncode == 1
        if "retro" not in name or not (named or changed):
            return "", f"o documento {rel} não é uma retrospectiva desta execução"
    return rel, ""


# --------------------------------------------------------------------------
# sprint-status
# --------------------------------------------------------------------------


def _with_retro_lines(
    lines: Sequence[str], epic_keys: Collection[str], missing: Collection[str], retro_path: str
) -> list[str]:
    """Point each retrospective line at the document, and add the missing lines."""
    out: list[str] = []
    for line in lines:
        match = re.match(r"^(\s*)(epic-\w+?)(-retrospective)?: done(?: #\s*(.*))?$", line.rstrip("\r\n"))
        indent, key, is_retro, comment = match.groups() if match else ("", "", None, None)
        if key in epic_keys and is_retro:
            if comment and retro_path not in comment:
                comment = f"{retro_path} | {comment}"
            line = f"{indent}{key}-retrospective: done # {comment or retro_path}\n"
        out.append(line)
        if key in missing and not is_retro:
            out.append(f"{indent}{key}-retrospective: done # {retro_path}\n")
    return out


def _parse(text: str) -> tuple[dict, dict]:
    """Return the document without ``last_updated``, and its development_status."""
    document = yaml.safe_load(text) or {}
    document.pop("last_updated", None)
    return document, document.get("development_status") or {}


def flip_epics_done(
    repo: str | Path,
    sprint_status_rel: str,
    epic_keys: Sequence[str],
    retro_path: str,
) -> tuple[list[str], str]:
    """Write ``done`` for the epics and their retrospectives, and commit only that file.

    Returns ``(flipped, error)``. An epic without a key in the file is not flipped.
    On any error the file goes back to its previous content, uncommitted changes
    included. As with the story statuses, a successful commit carries those changes.
    """
    ss_full = Path(repo) / sprint_status_rel
    try:
        original = ss_full.read_bytes()
        text = original.decode("utf-8")
        document, before = _parse(text)
    except Exception as exc:  # noqa: BLE001 - nothing is written yet
        return [], f"cannot read {sprint_status_rel}: {exc}"

    flipped = [key for key in dict.fromkeys(epic_keys) if key in before]
    if not flipped:
        return [], f"no key in {sprint_status_rel} for: {', '.join(epic_keys)}"
    retro_keys = [f"{key}-retrospective" for key in flipped]
    missing = {key for key in flipped if f"{key}-retrospective" not in before}
    lines, _ = mark_stories_done(
        text.splitlines(keepends=True), [*flipped, *retro_keys], date.today().isoformat()
    )
    new_text = "".join(_with_retro_lines(lines, set(flipped), missing, retro_path))

    # The edit is line-oriented, so compare the parsed documents: only the
    # requested keys may differ.
    expected = {**document, "development_status": {**before, **dict.fromkeys([*flipped, *retro_keys], "done")}}
    try:
        if _parse(new_text)[0] != expected:
            return [], f"{sprint_status_rel} has a layout that this edit cannot change safely"
    except Exception as exc:  # noqa: BLE001 - any parse failure refuses the edit
        return [], f"sprint-status would become invalid YAML ({exc})"
    if new_text == text:
        return flipped, ""

    added = False
    try:
        ss_full.write_text(new_text, encoding="utf-8")
        # `commit --only` needs no `git add` for a tracked file, so a failure
        # leaves the index of the user as it was.
        if _git(repo, "ls-files", "--error-unmatch", "--", sprint_status_rel).returncode != 0:
            added = True
            add = _git(repo, "add", "--", sprint_status_rel)
            if add.returncode != 0:
                raise OSError(add.stderr.strip())
        commit = _git(
            repo, "commit", "--only", "-m",
            f"chore(sprint): {', '.join(flipped)} -> done + retrospective", "--", sprint_status_rel,
        )
        if commit.returncode != 0:
            raise OSError((commit.stderr or commit.stdout).strip())
    except BaseException as exc:
        ss_full.write_bytes(original)
        if added:
            _git(repo, "reset", "--quiet", "--", sprint_status_rel)
        if not isinstance(exc, Exception):
            raise  # an interrupt still stops the run
        return [], str(exc) or "commit failed"
    return flipped, ""
