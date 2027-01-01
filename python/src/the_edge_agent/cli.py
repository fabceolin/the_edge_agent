#!/usr/bin/env python3
"""
CLI for executing YAML-defined Edge Agent workflows.

This module provides the tea command-line interface for running
YAML agent configurations with subcommands for run, resume, validate, and inspect.

Usage:
    tea run workflow.yaml --input '{"key": "value"}'
    tea run workflow.yaml --input @state.json
    tea resume checkpoint.pkl --workflow workflow.yaml
    tea validate workflow.yaml
    tea inspect workflow.yaml --format dot
    tea --version
    tea --impl
"""

import sys
import os

# =============================================================================
# Early Vulkan/GPU Configuration (MUST be before any llama-cpp imports)
# =============================================================================
# TEA_DISABLE_VULKAN=1 - Force CPU-only mode (disable Vulkan GPU)
# TEA_ENABLE_VULKAN=1  - Force Vulkan GPU mode (override auto-detection)
#
# By default, we try Vulkan first. If you get "OutOfDeviceMemory" errors,
# set TEA_DISABLE_VULKAN=1 or run with: VK_ICD_FILENAMES="" tea-python ...
if os.environ.get("TEA_DISABLE_VULKAN", "").lower() in ("1", "true", "yes"):
    os.environ["VK_ICD_FILENAMES"] = ""
    os.environ["VK_DRIVER_FILES"] = ""

# TEA-KIROKU-005: Load .env files for API keys and configuration
# This loads from current directory's .env and parent directories
from dotenv import load_dotenv

load_dotenv()  # Load from current working directory
load_dotenv(
    os.path.join(os.path.dirname(__file__), "..", "..", "..", ".env"), override=False
)  # Load from package root
import json  # noqa: E402
import re  # noqa: E402
import yaml  # noqa: E402
import importlib  # noqa: E402
import importlib.util  # noqa: E402
import pickle  # noqa: E402
import time  # noqa: E402
import logging  # noqa: E402
from pathlib import Path  # noqa: E402
from typing import Any, Callable, Dict, List, Optional, Tuple  # noqa: E402
from enum import Enum  # noqa: E402
from datetime import datetime, timezone  # noqa: E402

import typer  # noqa: E402

from the_edge_agent import YAMLEngine, __version__  # noqa: E402
from the_edge_agent.memory.base import expand_env_vars  # noqa: E402
from the_edge_agent.serialization import TeaJSONEncoder  # noqa: E402
from the_edge_agent.cache import (  # noqa: E402
    RemoteFileCache,
    CacheError,
    SecurityError,
    is_url,
    mask_credentials,
)

# Implementation identifier
IMPLEMENTATION = "python"

# Seconds between checks of the active tmux windows in --from-dot mode
DOT_POLL_INTERVAL = 5


# =============================================================================
# TEA-CLI-001: Remote file URL resolution with caching
# =============================================================================


def resolve_file_url(
    path: str,
    cache: bool = True,
    cache_only: bool = False,
    cache_dir: Optional[Path] = None,
    verbose: bool = False,
) -> Path:
    """
    Resolve local path or remote URL to local file path.

    For local paths, returns the path unchanged.
    For remote URLs, fetches the file (with caching) and returns the local path.

    Args:
        path: Local path or remote URL
        cache: Whether to use caching (default: True)
        cache_only: Only use cache, fail if not cached (offline mode)
        cache_dir: Override cache directory
        verbose: Enable verbose logging

    Returns:
        Path to the local file

    Raises:
        typer.BadParameter: On fetch errors
    """
    # Local paths pass through unchanged
    if not is_url(path):
        return Path(path)

    from the_edge_agent.actions.core_actions import _get_filesystem

    cache_manager = RemoteFileCache(cache_dir=cache_dir, verbose=verbose)

    # Check cache first
    if cache and cache_manager.has_valid(path):
        if verbose:
            typer.echo(f"Cache HIT: {mask_credentials(path)}", err=True)
        return cache_manager.get_path(path)

    # Cache-only mode: fail if not in cache
    if cache_only:
        if cache_manager.has_expired(path):
            raise typer.BadParameter(
                f"File not in cache: {mask_credentials(path)}. "
                f"An expired version exists - use --no-cache to refresh."
            )
        raise typer.BadParameter(
            f"File not in cache: {mask_credentials(path)}. "
            f"Run without --cache-only to fetch."
        )

    if verbose:
        typer.echo(f"Cache MISS: {mask_credentials(path)}", err=True)

    # Fetch from remote
    fs, fs_path, err = _get_filesystem(path)
    if err:
        # Check if cached version exists (for hint)
        if cache_manager.has_expired(path):
            raise typer.BadParameter(
                f"{err['error']}\n"
                f"Tip: A cached version exists. Use --cache-only to use it."
            )
        raise typer.BadParameter(err["error"])

    try:
        # Progress callback for large files (PERF-001)
        def progress_callback(done: int, total: int) -> None:
            if total > 1024 * 1024 and verbose:  # Only for files > 1MB
                pct = int(done / total * 100) if total > 0 else 0
                typer.echo(f"  Progress: {pct}%", err=True)

        return cache_manager.fetch_and_cache(
            fs, fs_path, path, progress_callback=progress_callback
        )
    except SecurityError as e:
        raise typer.BadParameter(f"Security error: {e}")
    except CacheError as e:
        raise typer.BadParameter(f"Cache error: {e}")
    except Exception as e:
        raise typer.BadParameter(f"Failed to fetch {mask_credentials(path)}: {e}")


# Create the main app
app = typer.Typer(
    name="tea",
    help="The Edge Agent - Lightweight State Graph Workflow Engine",
    no_args_is_help=True,
    add_completion=False,  # Disable shell completion for cleaner help
)


class OutputFormat(str, Enum):
    """Output format for inspect command."""

    text = "text"
    json = "json"
    dot = "dot"


class DotSchedule(str, Enum):
    """When --from-dot mode starts a node."""

    waves = "waves"
    ready = "ready"


def parse_input(value: Optional[str]) -> Dict[str, Any]:
    """
    Parse input from JSON/YAML string or @file.json/@file.yaml.

    Args:
        value: JSON/YAML string or @file path

    Returns:
        Parsed dictionary

    Raises:
        typer.Exit: On parse error
    """
    if value is None:
        return {}

    if value.startswith("@"):
        path = Path(value[1:])
        if not path.exists():
            typer.echo(f"Error: Input file not found: {path}", err=True)
            raise typer.Exit(1)
        try:
            content = path.read_text()
            # Use YAML parser for .yaml/.yml files, JSON otherwise
            if path.suffix.lower() in (".yaml", ".yml"):
                result = yaml.safe_load(content)
            else:
                result = json.loads(content)
            if not isinstance(result, dict):
                typer.echo(
                    f"Error: Input must be a mapping/object, got {type(result).__name__}",
                    err=True,
                )
                raise typer.Exit(1)
            return result
        except yaml.YAMLError as e:
            typer.echo(f"Error: Invalid YAML in input file: {e}", err=True)
            raise typer.Exit(1)
        except json.JSONDecodeError as e:
            typer.echo(f"Error: Invalid JSON in input file: {e}", err=True)
            raise typer.Exit(1)

    try:
        result = json.loads(value)
        if not isinstance(result, dict):
            typer.echo(
                f"Error: Input must be a JSON object, got {type(result).__name__}",
                err=True,
            )
            raise typer.Exit(1)
        return result
    except json.JSONDecodeError as e:
        typer.echo(f"Error: Invalid JSON in --input: {e}", err=True)
        raise typer.Exit(1)


def parse_secrets(secrets: Optional[str], secrets_env: Optional[str]) -> Dict[str, Any]:
    """
    Parse secrets from JSON/file and/or environment variables.

    Args:
        secrets: JSON string or @file.json path
        secrets_env: Environment variable prefix

    Returns:
        Dictionary of secrets
    """
    result = {}

    if secrets:
        if secrets.startswith("@"):
            path = Path(secrets[1:])
            if not path.exists():
                typer.echo(f"Error: Secrets file not found: {path}", err=True)
                raise typer.Exit(1)
            try:
                result.update(json.loads(path.read_text()))
            except json.JSONDecodeError as e:
                typer.echo(f"Error: Invalid JSON in secrets file: {e}", err=True)
                raise typer.Exit(1)
        else:
            try:
                result.update(json.loads(secrets))
            except json.JSONDecodeError as e:
                typer.echo(f"Error: Invalid JSON in --secrets: {e}", err=True)
                raise typer.Exit(1)

    if secrets_env:
        for key, value in os.environ.items():
            if key.startswith(secrets_env):
                secret_key = key[len(secrets_env) :].lower()
                if secret_key:
                    result[secret_key] = value

    return result


def load_actions_from_module(module_path: str) -> Dict[str, Callable]:
    """
    Load actions from a Python module (installed package).

    Args:
        module_path: Python module path (e.g., 'my_package.actions')

    Returns:
        Dictionary of action name -> action function
    """
    try:
        module = importlib.import_module(module_path)
    except ImportError as e:
        typer.echo(f"Error: Cannot import module '{module_path}': {e}", err=True)
        raise typer.Exit(1)

    if not hasattr(module, "register_actions"):
        typer.echo(
            f"Error: Module '{module_path}' must define a register_actions(registry, engine) function",
            err=True,
        )
        raise typer.Exit(1)

    registry = {}
    try:
        module.register_actions(registry, engine=None)
    except Exception as e:
        typer.echo(
            f"Error: Failed to register actions from '{module_path}': {e}", err=True
        )
        raise typer.Exit(1)

    return registry


def load_actions_from_file(file_path: str) -> Dict[str, Callable]:
    """
    Load actions from a Python file (local file path).

    Args:
        file_path: Path to Python file

    Returns:
        Dictionary of action name -> action function
    """
    path = Path(file_path).resolve()

    if not path.exists():
        typer.echo(f"Error: Actions file not found: {path}", err=True)
        raise typer.Exit(1)

    try:
        spec = importlib.util.spec_from_file_location("custom_actions", path)
        if spec is None or spec.loader is None:
            raise ImportError(f"Cannot load module spec from file: {path}")
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
    except Exception as e:
        typer.echo(f"Error: Failed to load Python file '{path}': {e}", err=True)
        raise typer.Exit(1)

    if not hasattr(module, "register_actions"):
        typer.echo(
            f"Error: File '{file_path}' must define a register_actions(registry, engine) function",
            err=True,
        )
        raise typer.Exit(1)

    registry = {}
    try:
        module.register_actions(registry, engine=None)
    except Exception as e:
        typer.echo(
            f"Error: Failed to register actions from '{file_path}': {e}", err=True
        )
        raise typer.Exit(1)

    return registry


def load_cli_actions(
    actions_modules: Optional[List[str]] = None,
    actions_files: Optional[List[str]] = None,
) -> Dict[str, Callable]:
    """Load and merge actions from CLI-specified modules and files."""
    combined_registry = {}

    if actions_modules:
        for module_path in actions_modules:
            module_actions = load_actions_from_module(module_path)
            combined_registry.update(module_actions)

    if actions_files:
        for file_path in actions_files:
            file_actions = load_actions_from_file(file_path)
            combined_registry.update(file_actions)

    return combined_registry


def deep_merge(base: Dict[str, Any], override: Dict[str, Any]) -> Dict[str, Any]:
    """Deep merge two dictionaries."""
    for key, value in override.items():
        if key in base and isinstance(base[key], dict) and isinstance(value, dict):
            deep_merge(base[key], value)
        else:
            base[key] = value
    return base


def setup_logging(verbose: int, quiet: bool):
    """Configure logging based on verbosity flags."""
    if quiet:
        level = logging.ERROR
    elif verbose >= 3:
        level = logging.DEBUG
    elif verbose >= 2:
        level = logging.DEBUG
    elif verbose >= 1:
        level = logging.INFO
    else:
        level = logging.WARNING

    logging.basicConfig(level=level, format="%(levelname)s: %(message)s")


def is_interactive_terminal() -> bool:
    """Check if running in an interactive terminal (TTY)."""
    return sys.stdin.isatty()


def emit_ndjson_event(event_type: str, **kwargs):
    """Emit an NDJSON event to stdout."""
    event = {
        "type": event_type,
        "timestamp": datetime.now(timezone.utc).isoformat(),
        **kwargs,
    }
    print(json.dumps(event, cls=TeaJSONEncoder), flush=True)


# =============================================================================
# TEA-DX-001.7: Quiet-mode heartbeat helpers
# =============================================================================


def format_duration(seconds: float) -> str:
    """Format a duration in seconds as a human-readable string.

    Examples:
        0.05  -> "50ms"
        1.2   -> "1.2s"
        45.3  -> "45.3s"
        138   -> "2m 18s"
        3700  -> "1h 1m 40s"
    """
    if seconds is None:
        return "0ms"
    try:
        seconds = float(seconds)
    except (TypeError, ValueError):
        return "0ms"
    if seconds < 0:
        seconds = 0.0
    if seconds < 1.0:
        return f"{int(round(seconds * 1000))}ms"
    if seconds < 60:
        return f"{seconds:.1f}s"
    if seconds < 3600:
        total = int(seconds)
        m, s = divmod(total, 60)
        return f"{m}m {s}s"
    total = int(seconds)
    h, rem = divmod(total, 3600)
    m, s = divmod(rem, 60)
    return f"{h}h {m}m {s}s"


def parallel_branch_label(branch: str) -> str:
    """Return the canonical heartbeat label for a parallel branch (AC-9).

    Format: ``parallel:<branch_name>``.
    """
    return f"parallel:{branch}"


def emit_heartbeat(
    node: Optional[str],
    duration: float,
    failed: bool = False,
    branch: Optional[str] = None,
) -> None:
    """Emit a single heartbeat line to stderr (TEA-DX-001.7).

    Format:
        ``[<node> done in <duration>]``
        ``[<node> FAILED in <duration>]``
        ``[parallel:<branch> done in <duration>]``   (when ``branch`` is set)
        ``[parallel:<branch> FAILED in <duration>]`` (when ``branch`` set + failed)

    Defensive: any formatting exception is swallowed so heartbeat output
    never alters exit codes or interrupts workflow execution.
    """
    try:
        label = parallel_branch_label(branch) if branch else (node or "<unknown>")
        status = "FAILED" if failed else "done"
        line = f"[{label} {status} in {format_duration(duration)}]"
        print(line, file=sys.stderr, flush=True)
    except Exception:
        # Heartbeat must never propagate exceptions or change exit codes
        return


def load_checkpoint(checkpoint_path: str) -> Dict[str, Any]:
    """Load checkpoint from file."""
    path = Path(checkpoint_path).resolve()

    if not path.exists():
        raise FileNotFoundError(f"Checkpoint file not found: {path}")

    with open(path, "rb") as f:
        checkpoint = pickle.load(f)

    if not isinstance(checkpoint, dict) or "state" not in checkpoint:
        raise ValueError("Invalid checkpoint format - missing 'state' key")

    return checkpoint


def handle_interrupt_interactive(
    event: Dict[str, Any], checkpoint_dir: str
) -> Optional[Dict[str, Any]]:
    """Handle interrupt event with interactive prompt."""
    node = event.get("node")
    state = event.get("state", {})

    # Save checkpoint
    timestamp_ms = int(time.time() * 1000)
    checkpoint_path = Path(checkpoint_dir) / f"{node}_{timestamp_ms}.pkl"
    checkpoint_path.parent.mkdir(parents=True, exist_ok=True)

    checkpoint_data = {
        "state": state,
        "node": node,
        "config": {},
        "timestamp": timestamp_ms,
        "version": "1.0",
    }
    with open(checkpoint_path, "wb") as f:
        pickle.dump(checkpoint_data, f, protocol=4)

    typer.echo(f"\nCheckpoint saved: {checkpoint_path}")
    typer.echo("\nReview the state above. Options:")
    typer.echo("  [c] Continue with current state")
    typer.echo("  [u] Update state before continuing")
    typer.echo("  [a] Abort execution")

    choice = input("\nChoice: ").strip().lower()

    if choice == "c":
        return state
    elif choice == "u":
        typer.echo("\nEnter state updates as JSON (or press Enter to skip):")
        json_input = input().strip()
        if json_input:
            try:
                updates = json.loads(json_input)
                if not isinstance(updates, dict):
                    typer.echo("Error: State updates must be a JSON object", err=True)
                    return None
                state = deep_merge(state.copy(), updates)
                typer.echo("State updated. Resuming execution...")
                return state
            except json.JSONDecodeError as e:
                typer.echo(f"Error: Invalid JSON - {e}", err=True)
                return None
        return state
    elif choice == "a":
        typer.echo("\nExecution aborted by user.")
        return None
    else:
        typer.echo(f"\nInvalid choice: {choice}. Aborting.")
        return None


# =============================================================================
# TEA-CLI-008: Fail-on-state helper functions
# =============================================================================


def parse_fail_on_state(conditions: Optional[List[str]]) -> List[tuple]:
    """
    Parse --fail-on-state conditions into (key, value) tuples.

    Args:
        conditions: List of "key=value" strings

    Returns:
        List of (key, value) tuples

    Raises:
        typer.Exit: On malformed input (missing '=', empty key/value)
    """
    if not conditions:
        return []

    result = []
    for cond in conditions:
        if "=" not in cond:
            typer.echo(
                f"Error: Invalid --fail-on-state format '{cond}'. Expected 'key=value'.",
                err=True,
            )
            raise typer.Exit(1)

        key, value = cond.split("=", 1)  # Split on first '=' only
        key = key.strip()
        value = value.strip()

        if not key:
            typer.echo(
                f"Error: Invalid --fail-on-state format '{cond}'. Key cannot be empty.",
                err=True,
            )
            raise typer.Exit(1)

        result.append((key, value))

    return result


def check_fail_on_state(
    final_state: Dict[str, Any], conditions: List[tuple]
) -> Optional[str]:
    """
    Check if final state matches any fail-on-state condition.

    Args:
        final_state: The final workflow state dictionary
        conditions: List of (key, value) tuples to check

    Returns:
        The matched condition string "key=value" if any matches, None otherwise
    """
    for key, expected_value in conditions:
        actual_value = final_state.get(key)
        # Compare as strings for consistent matching
        if str(actual_value) == expected_value:
            return f"{key}={expected_value}"
    return None


def failed_dot_predecessors(
    node_id: str,
    predecessors: Dict[str, List[str]],
    node_outcomes: Dict[str, str],
) -> List[str]:
    """Return every predecessor without an explicitly safe outcome.

    Outcomes are keyed by DOT node ID rather than display label because labels are
    not required to be unique. Deliberate ``--dot-start-*`` skips are recorded as
    ``resume-skipped`` and therefore do not poison the resumed dependency path.  A
    missing or unfamiliar outcome is unsafe: continuation must fail closed rather
    than dispatching a descendant without proof that its dependency integrated.
    """
    return [
        predecessor
        for predecessor in predecessors.get(node_id, [])
        if node_outcomes.get(predecessor) not in {"succeeded", "resume-skipped"}
    ]


@app.command()
def run(
    file: Optional[str] = typer.Argument(
        None,
        help="Path or URL to workflow YAML file. Supports: local paths, s3://, gs://, "
        "github://user/repo@ref/path, gitlab://user/repo@ref/path",
    ),
    input: Optional[str] = typer.Option(
        None, "--input", "-i", help="Initial state as JSON or @file.json"
    ),
    secrets: Optional[str] = typer.Option(
        None, "--secrets", help="Secrets as JSON or @file.json"
    ),
    secrets_env: Optional[str] = typer.Option(
        None, "--secrets-env", help="Load secrets from env vars with prefix"
    ),
    secrets_backend: Optional[str] = typer.Option(
        None,
        "--secrets-backend",
        help="Secrets backend: env, aws, azure, gcp, vault (default: env)",
    ),
    secrets_backend_opts: Optional[str] = typer.Option(
        None,
        "--secrets-backend-opts",
        help='Backend options as JSON (e.g., \'{"region": "us-east-1"}\')',
    ),
    stream: bool = typer.Option(
        False, "--stream", "-s", help="Output events as NDJSON"
    ),
    checkpoint_dir: Optional[Path] = typer.Option(
        None, "--checkpoint-dir", "-c", help="Checkpoint directory"
    ),
    interrupt_before: Optional[str] = typer.Option(
        None, "--interrupt-before", help="Nodes to interrupt before (comma-separated)"
    ),
    interrupt_after: Optional[str] = typer.Option(
        None, "--interrupt-after", help="Nodes to interrupt after (comma-separated)"
    ),
    auto_continue: bool = typer.Option(
        False, "--auto-continue", help="Skip interactive prompts at interrupts"
    ),
    actions_module: Optional[List[str]] = typer.Option(
        None, "--actions-module", help="Python module for actions"
    ),
    actions_file: Optional[List[str]] = typer.Option(
        None, "--actions-file", help="Python file for actions"
    ),
    verbose: int = typer.Option(
        0, "--verbose", "-v", count=True, help="Increase verbosity (-v, -vv, -vvv)"
    ),
    quiet: bool = typer.Option(
        False, "--quiet", "-q", help="Suppress non-error output"
    ),
    # TEA-CLI-001: Remote file caching flags
    no_cache: bool = typer.Option(
        False,
        "--no-cache",
        help="Disable caching for remote files - always fetch fresh",
    ),
    cache_only: bool = typer.Option(
        False,
        "--cache-only",
        help="Only use cached files - fail if not in cache (offline mode)",
    ),
    cli_cache_dir: Optional[Path] = typer.Option(
        None,
        "--cache-dir",
        help="Override cache directory (default: ~/.cache/tea/remote/)",
    ),
    # Interactive mode flags (TEA-CLI-005c)
    interactive: bool = typer.Option(
        False, "--interactive", "-I", help="Enable interactive human-in-the-loop mode"
    ),
    question_key: str = typer.Option(
        "question,prompt,message,ask,next_question",
        "--question-key",
        help="State key(s) for question extraction (comma-separated)",
    ),
    response_key: str = typer.Option(
        "response", "--response-key", help="State key to inject user response"
    ),
    complete_key: str = typer.Option(
        "complete,done,finished",
        "--complete-key",
        help="State key(s) that signal completion (comma-separated)",
    ),
    skip_response: str = typer.Option(
        "I don't have information about this.",
        "--skip-response",
        help="Response to use when user types 'skip'",
    ),
    display_key: Optional[str] = typer.Option(
        None, "--display-key", help="State key(s) to display (comma-separated)"
    ),
    display_format: str = typer.Option(
        "pretty", "--display-format", help="Display format: pretty, json, raw"
    ),
    input_timeout: Optional[int] = typer.Option(
        None, "--input-timeout", help="Input timeout in seconds (for testing)"
    ),
    # Deprecated aliases (hidden)
    state: Optional[str] = typer.Option(None, "--state", hidden=True),
    state_file: Optional[Path] = typer.Option(None, "--state-file", hidden=True),
    # TEA-PARALLEL-001.2: Scoped execution flags
    entry_point: Optional[str] = typer.Option(
        None,
        "--entry-point",
        help="Start execution at this node instead of __start__ (for remote parallel branches)",
    ),
    exit_point: Optional[str] = typer.Option(
        None,
        "--exit-point",
        help="Stop execution BEFORE this node (node is NOT executed, for remote parallel branches)",
    ),
    output_file: Optional[Path] = typer.Option(
        None,
        "--output",
        "-o",
        help="Write final state to JSON file (useful with --entry-point/--exit-point)",
    ),
    # YE.8: YAML Overlay Merge Support
    overlay: Optional[List[Path]] = typer.Option(
        None,
        "-f",
        "--overlay",
        help="Overlay YAML file(s) to merge with base. Applied in order (last wins).",
    ),
    dump_merged: bool = typer.Option(
        False,
        "--dump-merged",
        help="Output merged YAML to stdout without executing.",
    ),
    # TEA-CLI-001: LLM Model CLI Parameters
    gguf: Optional[Path] = typer.Option(
        None,
        "--gguf",
        help="Path to GGUF model file for local LLM inference. Overrides TEA_MODEL_PATH and YAML settings.llm.model_path.",
    ),
    backend: Optional[str] = typer.Option(
        None,
        "--backend",
        help="LLM backend selection: local, api, or auto. Overrides YAML settings.llm.backend.",
    ),
    # TEA-REPORT-001d: Bug Report CLI flags
    report_bugs: bool = typer.Option(
        True,
        "--report-bugs/--no-report-bugs",
        envvar="TEA_REPORT_BUGS",
        help="Generate bug report URL on errors (default: enabled)",
    ),
    report_extended: bool = typer.Option(
        False,
        "--report-extended",
        envvar="TEA_REPORT_EXTENDED",
        help="Auto-include extended context in bug reports (skip prompt)",
    ),
    report_minimal: bool = typer.Option(
        False,
        "--report-minimal",
        help="Skip extended context prompt (minimal report only)",
    ),
    # TEA-CLI-006: Show graph progress during execution
    show_graph: bool = typer.Option(
        False,
        "--show-graph",
        "-g",
        help="Show ASCII graph visualization with progress during execution",
    ),
    # TEA-GAME-001: Direct DOT execution
    # TEA-CLI-001: Updated to support remote URLs
    from_dot: Optional[str] = typer.Option(
        None,
        "--from-dot",
        help="Execute DOT file directly with tmux (bypasses YAML). "
        "Each node runs in a separate tmux window, respecting dependency order. "
        "Supports: local paths, s3://, gs://, github://user/repo@ref/path, gitlab://",
    ),
    dot_session: str = typer.Option(
        "tea-dot",
        "--dot-session",
        help="Tmux session name for --from-dot mode (default: tea-dot)",
    ),
    dot_max_parallel: int = typer.Option(
        3,
        "--dot-max-parallel",
        help="Maximum parallel tmux windows for --from-dot mode (default: 3)",
    ),
    dot_schedule: DotSchedule = typer.Option(
        DotSchedule.waves,
        "--dot-schedule",
        help="When to start DOT nodes. 'waves': wait for each phase and each batch "
        "to finish. 'ready': start a node as soon as its dependencies finish and "
        "a slot is free.",
    ),
    dot_node_timeout: float = typer.Option(
        54000.0,
        "--dot-node-timeout",
        help="Maximum seconds allowed for one DOT node (default: 54000)",
        min=0.001,
    ),
    dot_dry_run: bool = typer.Option(
        False,
        "--dot-dry-run",
        help="Show DOT execution plan without running (requires --from-dot)",
    ),
    # TEA-CLI-001: Updated to support remote URLs
    dot_workflow: Optional[str] = typer.Option(
        None,
        "--dot-workflow",
        help="Workflow YAML to run for each DOT node (requires --from-dot). "
        "Node labels become the 'arg' input. Overrides node command attributes. "
        "Supports: local paths, s3://, gs://, github://user/repo@ref/path, gitlab://",
    ),
    dot_input: Optional[str] = typer.Option(
        None,
        "--dot-input",
        help="Additional JSON input to merge with node label for --dot-workflow mode. "
        'Example: \'{"mode": "sequential"}\'',
    ),
    dot_exec: str = typer.Option(
        "tea-python",
        "--dot-exec",
        help="Executable to use for running workflows in --from-dot mode (default: tea-python). "
        "Examples: 'tea-python', 'python -m the_edge_agent', '/path/to/tea'",
    ),
    # TEA-CLI-008: Stop execution on node failure in --from-dot mode (AC-10, AC-11, AC-12)
    dot_stop_on_failure: bool = typer.Option(
        True,
        "--dot-stop-on-failure/--no-dot-stop-on-failure",
        help="Stop DOT execution after current phase if any node fails (default: True). "
        "With --dot-schedule ready, start no new node after the first failure. "
        "The no-stop form is legacy continuation without dependency pruning.",
    ),
    dot_dependency_safe_continue: bool = typer.Option(
        False,
        "--dot-dependency-safe-continue",
        help="Continue independent DOT paths after failure while pruning every descendant "
        "without explicitly successful predecessors. Implies --no-dot-stop-on-failure.",
    ),
    # TEA-CLI-008: Exit condition based on final state
    fail_on_state: Optional[List[str]] = typer.Option(
        None,
        "--fail-on-state",
        help="Exit with code 1 if final state matches 'key=value'. "
        "Can be specified multiple times (any match triggers exit 1). "
        "Example: --fail-on-state 'final_status=failed'",
    ),
    # TEA-CLI-009: Wave and step selection for DOT workflow execution
    dot_start_wave: int = typer.Option(
        1,
        "--dot-start-wave",
        help="Start from wave N (1-based). Waves 1 to N-1 are skipped. "
        "Example: --dot-start-wave 3 skips waves 1-2.",
        min=1,
    ),
    dot_start_step: int = typer.Option(
        1,
        "--dot-start-step",
        help="Start from step M in the starting wave (1-based). Steps 1 to M-1 are skipped. "
        "Example: --dot-start-step 2 skips step 1 in the starting wave.",
        min=1,
    ),
    dot_start_from: Optional[str] = typer.Option(
        None,
        "--dot-start-from",
        help="Start from the node with this label. Finds the wave containing the node and "
        "starts from that step. Mutually exclusive with --dot-start-wave/--dot-start-step.",
    ),
    # TEA-DX-001.2: Override settings.trace_file for this run
    trace_file: Optional[str] = typer.Option(
        None,
        "--trace-file",
        help="Override settings.trace_file for this run. Implicitly enables auto_trace and "
        "switches trace_exporter to 'file' if unset or 'console'. Supports ${ENV_VAR} expansion.",
    ),
    # TEA-DX-001.7: Quiet-mode heartbeat
    heartbeat: bool = typer.Option(
        False,
        "--heartbeat",
        help=(
            "Emit a one-line progress heartbeat to stderr after each node "
            "completes ('[<node> done in <duration>]'). Independent of --quiet "
            "and --stream. Recommended pairing: --quiet --heartbeat for long "
            "workflows where you want progress signal without full streaming."
        ),
    ),
    # TEA-OBS-003.1: LLM payload capture flags.
    trace_llm_payloads: bool = typer.Option(
        False,
        "--trace-llm-payloads",
        help="Capture every llm.call's request messages and response into a "
        "separate <trace-file>.llm.jsonl file. Equivalent to setting "
        "auto_trace_llm_payloads: true. WARNING: captured payloads may contain PII.",
    ),
    trace_llm_payloads_for: Optional[List[str]] = typer.Option(
        None,
        "--trace-llm-payloads-for",
        help="Capture llm.call payloads only for nodes whose name matches this glob "
        "(repeatable). Merges with auto_trace_llm_payloads from YAML.",
    ),
    # TEA-DX-001.3: Intermediate state dumps for post-mortem debugging.
    debug_state: Optional[Path] = typer.Option(
        None,
        "--debug-state",
        help=(
            "Write per-node state snapshots to <dir> as the workflow runs. "
            "Files are named <NN>-after-<node>.json on success and "
            "<NN>-FAILED-<node>.json on exception. Intended for development; "
            "captured state may contain PII. Default: off."
        ),
    ),
):
    """Execute a workflow."""
    setup_logging(verbose, quiet)

    # TEA-CLI-008: Parse --fail-on-state conditions early (validates format)
    fail_conditions = parse_fail_on_state(fail_on_state)

    # TEA-GAME-001: Handle --from-dot mode (DOT file execution with tmux)
    # TEA-CLI-001: Support remote URLs for --from-dot and --dot-workflow
    if from_dot is not None:
        # Resolve URL to local path (with caching for remote URLs)
        try:
            resolved_from_dot = resolve_file_url(
                from_dot,
                cache=not no_cache,
                cache_only=cache_only,
                cache_dir=cli_cache_dir,
                verbose=verbose > 0,
            )
        except typer.BadParameter as e:
            typer.echo(f"Error resolving DOT file: {e}", err=True)
            raise typer.Exit(1)

        # Validate dot-specific options
        if dot_dry_run and file:
            typer.echo(
                "Warning: --dot-dry-run with workflow file ignored (using --from-dot)",
                err=True,
            )

        # Resolve --dot-workflow URL (but keep original for subprocess command)
        resolved_dot_workflow: Optional[str] = None
        if dot_workflow:
            # For workflow mode, we pass the URL directly to the subprocess
            # since `tea run` supports URLs. But validate it's accessible first.
            if is_url(dot_workflow):
                # Validate URL is accessible by resolving it (caches for later)
                try:
                    resolve_file_url(
                        dot_workflow,
                        cache=not no_cache,
                        cache_only=cache_only,
                        cache_dir=cli_cache_dir,
                        verbose=verbose > 0,
                    )
                    resolved_dot_workflow = dot_workflow  # Keep URL for subprocess
                except typer.BadParameter as e:
                    typer.echo(f"Error resolving workflow file: {e}", err=True)
                    raise typer.Exit(1)
            else:
                # Local path - validate it exists
                if not Path(dot_workflow).exists():
                    typer.echo(
                        f"Error: Workflow file not found: {dot_workflow}", err=True
                    )
                    raise typer.Exit(1)
                resolved_dot_workflow = dot_workflow

        # Parse --dot-input
        extra_input = {}
        if dot_input:
            try:
                extra_input = json.loads(dot_input)
            except json.JSONDecodeError as e:
                typer.echo(f"Error: Invalid JSON in --dot-input: {e}", err=True)
                raise typer.Exit(1)

        # Import and execute DOT directly
        import subprocess
        from collections import defaultdict, deque
        from the_edge_agent.dot_parser import (
            parse_dot,
            analyze_graph,
            DotParseError,
            CircularDependencyError,
        )

        try:
            typer.echo(f"Loading DOT graph from {from_dot}...", err=True)
            parsed = parse_dot(str(resolved_from_dot))
            analyzed = analyze_graph(parsed)

            # Build execution order using topological sort
            in_degree = defaultdict(int)
            adj = defaultdict(list)
            predecessors = defaultdict(list)
            # Preserve declaration order. Resume-by-step and resume-by-label expose
            # the position within a wave, so deriving it from a set makes the same
            # DOT resume at different nodes across processes/hash seeds.
            all_nodes: List[str] = []
            all_node_ids: set[str] = set()

            for node_id, node in parsed.nodes.items():
                if node.shape in ("ellipse", "circle", "point", "doublecircle"):
                    continue
                all_nodes.append(node_id)
                all_node_ids.add(node_id)
                in_degree[node_id] = 0

            for edge in parsed.edges:
                src, tgt = edge.source, edge.target
                src_node = parsed.nodes.get(src)
                tgt_node = parsed.nodes.get(tgt)
                if src_node and src_node.shape in (
                    "ellipse",
                    "circle",
                    "point",
                    "doublecircle",
                ):
                    continue
                if tgt_node and tgt_node.shape in (
                    "ellipse",
                    "circle",
                    "point",
                    "doublecircle",
                ):
                    continue
                if src in all_node_ids and tgt in all_node_ids:
                    adj[src].append(tgt)
                    predecessors[tgt].append(src)
                    in_degree[tgt] += 1

            # Kahn's algorithm with levels
            levels = []
            queue = deque([n for n in all_nodes if in_degree[n] == 0])
            while queue:
                level = list(queue)
                levels.append(level)
                queue.clear()
                for node in level:
                    for neighbor in adj[node]:
                        in_degree[neighbor] -= 1
                        if in_degree[neighbor] == 0:
                            queue.append(neighbor)

            total_nodes = sum(len(level) for level in levels)
            typer.echo(
                f"Graph loaded: {total_nodes} nodes in {len(levels)} phases", err=True
            )

            # TEA-CLI-009: Build label-to-location mapping for --dot-start-from.
            # Labels are presentation-only and need not be unique.
            label_map: Dict[str, List[Tuple[int, int]]] = defaultdict(list)
            for wave_idx, level in enumerate(levels, 1):
                for step_idx, node_id in enumerate(level, 1):
                    node = parsed.nodes.get(node_id)
                    label = node.label if node else node_id
                    label_map[label].append((wave_idx, step_idx))

            # TEA-CLI-009: Validate and resolve start position
            start_wave = dot_start_wave
            start_step = dot_start_step

            # TEA-CLI-009: Handle --dot-start-from (AC-16, AC-17, AC-18)
            if dot_start_from is not None:
                # Check mutual exclusivity (AC-18 via TECH-003 mitigation)
                if dot_start_wave != 1 or dot_start_step != 1:
                    typer.echo(
                        "Error: --dot-start-from is mutually exclusive with "
                        "--dot-start-wave and --dot-start-step",
                        err=True,
                    )
                    raise typer.Exit(1)

                # Resolve label to wave/step position
                if dot_start_from not in label_map:
                    available_labels = list(label_map.keys())[:10]
                    available_str = ", ".join(
                        f"'{label}'" for label in available_labels
                    )
                    suffix = "..." if len(label_map) > 10 else ""
                    typer.echo(
                        f"Error: Label '{dot_start_from}' not found. "
                        f"Available: {available_str}{suffix}",
                        err=True,
                    )
                    raise typer.Exit(1)

                locations = label_map[dot_start_from]
                if len(locations) != 1:
                    rendered = ", ".join(
                        f"wave {wave}, step {step}" for wave, step in locations
                    )
                    typer.echo(
                        f"Error: Label '{dot_start_from}' is ambiguous: {rendered}",
                        err=True,
                    )
                    raise typer.Exit(1)

                start_wave, start_step = locations[0]
                typer.echo(
                    f"Resolved --dot-start-from '{dot_start_from}' to wave {start_wave}, step {start_step}",
                    err=True,
                )

            # TEA-CLI-009: Validate wave bounds (AC-4)
            if start_wave > len(levels):
                typer.echo(
                    f"Error: Wave {start_wave} exceeds total waves ({len(levels)}). "
                    f"Valid range: 1-{len(levels)}",
                    err=True,
                )
                raise typer.Exit(1)

            # TEA-CLI-009: Validate step bounds within starting wave (AC-10)
            starting_wave_size = len(levels[start_wave - 1])
            if start_step > starting_wave_size:
                typer.echo(
                    f"Error: Step {start_step} exceeds steps in wave {start_wave} "
                    f"({starting_wave_size} steps). Valid range: 1-{starting_wave_size}",
                    err=True,
                )
                raise typer.Exit(1)

            # TEA-CLI-009: Print skip summary messages (AC-3, AC-9)
            if start_wave > 1:
                typer.echo(
                    f"Skipping waves 1-{start_wave - 1}, starting from wave {start_wave}",
                    err=True,
                )
            if start_step > 1:
                typer.echo(
                    f"Skipping steps 1-{start_step - 1} in wave {start_wave}, starting from step {start_step}",
                    err=True,
                )

            # Show execution plan (AC-6, AC-15: show skipped items in dry-run)
            typer.echo("\n=== Execution Plan ===", err=True)
            for i, level in enumerate(levels, 1):
                parallel_marker = " (parallel)" if len(level) > 1 else ""
                # TEA-CLI-009: Mark skipped waves (AC-6)
                if i < start_wave:
                    typer.echo(f"Phase {i}{parallel_marker}: [SKIPPED]", err=True)
                    for node_id in level:
                        node = parsed.nodes.get(node_id)
                        label = node.label if node else node_id
                        typer.echo(f"  - {label} [SKIPPED]", err=True)
                else:
                    typer.echo(f"Phase {i}{parallel_marker}:", err=True)
                    for step_idx, node_id in enumerate(level, 1):
                        node = parsed.nodes.get(node_id)
                        label = node.label if node else node_id
                        # TEA-CLI-009: Mark skipped steps in starting wave (AC-15)
                        if i == start_wave and step_idx < start_step:
                            typer.echo(f"  - {label} [SKIPPED]", err=True)
                        else:
                            typer.echo(f"  - {label}", err=True)

            if dot_schedule is DotSchedule.ready:
                typer.echo(
                    "\nSchedule: ready (phases show dependency depth, not start order)",
                    err=True,
                )

            typer.echo(f"\nTmux session: {dot_session}", err=True)
            typer.echo(f"Attach with: tmux attach -t {dot_session}", err=True)

            if dot_dry_run:
                typer.echo("\n(Dry run - no commands executed)", err=True)
                return

            # Create tmux session
            subprocess.run(
                f"tmux has-session -t ={dot_session} 2>/dev/null || tmux new-session -d -s {dot_session}",
                shell=True,
                executable="/bin/bash",
            )

            # Execute phases
            start_time = time.time()
            results = []
            errors = []
            timeout_secs = dot_node_timeout
            if dot_dependency_safe_continue:
                dot_stop_on_failure = False
            # TEA-CLI-008: Generate unique run ID for exit code temp files
            import uuid

            run_id = uuid.uuid4().hex[:8]
            # TEA-CLI-008: Track skipped phases for stop-on-failure (AC-11)
            skipped_phases = []
            stopped_due_to_failure = False
            # TEA-CLI-009: Track skipped nodes for final summary (AC-14)
            skipped_count = 0
            # Outcomes are keyed by DOT IDs. Labels are presentation-only and may
            # collide, so they cannot safely drive dependency pruning.
            node_outcomes: Dict[str, str] = {}
            dependency_blocked = []

            active_windows: Dict[str, Tuple[str, str, float, str]] = {}

            def launch_node(node_id: str, phase_idx: int, window_idx: int) -> bool:
                """Start a node in its own window; False if it has no command."""
                node = parsed.nodes.get(node_id)
                label = node.label if node else node_id

                # Determine command: workflow mode or command mode
                if resolved_dot_workflow:
                    # Workflow mode: run workflow with node label as input
                    # TEA-CLI-001: Pass URL directly to subprocess (tea run supports URLs)
                    input_data = {"arg": label, **extra_input}
                    input_json = json.dumps(input_data)
                    cmd = f"{dot_exec} run {resolved_dot_workflow} --input '{input_json}'"
                else:
                    # Command mode: use node's command attribute
                    cmd = node.command if node else None
                    if not cmd:
                        cmd = analyzed.node_commands.get(label)
                    if not cmd:
                        typer.echo(
                            f"  ✗ Failed: {label} (No command)", err=True
                        )
                        results.append(
                            {
                                "node": label,
                                "success": False,
                                "error": "No command",
                            }
                        )
                        errors.append({"node": label, "error": "No command"})
                        return False

                # TEA-CLI-008: Include unique index in window name to prevent collision (TECH-002)
                window_name = re.sub(r"[^a-zA-Z0-9_-]", "_", label)[:25]
                # Add the position in the phase to ensure uniqueness
                window_name = f"{window_name}_{phase_idx}_{window_idx}"
                typer.echo(f"  Starting: {label}", err=True)

                # "=name:" is an exact session target. A bare name can also match
                # a window of the same name in the session of the caller.
                subprocess.run(
                    f"tmux new-window -t ={dot_session}: -n {window_name}",
                    shell=True,
                    executable="/bin/bash",
                )
                time.sleep(0.3)
                # TEA-CLI-008: Capture exit code to temp file (AC-7)
                exit_code_file = f"/tmp/tea_dot_exit_{run_id}_{window_name}"
                subprocess.run(
                    [
                        "tmux",
                        "send-keys",
                        "-t",
                        f"={dot_session}:={window_name}",
                        f"{cmd}; echo $? > {exit_code_file}; exit",
                        "Enter",
                    ],
                    check=True,
                )
                active_windows[window_name] = (
                    node_id,
                    label,
                    time.time(),
                    exit_code_file,
                )
                return True

            def poll_windows() -> List[Tuple[str, bool]]:
                """Reap ended or timed-out windows; return (node_id, success) pairs."""
                completed = []
                finished = []
                for window_name, (
                    node_id,
                    label,
                    start,
                    exit_code_file,
                ) in active_windows.items():
                    result = subprocess.run(
                        f"tmux list-windows -t ={dot_session} -F '#{{window_name}}' 2>/dev/null "
                        f"| grep -Fxq -- '{window_name}'",
                        shell=True,
                        executable="/bin/bash",
                    )
                    if result.returncode != 0:
                        # Window closed - read exit code from temp file (AC-7, AC-8)
                        elapsed = time.time() - start
                        exit_code = None
                        node_success = False
                        error_msg = None

                        try:
                            if os.path.exists(exit_code_file):
                                with open(exit_code_file, "r") as f:
                                    exit_code_str = f.read().strip()
                                    exit_code = (
                                        int(exit_code_str)
                                        if exit_code_str
                                        else None
                                    )
                                # Clean up temp file immediately after reading
                                os.remove(exit_code_file)
                            else:
                                error_msg = "Exit code file not found"
                        except (ValueError, IOError) as read_err:
                            error_msg = f"Failed to read exit code: {read_err}"

                        if exit_code == 0:
                            node_success = True
                            typer.echo(
                                f"  ✓ Completed: {label} ({elapsed:.1f}s)",
                                err=True,
                            )
                        elif exit_code is not None:
                            error_msg = f"Exit code {exit_code}"
                            typer.echo(
                                f"  ✗ Failed: {label} (exit code {exit_code}, {elapsed:.1f}s)",
                                err=True,
                            )
                        else:
                            # exit_code is None, error_msg is already set
                            typer.echo(
                                f"  ✗ Failed: {label} ({error_msg}, {elapsed:.1f}s)",
                                err=True,
                            )

                        result_entry = {
                            "node": label,
                            "success": node_success,
                            "elapsed": round(elapsed, 1),
                        }
                        if exit_code is not None:
                            result_entry["exit_code"] = exit_code
                        if error_msg:
                            result_entry["error"] = error_msg

                        results.append(result_entry)
                        finished.append((node_id, node_success))
                        if not node_success:
                            errors.append(
                                {
                                    "node": label,
                                    "error": error_msg
                                    or f"Exit code {exit_code}",
                                }
                            )

                        completed.append(window_name)
                    elif time.time() - start > timeout_secs:
                        # Timeout case (AC-9 - preserve existing timeout logic)
                        typer.echo(
                            f"  ✗ Failed: {label} (Timeout)", err=True
                        )
                        results.append(
                            {
                                "node": label,
                                "success": False,
                                "error": "Timeout",
                            }
                        )
                        errors.append({"node": label, "error": "Timeout"})
                        finished.append((node_id, False))
                        subprocess.run(
                            f"tmux kill-window -t ={dot_session}:={window_name}",
                            shell=True,
                            executable="/bin/bash",
                        )
                        # Clean up temp file if it exists
                        if os.path.exists(exit_code_file):
                            try:
                                os.remove(exit_code_file)
                            except OSError:
                                pass
                        completed.append(window_name)
                for w in completed:
                    del active_windows[w]
                return finished

            def report_blocked(
                node_id: str, blockers: List[str], outcomes: List[str]
            ) -> None:
                """Report a node that cannot run, with its unsafe predecessors."""
                node = parsed.nodes.get(node_id)
                label = node.label if node else node_id
                blocker_labels = [
                    parsed.nodes[item].label if parsed.nodes.get(item) else item
                    for item in blockers
                ]
                unsafe = ", ".join(
                    f"{blocker_label}={outcome}"
                    for blocker_label, outcome in zip(blocker_labels, outcomes)
                )
                typer.echo(
                    f"  Dependency-blocked: {label} [id={node_id}] "
                    f"(unsafe predecessors: {unsafe})",
                    err=True,
                )
                dependency_blocked.append(
                    {
                        "node_id": node_id,
                        "node": label,
                        "predecessor_ids": blockers,
                        "predecessors": blocker_labels,
                        "predecessor_outcomes": outcomes,
                    }
                )

            not_started: List[str] = []

            if dot_schedule is DotSchedule.ready:
                from the_edge_agent.dot_scheduler import ReadyScheduler

                # node_id -> (phase, position in phase), used in window names
                positions = {
                    node_id: (phase_idx, window_idx)
                    for phase_idx, level in enumerate(levels, 1)
                    for window_idx, node_id in enumerate(level)
                }
                start_position = (start_wave, start_step - 1)
                resume_skipped = {
                    node_id
                    for node_id, position in positions.items()
                    if position < start_position
                }
                skipped_count += len(resume_skipped)

                if dot_dependency_safe_continue:
                    policy = "prune"
                elif dot_stop_on_failure:
                    policy = "stop"
                else:
                    policy = "legacy"
                scheduler = ReadyScheduler(
                    levels,
                    predecessors,
                    max_parallel=dot_max_parallel,
                    policy=policy,
                    skipped=resume_skipped,
                )

                while not scheduler.finished:
                    # One node at a time: a node without a command fails at launch,
                    # and the policy must apply before the next node starts.
                    while started := scheduler.start_ready(limit=1):
                        node_id = started[0]
                        if not launch_node(node_id, *positions[node_id]):
                            scheduler.record(node_id, False)
                    if active_windows:
                        time.sleep(DOT_POLL_INTERVAL)
                        for node_id, success in poll_windows():
                            scheduler.record(node_id, success)
                    for blocked_node in scheduler.take_blocked():
                        report_blocked(
                            blocked_node.node_id,
                            list(blocked_node.predecessors),
                            list(blocked_node.outcomes),
                        )
                        skipped_count += 1

                not_started = scheduler.not_started()
            else:
                for phase_idx, level in enumerate(levels, 1):
                    # TEA-CLI-009: Skip entire waves before start_wave (AC-2)
                    if phase_idx < start_wave:
                        typer.echo(
                            f"\n>>> Phase {phase_idx}/{len(levels)}: {len(level)} node(s) [SKIPPED]",
                            err=True,
                        )
                        skipped_count += len(level)
                        for node_id in level:
                            node_outcomes[node_id] = "resume-skipped"
                        continue

                    phase_size = len(level)
                    typer.echo(
                        f"\n>>> Phase {phase_idx}/{len(levels)}: {phase_size} node(s)...",
                        err=True,
                    )

                    for batch_start in range(0, phase_size, dot_max_parallel):
                        batch = level[batch_start : batch_start + dot_max_parallel]

                        for node_id in batch:
                            node = parsed.nodes.get(node_id)
                            label = node.label if node else node_id

                            # TEA-CLI-009: Skip steps before start_step in starting wave only (AC-8, AC-12)
                            step_idx = level.index(node_id) + 1  # 1-based step index
                            if phase_idx == start_wave and step_idx < start_step:
                                typer.echo(f"  Skipping step {step_idx}: {label}", err=True)
                                skipped_count += 1
                                node_outcomes[node_id] = "resume-skipped"
                                continue

                            blockers = (
                                failed_dot_predecessors(
                                    node_id, predecessors, node_outcomes
                                )
                                if dot_dependency_safe_continue
                                else []
                            )
                            if blockers:
                                report_blocked(
                                    node_id,
                                    blockers,
                                    [node_outcomes.get(b, "missing") for b in blockers],
                                )
                                node_outcomes[node_id] = "blocked"
                                skipped_count += 1
                                continue

                            window_idx = batch_start + batch.index(node_id)
                            if not launch_node(node_id, phase_idx, window_idx):
                                node_outcomes[node_id] = "failed"

                        typer.echo(
                            f"  Waiting for {len(active_windows)} window(s)...", err=True
                        )

                        while active_windows:
                            time.sleep(DOT_POLL_INTERVAL)
                            for node_id, success in poll_windows():
                                node_outcomes[node_id] = "succeeded" if success else "failed"

                    # TEA-CLI-008: Check for stop-on-failure after phase completes (AC-10, AC-12)
                    if errors and dot_stop_on_failure:
                        # Calculate skipped phases
                        remaining_phases = list(range(phase_idx + 1, len(levels) + 1))
                        skipped_phases = remaining_phases
                        stopped_due_to_failure = True
                        break

            # Summary (AC-11: show failed nodes and skipped phases)
            # TEA-CLI-009: Include skipped count in summary (AC-14)
            elapsed = time.time() - start_time
            success_count = sum(1 for r in results if r.get("success", False))
            executed_count = len(results)
            typer.echo("\n=== Summary ===", err=True)
            typer.echo(f"Total time: {elapsed:.1f}s", err=True)
            if skipped_count > 0:
                typer.echo(
                    f"Nodes: {success_count}/{executed_count} succeeded, {skipped_count} skipped",
                    err=True,
                )
            else:
                typer.echo(
                    f"Nodes: {success_count}/{executed_count} succeeded", err=True
                )

            # TEA-CLI-008: Show failed nodes (AC-11)
            if errors:
                typer.echo("\nFailed nodes:", err=True)
                for err in errors:
                    typer.echo(
                        f"  - {err['node']}: {err.get('error', 'Unknown error')}",
                        err=True,
                    )

            if dependency_blocked:
                typer.echo("\nDependency-blocked nodes:", err=True)
                for blocked in dependency_blocked:
                    typer.echo(
                        f"  - {blocked['node']} [id={blocked['node_id']}] "
                        f"(unsafe predecessors: "
                        + ", ".join(
                            f"{label}={outcome}"
                            for label, outcome in zip(
                                blocked["predecessors"],
                                blocked["predecessor_outcomes"],
                            )
                        )
                        + ")",
                        err=True,
                    )

            # TEA-CLI-008: Show skipped phases if stopped due to failure (AC-11)
            if stopped_due_to_failure and skipped_phases:
                phases_str = ", ".join(str(p) for p in skipped_phases)
                typer.echo(f"\nSkipped phases: {phases_str}", err=True)
                typer.echo(
                    "  (Use --dot-dependency-safe-continue to continue safe independent paths)",
                    err=True,
                )

            if not_started:
                typer.echo("", err=True)
                for node_id in not_started:
                    node = parsed.nodes.get(node_id)
                    label = node.label if node else node_id
                    typer.echo(f"Not started: {label} [id={node_id}]", err=True)
                if dot_stop_on_failure:
                    typer.echo(
                        "  (Use --dot-dependency-safe-continue to continue safe independent paths)",
                        err=True,
                    )

            # AC-13: Exit code 1 when any node failed or did not run
            if errors or dependency_blocked or not_started:
                raise typer.Exit(1)
            return

        except DotParseError as e:
            typer.echo(f"Error: Invalid DOT syntax: {e}", err=True)
            raise typer.Exit(1)
        except CircularDependencyError as e:
            typer.echo(f"Error: {e}", err=True)
            raise typer.Exit(1)
        except Exception as e:
            typer.echo(f"Error: {e}", err=True)
            raise typer.Exit(1)

    # Validate file is provided for normal workflow mode
    if file is None:
        typer.echo(
            "Error: Workflow file required (or use --from-dot for DOT files)", err=True
        )
        raise typer.Exit(1)

    # Check mutual exclusivity of --interactive and --stream (AC-2, AC-13)
    if interactive and stream:
        typer.echo("Error: --interactive and --stream are mutually exclusive", err=True)
        raise typer.Exit(1)

    # TEA-CLI-006: Check mutual exclusivity of --show-graph and --stream (AC-8)
    if show_graph and stream:
        typer.echo("Error: --show-graph and --stream are mutually exclusive", err=True)
        raise typer.Exit(1)

    # TEA-REPORT-001d: Validate mutually exclusive report flags
    if report_extended and report_minimal:
        typer.echo(
            "Error: --report-extended and --report-minimal are mutually exclusive",
            err=True,
        )
        raise typer.Exit(1)

    # TEA-REPORT-001d: Store report options in module-level for error handler
    from the_edge_agent.report_cli import configure as configure_report_cli

    configure_report_cli(
        enabled=report_bugs,
        extended=report_extended,
        minimal=report_minimal,
    )

    # TEA-CLI-001: Process --gguf and --backend parameters
    cli_model_path: Optional[str] = None
    cli_backend: Optional[str] = None

    # Validate --backend values (AC-2)
    if backend is not None:
        valid_backends = ("local", "api", "auto")
        if backend.lower() not in valid_backends:
            typer.echo(
                f"Error: --backend must be one of: {', '.join(valid_backends)}. Got: {backend}",
                err=True,
            )
            raise typer.Exit(1)
        cli_backend = backend.lower()

    # Process --gguf parameter (AC-1, AC-3, AC-11, AC-12)
    if gguf is not None:
        # Expand tilde (~) and environment variables ($VAR)
        expanded_path = os.path.expandvars(os.path.expanduser(str(gguf)))
        gguf_path = Path(expanded_path)

        # Validate file exists (AC-9)
        if not gguf_path.exists():
            typer.echo(
                f"Error: GGUF file not found: {gguf_path}",
                err=True,
            )
            raise typer.Exit(1)

        cli_model_path = str(gguf_path.resolve())

        # AC-5: --gguf implies --backend local unless explicitly specified
        if cli_backend is None:
            cli_backend = "local"

    # Handle deprecated flags
    if state:
        typer.echo("Warning: --state is deprecated, use --input", err=True)
        input = input or state
    if state_file:
        typer.echo(
            "Warning: --state-file is deprecated, use --input @file.json", err=True
        )
        input = input or f"@{state_file}"

    # TEA-CLI-001: Resolve file URL to local path (with caching for remote URLs)
    try:
        resolved_file = resolve_file_url(
            file,
            cache=not no_cache,
            cache_only=cache_only,
            cache_dir=cli_cache_dir,
            verbose=verbose > 0,
        )
    except typer.BadParameter as e:
        typer.echo(f"Error: {e}", err=True)
        raise typer.Exit(1)

    # Validate resolved file exists (for local paths)
    if not resolved_file.exists():
        typer.echo(f"Error: Workflow file not found: {resolved_file}", err=True)
        raise typer.Exit(1)

    # YE.8: YAML Overlay Merge Support
    # Load base YAML and apply overlays if specified
    merged_config = None
    if overlay or dump_merged:
        from the_edge_agent.schema.deep_merge import merge_all

        # Load base YAML
        try:
            with open(resolved_file) as f:
                base_config = yaml.safe_load(f)
            if not isinstance(base_config, dict):
                typer.echo(
                    f"Error: Base YAML must be a mapping, got {type(base_config).__name__}",
                    err=True,
                )
                raise typer.Exit(1)
        except yaml.YAMLError as e:
            typer.echo(
                f"Error: Invalid YAML in base file {resolved_file}: {e}", err=True
            )
            raise typer.Exit(1)

        # Load and validate overlay files
        configs = [base_config]
        if overlay:
            for overlay_path in overlay:
                if not overlay_path.exists():
                    typer.echo(
                        f"Error: Overlay file not found: {overlay_path.resolve()}",
                        err=True,
                    )
                    raise typer.Exit(1)
                try:
                    with open(overlay_path) as f:
                        overlay_config = yaml.safe_load(f)
                    if overlay_config is None:
                        # Empty YAML file - treat as empty dict
                        overlay_config = {}
                    if not isinstance(overlay_config, dict):
                        typer.echo(
                            f"Error: Overlay YAML must be a mapping, got {type(overlay_config).__name__} in {overlay_path}",
                            err=True,
                        )
                        raise typer.Exit(1)
                    configs.append(overlay_config)
                except yaml.YAMLError as e:
                    typer.echo(
                        f"Error: Invalid YAML in overlay file {overlay_path}: {e}",
                        err=True,
                    )
                    raise typer.Exit(1)

        # Merge all configs (base + overlays in order, last wins)
        merged_config = merge_all(configs)

        # Handle --dump-merged: output and exit without executing
        if dump_merged:
            yaml_output = yaml.dump(
                merged_config, default_flow_style=False, sort_keys=False
            )
            typer.echo(yaml_output, nl=False)
            raise typer.Exit(0)

    # Parse inputs
    initial_state = parse_input(input)
    secrets_dict = parse_secrets(secrets, secrets_env)

    # Load CLI actions
    cli_actions = load_cli_actions(
        actions_modules=actions_module, actions_files=actions_file
    )

    # TEA-DX-001.2: --trace-file CLI override.
    # Expand ${ENV_VAR} patterns in the supplied path (matches TEA-DX-001.1
    # behavior for settings.trace_file).
    cli_trace_file: Optional[str] = None
    if trace_file is not None:
        cli_trace_file = expand_env_vars(trace_file)

        # AC-4: Force-load the YAML through the dict path so we can inject
        # ``settings.auto_trace: true`` before the engine builds its node
        # graph. Node-level auto-trace wrapping is decided at load time based
        # on ``engine._auto_trace`` — if YAML opts out
        # (``settings.auto_trace: false``), node functions are unwrapped and
        # no spans are emitted, regardless of installed exporters. Forcing
        # the setting here guarantees AC-2 / AC-4 behavior.
        if merged_config is None:
            try:
                with open(resolved_file) as f:
                    merged_config = yaml.safe_load(f)
                if not isinstance(merged_config, dict):
                    typer.echo(
                        "Error: Workflow YAML must be a mapping, got "
                        f"{type(merged_config).__name__}",
                        err=True,
                    )
                    raise typer.Exit(1)
            except yaml.YAMLError as e:
                typer.echo(f"Error loading workflow: {e}", err=True)
                raise typer.Exit(1)
        merged_config.setdefault("settings", {})
        if not isinstance(merged_config["settings"], dict):
            merged_config["settings"] = {}
        merged_config["settings"]["auto_trace"] = True

    # Create engine
    engine_kwargs: Dict[str, Any] = {"actions_registry": cli_actions or {}}
    if cli_trace_file is not None:
        # Wire CLI path through to FileExporter via the existing constructor
        # kwarg. Force exporter to "file" so the FileExporter is installed
        # immediately; YAML's settings.trace_file (if any) is then ignored
        # because ``_configure_from_settings`` only adds exporters when none
        # are already present.
        engine_kwargs["trace_file"] = cli_trace_file
        engine_kwargs["trace_exporter"] = "file"

    try:
        engine = YAMLEngine(**engine_kwargs)
    except (OSError, IOError) as e:
        # AC-12: bad trace path → typer.BadParameter, not a raw traceback
        raise typer.BadParameter(
            f"Cannot open trace file '{cli_trace_file}': {e}",
            param_hint="--trace-file",
        )

    # TEA-CLI-001: Apply CLI overrides for --gguf and --backend
    if cli_model_path or cli_backend:
        engine.cli_overrides = {
            "model_path": cli_model_path,
            "backend": cli_backend,
        }

    # TEA-OBS-003.1: Wire CLI payload-capture flags into engine.cli_overrides
    # so that _configure_llm_payload_capture (called during load_from_file)
    # can pick them up and merge with the YAML setting.
    if trace_llm_payloads or trace_llm_payloads_for:
        engine.cli_overrides.setdefault("trace_llm_payloads", False)
        if trace_llm_payloads:
            engine.cli_overrides["trace_llm_payloads"] = True
        if trace_llm_payloads_for:
            engine.cli_overrides["trace_llm_payloads_for"] = list(
                trace_llm_payloads_for
            )

    # TEA-BUILTIN-012.3: Configure secrets backend from CLI flags
    if secrets_backend:
        try:
            from the_edge_agent.secrets import create_secrets_backend

            backend_opts = {}
            if secrets_backend_opts:
                try:
                    backend_opts = json.loads(secrets_backend_opts)
                except json.JSONDecodeError as e:
                    typer.echo(
                        f"Error: Invalid JSON in --secrets-backend-opts: {e}", err=True
                    )
                    raise typer.Exit(1)
            engine._secrets_backend = create_secrets_backend(
                secrets_backend, **backend_opts
            )
            engine.secrets = engine._secrets_backend.get_all()
            logging.getLogger(__name__).debug(
                f"Configured secrets backend from CLI: {secrets_backend}"
            )
        except Exception as e:
            typer.echo(f"Error: Failed to configure secrets backend: {e}", err=True)
            raise typer.Exit(1)
    elif secrets_dict:
        engine.secrets = secrets_dict

    # TEA-DX-001.2 AC-4: Inject ``settings.auto_trace = true`` into the YAML
    # config when --trace-file is set. The engine resets ``_auto_trace`` from
    # settings during ``load_from_file``/``load_from_dict``, so simply
    # pre-setting the flag on the engine instance is not durable. Mutating
    # the settings dict at YAML load time makes AC-4 robust.
    def _force_auto_trace_in_config(cfg: Dict[str, Any]) -> Dict[str, Any]:
        cfg = dict(cfg) if cfg else {}
        settings_block = dict(cfg.get("settings") or {})
        settings_block["auto_trace"] = True
        cfg["settings"] = settings_block
        return cfg

    if cli_trace_file is not None and merged_config is None:
        try:
            with open(str(resolved_file), "r") as _fh:
                merged_config = yaml.safe_load(_fh) or {}
        except Exception as e:
            typer.echo(f"Error loading workflow: {e}", err=True)
            raise typer.Exit(1)

    if cli_trace_file is not None and merged_config is not None:
        merged_config = _force_auto_trace_in_config(merged_config)

    try:
        # YE.8: Use merged config if overlays were applied, otherwise load from file
        if merged_config is not None:
            graph = engine.load_from_dict(merged_config)
        else:
            graph = engine.load_from_file(str(resolved_file))
    except Exception as e:
        typer.echo(f"Error loading workflow: {e}", err=True)
        raise typer.Exit(1)

    # TEA-DX-001.2 AC-4: defensive re-affirmation post-load.
    if cli_trace_file is not None:
        engine._auto_trace = True

    # Merge YAML's initial_state with CLI input (CLI input takes precedence)
    # This allows workflows to define default state values in initial_state
    engine_config = getattr(engine, "_config", {})
    yaml_initial_state = engine_config.get("initial_state", {})
    if yaml_initial_state:
        # YAML initial_state provides defaults, CLI input overrides them
        merged_initial_state = {**yaml_initial_state, **initial_state}
        initial_state = merged_initial_state

    # TEA-KIROKU-005: graph is already compiled by load_from_file with inline interrupts
    # Only add CLI-specified interrupt points on top of inline ones
    compiled = graph

    # Apply additional interrupt points from CLI flags
    if interrupt_before:
        nodes = [n.strip() for n in interrupt_before.split(",")]
        # Merge with existing interrupt_before (don't override)
        for node in nodes:
            if node not in compiled.interrupt_before:
                compiled.interrupt_before.append(node)
    if interrupt_after:
        nodes = [n.strip() for n in interrupt_after.split(",")]
        # Merge with existing interrupt_after (don't override)
        for node in nodes:
            if node not in compiled.interrupt_after:
                compiled.interrupt_after.append(node)

    # Interactive mode requires checkpointing (AC-14)
    if interactive:
        cp_path = checkpoint_dir if checkpoint_dir else Path("/tmp/tea_checkpoints")
    else:
        cp_path = checkpoint_dir if checkpoint_dir else Path("./checkpoints")

    # Determine checkpoint directory (for non-interactive mode)
    cp_dir = str(cp_path)

    # Interactive mode branch (TEA-CLI-005c)
    if interactive:
        from the_edge_agent.interactive import InteractiveRunner

        # Get engine config for workflow name and interview settings
        engine_config = getattr(engine, "_config", {})

        # Store workflow name for banner
        engine.workflow_name = engine_config.get("name", "") or file.stem

        # Extract interview config from YAML settings (TEA-KIROKU-004)
        settings = engine_config.get("settings", {})
        interview_config = settings.get("interview", {})

        # Parse key lists
        question_keys = [k.strip() for k in question_key.split(",")]
        complete_keys = [k.strip() for k in complete_key.split(",")]
        display_keys_list = (
            [k.strip() for k in display_key.split(",")] if display_key else None
        )

        runner = InteractiveRunner(
            engine=engine,
            graph=compiled,
            question_keys=question_keys,
            response_key=response_key,
            complete_keys=complete_keys,
            skip_response=skip_response,
            display_keys=display_keys_list,
            display_format=display_format,
            checkpoint_dir=cp_path,
            input_timeout=input_timeout,
            interview_config=interview_config,  # TEA-KIROKU-004
        )

        try:
            final_state = runner.run(initial_state)
            # Exit cleanly
            return
        except Exception as e:
            typer.echo(f"Error in interactive mode: {e}", err=True)
            raise typer.Exit(1)

    # TEA-PARALLEL-001.2: Scoped execution mode (for remote parallel branches)
    if entry_point or exit_point:
        # Warn if entry_point used without input
        if entry_point and not input:
            typer.echo(
                "Warning: --entry-point without --input means starting with empty state",
                err=True,
            )

        # Default entry_point to __start__ if only exit_point specified
        effective_entry = entry_point or "__start__"
        # Default exit_point to __end__ if only entry_point specified
        effective_exit = exit_point or "__end__"

        if not quiet:
            typer.echo("=" * 80)
            typer.echo(
                f"Running scoped execution: {effective_entry} → (stop before {effective_exit})"
            )
            typer.echo(f"Workflow: {file}")
            typer.echo("=" * 80)
            if initial_state:
                typer.echo(f"\nInitial state: {json.dumps(initial_state, indent=2)}\n")

        try:
            result = compiled.execute_scoped(
                initial_state=initial_state,
                entry_point=effective_entry,
                exit_point=effective_exit,
            )

            # Check for scoped execution errors
            if "_scoped_error" in result:
                error_info = result["_scoped_error"]
                typer.echo(
                    f"Error in node '{error_info['node']}': {error_info['error']}",
                    err=True,
                )
                raise typer.Exit(1)

            # Write output to file if requested
            if output_file:
                with open(output_file, "w") as f:
                    json.dump(result, f, indent=2, cls=TeaJSONEncoder)
                if not quiet:
                    typer.echo(f"\nOutput written to: {output_file}")

            if not quiet:
                typer.echo("\n" + "=" * 80)
                typer.echo("✓ Scoped execution completed")
                typer.echo("=" * 80)
                typer.echo(
                    f"Final state: {json.dumps(result, indent=2, cls=TeaJSONEncoder)}"
                )

        except ValueError as e:
            # Validation errors from execute_scoped
            typer.echo(f"Error: {e}", err=True)
            raise typer.Exit(1)
        except RuntimeError as e:
            typer.echo(f"Error: {e}", err=True)
            raise typer.Exit(1)

        return  # Exit after scoped execution

    # TEA-CLI-006: Initialize graph progress tracker if --show-graph is enabled
    graph_tracker = None
    use_ansi_updates = False
    if show_graph:
        from the_edge_agent.graph_renderer import (
            GraphProgressTracker,
            NodeState,
            render_simple_progress,
        )

        engine_config = getattr(engine, "_config", {})
        graph_tracker = GraphProgressTracker(compiled, engine_config)
        use_ansi_updates = is_interactive_terminal()

        # AC-2: Display initial graph before execution starts
        if use_ansi_updates:
            typer.echo(graph_tracker.render())
        else:
            # Non-TTY: show graph once at start, then use simple text progress
            typer.echo("[Graph Progress - Non-TTY mode]")
            typer.echo(graph_tracker.render())

    if not quiet and not stream and not show_graph:
        typer.echo("=" * 80)
        typer.echo(f"Running agent from: {file}")
        typer.echo("=" * 80)
        if initial_state:
            typer.echo(f"\nInitial state: {json.dumps(initial_state, indent=2)}\n")

    if stream:
        emit_ndjson_event("start", workflow=str(file))

    # Execute
    current_state = initial_state
    checkpoint_path = None
    previous_node = None  # Track for --show-graph state transitions

    # TEA-BUILTIN-005.5: Generate Mermaid graph for Opik visualization
    # Graph is attached to the Opik trace if enabled in YAML settings
    # Using start_as_current_trace() so LLM calls become child spans
    from contextlib import nullcontext

    mermaid_graph = None
    opik_context_manager = nullcontext()  # Default: no-op context
    opik_enabled = False

    try:
        mermaid_graph = engine.get_mermaid_graph()
        if mermaid_graph:
            logging.getLogger(__name__).debug(
                "Generated Mermaid graph for Opik visualization"
            )
            # Check if Opik is configured in YAML settings
            engine_config = getattr(engine, "_config", {})
            opik_settings = engine_config.get("settings", {}).get("opik", {})
            if opik_settings.get("enabled", False):
                try:
                    import opik

                    # Use start_as_current_trace so all LLM calls become children
                    project_name = opik_settings.get("project_name", "default")
                    trace_name = engine_config.get("name", str(file))
                    opik_context_manager = opik.start_as_current_trace(
                        name=trace_name,
                        project_name=project_name,
                        metadata={
                            "_opik_graph_definition": {
                                "format": "mermaid",
                                "data": mermaid_graph,
                            }
                        },
                    )
                    opik_enabled = True
                    logging.getLogger(__name__).debug(
                        f"Opik tracing enabled for project: {project_name}"
                    )
                except ImportError:
                    pass  # Opik not installed
                except Exception as e:
                    logging.getLogger(__name__).debug(
                        f"Could not create Opik trace context: {e}"
                    )
    except Exception as e:
        logging.getLogger(__name__).debug(f"Could not generate Mermaid graph: {e}")

    # TEA-BUILTIN-005.5: Enter opik context if enabled (exit in finally block)
    # TEA-BUILTIN-005.6: Also create a wrapper span to keep span stack non-empty
    # This prevents the trace from being popped when individual LLM spans end
    opik_trace = None
    opik_wrapper_span = None
    if opik_enabled:
        try:
            opik_trace = opik_context_manager.__enter__()
            # TEA-BUILTIN-005.6: Create wrapper span to prevent trace context loss
            # When track_openai spans end, they check if span stack is empty.
            # If empty, the trace is popped (Opik SDK behavior).
            # By keeping a wrapper span active, the stack is never empty.
            from opik import context_storage
            from opik.api_objects import span as opik_span
            from opik import datetime_helpers
            from opik.api_objects import helpers as opik_helpers

            wrapper_span_data = opik_span.SpanData(
                id=opik_helpers.generate_id(),
                trace_id=opik_trace.id,
                parent_span_id=None,
                start_time=datetime_helpers.local_timestamp(),
                name=f"{trace_name}_execution",
                type="general",
                metadata={"_tea_wrapper_span": True},
                project_name=project_name,
            )
            context_storage.add_span_data(wrapper_span_data)
            opik_wrapper_span = wrapper_span_data
            logging.getLogger(__name__).debug(
                f"Created Opik wrapper span to preserve trace context: {wrapper_span_data.id}"
            )
        except Exception as e:
            logging.getLogger(__name__).debug(f"Could not enter Opik context: {e}")

    # TEA-DX-001.7: Heartbeat timing state. We use wall-clock delta between
    # consecutive engine events instead of an explicit ``node_start`` event
    # (the engine does not emit one). The sequential cursor is reset only when
    # the run starts. Per-branch cursors track parallel branches independently
    # so interleaved branches do not cross-contaminate timing.
    heartbeat_seq_cursor = time.monotonic() if heartbeat else None
    heartbeat_branch_cursors: Dict[str, float] = {}

    # TEA-DX-001.3: --debug-state per-node state dump state.
    debug_state_dir: Optional[Path] = None
    debug_state_step = 0
    if debug_state is not None:
        debug_state_dir = Path(debug_state)
        debug_state_dir.mkdir(parents=True, exist_ok=True)
        # AC-12: Loud startup banner that survives --quiet so operators do
        # not accidentally leave this on in production / CI.
        typer.echo(
            f"WARNING: --debug-state is enabled (dir: {debug_state_dir}). "
            f"Captured state may contain sensitive data; intended for "
            f"development only.",
            err=True,
        )

    def _safe_node_name(name: Optional[str]) -> str:
        """Sanitize a node name for use in a filename (path-traversal safe)."""
        if not name:
            return "_"
        # Allow alnum, dash, underscore. Replace everything else with _.
        cleaned = re.sub(r"[^A-Za-z0-9_\-]", "_", str(name))
        return cleaned[:128] or "_"

    def _dump_state(
        prefix: str, node_name: Optional[str], state_obj: Any,
        traceback_str: Optional[str] = None,
    ) -> None:
        """Write a per-node JSON state dump. Errors are swallowed."""
        nonlocal debug_state_step
        if debug_state_dir is None:
            return
        try:
            debug_state_step += 1
            payload = {
                "step": debug_state_step,
                "node": node_name,
                "state": state_obj,
            }
            if traceback_str is not None:
                payload["traceback"] = traceback_str
            fname = (
                f"{debug_state_step:02d}-{prefix}-"
                f"{_safe_node_name(node_name)}.json"
            )
            target = debug_state_dir / fname
            with open(target, "w", encoding="utf-8") as fh:
                json.dump(payload, fh, indent=2, cls=TeaJSONEncoder, default=str)
        except Exception as exc:
            logging.getLogger(__name__).debug(
                f"--debug-state: could not write dump for {node_name}: {exc}"
            )

    try:
        while True:
            completed = False

            for event in compiled.stream(current_state, checkpoint=checkpoint_path):
                event_type = event.get("type")
                node = event.get("node")

                # TEA-DX-001.7: Emit one-line heartbeat per node completion.
                # Independent of --quiet/--stream/--show-graph (AC-1, AC-3, AC-4,
                # AC-7). Goes to stderr only (AC-4). Default-off (AC-5).
                if heartbeat:
                    now = time.monotonic()
                    if event_type == "state":
                        # Sequential / fan-in node completion (AC-2, AC-10).
                        baseline = heartbeat_seq_cursor or now
                        emit_heartbeat(node, now - baseline)
                        heartbeat_seq_cursor = now
                    elif event_type == "error":
                        # Sequential failure (AC-6, AC-15).
                        baseline = heartbeat_seq_cursor or now
                        emit_heartbeat(node, now - baseline, failed=True)
                        heartbeat_seq_cursor = now
                    elif event_type == "parallel_state":
                        # Static-parallel branch node completion (AC-9, AC-16).
                        branch = event.get("branch") or node or ""
                        baseline = heartbeat_branch_cursors.get(
                            branch, heartbeat_seq_cursor or now
                        )
                        emit_heartbeat(node, now - baseline, branch=branch)
                        heartbeat_branch_cursors[branch] = now
                    elif event_type == "parallel_error":
                        # Static-parallel branch failure (AC-6, AC-9, AC-15).
                        branch = event.get("branch") or node or ""
                        baseline = heartbeat_branch_cursors.get(
                            branch, heartbeat_seq_cursor or now
                        )
                        emit_heartbeat(
                            node, now - baseline, failed=True, branch=branch
                        )
                        heartbeat_branch_cursors[branch] = now

                # TEA-DX-001.3: --debug-state per-node JSON dumps.
                # AC-13 engine-event mapping:
                #   - sequential / fan-in node completion → dump on `state`
                #   - sequential failure                  → dump on `error`
                #   - parallel parent / dynamic_parallel  → dump once on the
                #       parent's own `state` event (the engine emits one
                #       `state` event for the fan-out parent and one for
                #       the fan-in node).
                #   - per-branch `parallel_state` / `parallel_error` /
                #       `branch_complete` events do NOT trigger dumps —
                #       they would violate AC-9 by writing N files for an
                #       N-branch fan-out.
                # We never inspect 'final' — final state is captured by
                # the existing --output mechanism.
                if debug_state_dir is not None:
                    if event_type == "state":
                        _dump_state(
                            "after", node, event.get("state", {})
                        )
                    elif event_type == "error":
                        _dump_state(
                            "FAILED", node, event.get("state", {}),
                            traceback_str=str(event.get("error", "")),
                        )

                # TEA-CLI-006: Process graph progress events from engine queue
                # These events are emitted by dynamic_parallel nodes for --show-graph
                if show_graph and hasattr(engine, "_graph_event_queue"):
                    while engine._graph_event_queue:
                        graph_event = engine._graph_event_queue.pop(0)
                        graph_event_type = graph_event.get("type")
                        if graph_event_type == "parallel_start":
                            items = graph_event.get("items", [])
                            parent = graph_event.get("node")
                            if parent and items and graph_tracker:
                                graph_tracker.register_parallel_items(parent, items)
                                if use_ansi_updates:
                                    typer.echo(graph_tracker.render_with_update())
                                else:
                                    typer.echo(f"\n[Parallel items for {parent}]")
                                    typer.echo(graph_tracker.render())

                if stream:
                    # Emit NDJSON events
                    if event_type == "state":
                        emit_ndjson_event(
                            "node_complete", node=node, state=event.get("state", {})
                        )
                    elif event_type in [
                        "interrupt_before",
                        "interrupt_after",
                        "interrupt",
                    ]:
                        emit_ndjson_event(
                            "interrupt", node=node, state=event.get("state", {})
                        )
                    elif event_type == "final":
                        final_state = event.get("state", {})
                        # TEA-PARALLEL-001.2: Write output to file if requested
                        if output_file:
                            with open(output_file, "w") as f:
                                json.dump(final_state, f, indent=2, cls=TeaJSONEncoder)
                        emit_ndjson_event("complete", state=final_state)
                        # TEA-CLI-008: Check fail-on-state conditions (AC-2, AC-5)
                        matched = check_fail_on_state(final_state, fail_conditions)
                        if matched:
                            typer.echo(f"Exit condition matched: {matched}", err=True)
                            raise typer.Exit(1)
                        completed = True
                        break
                    elif event_type == "error":
                        emit_ndjson_event(
                            "error", node=node, error=str(event.get("error", ""))
                        )
                        raise typer.Exit(1)
                elif show_graph:
                    # TEA-CLI-006: Graph progress display mode
                    if event_type == "parallel_start":
                        # Register parallel items dynamically
                        items = event.get("items", [])
                        parent = event.get("node")
                        if parent and items:
                            graph_tracker.register_parallel_items(parent, items)
                            # Refresh display to show new parallel structure
                            if use_ansi_updates:
                                typer.echo(graph_tracker.render_with_update())
                            else:
                                # Non-TTY: re-render to show expanded items
                                typer.echo(f"\n[Parallel items for {parent}]")
                                typer.echo(graph_tracker.render())

                    elif event_type == "parallel_item_start":
                        # Mark specific parallel item as running
                        parent = event.get("node")
                        item = event.get("item")
                        if parent and item:
                            graph_tracker.mark_parallel_item_running(parent, item)
                            # Refresh display
                            if use_ansi_updates:
                                typer.echo(graph_tracker.render_with_update())

                    elif event_type == "parallel_item_complete":
                        # Mark specific parallel item as completed
                        parent = event.get("node")
                        item = event.get("item")
                        if parent and item:
                            graph_tracker.mark_parallel_item_completed(parent, item)
                            # Refresh display
                            if use_ansi_updates:
                                typer.echo(graph_tracker.render_with_update())

                    elif event_type == "parallel_complete":
                        # All parallel items complete, mark parent as complete
                        parent = event.get("node")
                        if parent:
                            graph_tracker.mark_completed(parent)
                            # Refresh display
                            if use_ansi_updates:
                                typer.echo(graph_tracker.render_with_update())

                    elif event_type == "state":
                        # AC-3, AC-4: Mark previous node complete, mark current running
                        if previous_node and previous_node not in (
                            "__start__",
                            "__end__",
                        ):
                            graph_tracker.mark_completed(previous_node)
                        if node and node not in ("__start__", "__end__"):
                            graph_tracker.mark_running(node)

                        # AC-5: Refresh graph display
                        if use_ansi_updates:
                            # Use ANSI escape to update in place
                            typer.echo(graph_tracker.render_with_update())
                        else:
                            # Non-TTY fallback (AC-11 from dev notes)
                            if previous_node:
                                typer.echo(
                                    render_simple_progress(
                                        previous_node, NodeState.COMPLETED
                                    )
                                )
                            if node:
                                typer.echo(
                                    render_simple_progress(node, NodeState.RUNNING)
                                )

                        previous_node = node

                    elif event_type in [
                        "interrupt_before",
                        "interrupt_after",
                        "interrupt",
                    ]:
                        state = event.get("state", {})
                        # Show interrupt info even in graph mode
                        if not quiet:
                            typer.echo(f"\n⏸  Interrupt at: {node}")
                            typer.echo(
                                f"   State: {json.dumps(state, indent=2, cls=TeaJSONEncoder)}"
                            )

                        checkpoint_path = event.get("checkpoint_path")

                        if auto_continue:
                            if not quiet:
                                typer.echo("   (auto-continuing...)")
                            current_state = state
                            break

                        if not is_interactive_terminal():
                            typer.echo(
                                "   (non-TTY detected, auto-continuing...)", err=True
                            )
                            current_state = state
                            break

                        updated_state = handle_interrupt_interactive(event, cp_dir)
                        if updated_state is None:
                            raise typer.Exit(1)

                        current_state = updated_state
                        break

                    elif event_type == "error":
                        if not quiet:
                            typer.echo(f"\n✗ Error at {node}: {event.get('error')}")
                        raise typer.Exit(1)

                    elif event_type == "final":
                        # AC-4, AC-5: Mark all nodes complete and show final graph
                        if previous_node and previous_node not in (
                            "__start__",
                            "__end__",
                        ):
                            graph_tracker.mark_completed(previous_node)
                        graph_tracker.mark_all_completed()

                        if use_ansi_updates:
                            typer.echo(graph_tracker.render_with_update())
                        else:
                            if previous_node:
                                typer.echo(
                                    render_simple_progress(
                                        previous_node, NodeState.COMPLETED
                                    )
                                )
                            typer.echo("[Execution Complete]")

                        final_state = event.get("state", {})
                        # TEA-PARALLEL-001.2: Write output to file if requested
                        if output_file:
                            with open(output_file, "w") as f:
                                json.dump(final_state, f, indent=2, cls=TeaJSONEncoder)
                            if not quiet:
                                typer.echo(f"\nOutput written to: {output_file}")

                        # AC-9: With --quiet, suppress final state output but graph was shown
                        if not quiet:
                            typer.echo("\n" + "=" * 80)
                            typer.echo("✓ Completed")
                            typer.echo("=" * 80)
                            typer.echo(
                                f"Final state: {json.dumps(final_state, indent=2, cls=TeaJSONEncoder)}"
                            )
                        # TEA-CLI-008: Check fail-on-state conditions (AC-2, AC-5)
                        matched = check_fail_on_state(final_state, fail_conditions)
                        if matched:
                            typer.echo(f"Exit condition matched: {matched}", err=True)
                            raise typer.Exit(1)
                        completed = True
                        break
                else:
                    # Standard output
                    if event_type == "state":
                        if not quiet:
                            typer.echo(f"✓ {node}")

                    elif event_type in [
                        "interrupt_before",
                        "interrupt_after",
                        "interrupt",
                    ]:
                        state = event.get("state", {})
                        if not quiet:
                            typer.echo(f"⏸  Interrupt at: {node}")
                            typer.echo(
                                f"   State: {json.dumps(state, indent=2, cls=TeaJSONEncoder)}"
                            )

                        checkpoint_path = event.get("checkpoint_path")

                        if auto_continue:
                            if not quiet:
                                typer.echo("   (auto-continuing...)")
                            current_state = state
                            break

                        if not is_interactive_terminal():
                            typer.echo(
                                "   (non-TTY detected, auto-continuing...)", err=True
                            )
                            current_state = state
                            break

                        updated_state = handle_interrupt_interactive(event, cp_dir)
                        if updated_state is None:
                            raise typer.Exit(1)

                        current_state = updated_state
                        break

                    elif event_type == "error":
                        if not quiet:
                            typer.echo(f"✗ Error at {node}: {event.get('error')}")
                        raise typer.Exit(1)

                    elif event_type == "final":
                        final_state = event.get("state", {})
                        # TEA-PARALLEL-001.2: Write output to file if requested
                        if output_file:
                            with open(output_file, "w") as f:
                                json.dump(final_state, f, indent=2, cls=TeaJSONEncoder)
                            if not quiet:
                                typer.echo(f"\nOutput written to: {output_file}")
                        if not quiet:
                            typer.echo("\n" + "=" * 80)
                            typer.echo("✓ Completed")
                            typer.echo("=" * 80)
                            typer.echo(
                                f"Final state: {json.dumps(final_state, indent=2, cls=TeaJSONEncoder)}"
                            )
                        # TEA-CLI-008: Check fail-on-state conditions (AC-2, AC-5)
                        matched = check_fail_on_state(final_state, fail_conditions)
                        if matched:
                            typer.echo(f"Exit condition matched: {matched}", err=True)
                            raise typer.Exit(1)
                        completed = True
                        break

            if completed:
                break

            if event_type not in ["interrupt_before", "interrupt_after", "interrupt"]:
                break

    except KeyboardInterrupt:
        typer.echo("\n\nExecution interrupted by user (Ctrl+C)", err=True)
        raise typer.Exit(130)
    finally:
        # TEA-BUILTIN-005.5: Exit Opik context if we entered one
        if opik_enabled and opik_context_manager is not None:
            try:
                # TEA-BUILTIN-005.6: End and log wrapper span before exiting trace
                if opik_wrapper_span is not None:
                    try:
                        from opik import context_storage, datetime_helpers
                        from opik.api_objects import opik_client

                        # Pop wrapper span from context stack
                        context_storage.pop_span_data(ensure_id=opik_wrapper_span.id)

                        # Set end time and log span to Opik
                        opik_wrapper_span.init_end_time()
                        client = opik_client.get_client_cached()
                        client.span(**opik_wrapper_span.as_parameters)
                        logging.getLogger(__name__).debug(
                            f"Ended Opik wrapper span: {opik_wrapper_span.id}"
                        )
                    except Exception as span_err:
                        logging.getLogger(__name__).debug(
                            f"Could not end Opik wrapper span: {span_err}"
                        )

                # Flush Opik to ensure all spans are uploaded before trace ends
                try:
                    import opik

                    opik.flush()
                    logging.getLogger(__name__).debug("Flushed Opik spans")
                except Exception as flush_err:
                    logging.getLogger(__name__).debug(
                        f"Could not flush Opik: {flush_err}"
                    )

                exc_info = sys.exc_info()
                opik_context_manager.__exit__(*exc_info)
                logging.getLogger(__name__).debug("Exited Opik trace context")
            except Exception as e:
                logging.getLogger(__name__).debug(f"Could not exit Opik context: {e}")


@app.command()
def resume(
    checkpoint: Path = typer.Argument(..., help="Path to checkpoint file"),
    workflow: Path = typer.Option(
        ..., "--workflow", "-w", help="Original workflow YAML"
    ),
    input: Optional[str] = typer.Option(
        None, "--input", "-i", help="State updates as JSON or @file.json"
    ),
    secrets: Optional[str] = typer.Option(
        None, "--secrets", help="Secrets as JSON or @file.json"
    ),
    secrets_env: Optional[str] = typer.Option(
        None, "--secrets-env", help="Load secrets from env vars with prefix"
    ),
    secrets_backend: Optional[str] = typer.Option(
        None,
        "--secrets-backend",
        help="Secrets backend: env, aws, azure, gcp, vault (default: env)",
    ),
    secrets_backend_opts: Optional[str] = typer.Option(
        None,
        "--secrets-backend-opts",
        help='Backend options as JSON (e.g., \'{"region": "us-east-1"}\')',
    ),
    stream: bool = typer.Option(
        False, "--stream", "-s", help="Output events as NDJSON"
    ),
    auto_continue: bool = typer.Option(
        False, "--auto-continue", help="Skip interactive prompts at interrupts"
    ),
    verbose: int = typer.Option(
        0, "--verbose", "-v", count=True, help="Increase verbosity"
    ),
    quiet: bool = typer.Option(
        False, "--quiet", "-q", help="Suppress non-error output"
    ),
):
    """Resume execution from a checkpoint."""
    setup_logging(verbose, quiet)

    # Validate files exist
    if not checkpoint.exists():
        typer.echo(f"Error: Checkpoint file not found: {checkpoint}", err=True)
        raise typer.Exit(1)
    if not workflow.exists():
        typer.echo(f"Error: Workflow file not found: {workflow}", err=True)
        raise typer.Exit(1)

    # Load checkpoint
    try:
        cp_data = load_checkpoint(str(checkpoint))
        checkpoint_state = cp_data.get("state", {})
        checkpoint_node = cp_data.get("node", "unknown")
    except Exception as e:
        typer.echo(f"Error loading checkpoint: {e}", err=True)
        raise typer.Exit(1)

    # Parse state updates and merge
    updates = parse_input(input)
    merged_state = deep_merge(checkpoint_state.copy(), updates)

    secrets_dict = parse_secrets(secrets, secrets_env)

    if not quiet:
        typer.echo(f"Resuming from checkpoint: {checkpoint}")
        typer.echo(f"Interrupted node: {checkpoint_node}")

    # Create engine and load workflow
    engine = YAMLEngine(actions_registry={})

    # TEA-BUILTIN-012.3: Configure secrets backend from CLI flags
    if secrets_backend:
        try:
            from the_edge_agent.secrets import create_secrets_backend

            backend_opts = {}
            if secrets_backend_opts:
                try:
                    backend_opts = json.loads(secrets_backend_opts)
                except json.JSONDecodeError as e:
                    typer.echo(
                        f"Error: Invalid JSON in --secrets-backend-opts: {e}", err=True
                    )
                    raise typer.Exit(1)
            engine._secrets_backend = create_secrets_backend(
                secrets_backend, **backend_opts
            )
            engine.secrets = engine._secrets_backend.get_all()
        except Exception as e:
            typer.echo(f"Error: Failed to configure secrets backend: {e}", err=True)
            raise typer.Exit(1)
    elif secrets_dict:
        engine.secrets = secrets_dict

    try:
        graph = engine.load_from_file(str(workflow))
    except Exception as e:
        typer.echo(f"Error loading workflow: {e}", err=True)
        raise typer.Exit(1)

    compiled = graph.compile()

    if stream:
        emit_ndjson_event("resume", workflow=str(workflow), checkpoint=str(checkpoint))

    try:
        for event in compiled.stream(merged_state, checkpoint=str(checkpoint)):
            event_type = event.get("type")
            node = event.get("node")

            if stream:
                if event_type == "state":
                    emit_ndjson_event(
                        "node_complete", node=node, state=event.get("state", {})
                    )
                elif event_type == "final":
                    emit_ndjson_event("complete", state=event.get("state", {}))
                    break
                elif event_type == "error":
                    emit_ndjson_event(
                        "error", node=node, error=str(event.get("error", ""))
                    )
                    raise typer.Exit(1)
            else:
                if event_type == "state":
                    if not quiet:
                        typer.echo(f"✓ {node}")
                elif event_type == "final":
                    if not quiet:
                        typer.echo("\n" + "=" * 80)
                        typer.echo("✓ Completed")
                        typer.echo("=" * 80)
                        typer.echo(
                            f"Final state: {json.dumps(event.get('state', {}), indent=2, cls=TeaJSONEncoder)}"
                        )
                    break
                elif event_type == "error":
                    if not quiet:
                        typer.echo(f"✗ Error at {node}: {event.get('error')}")
                    raise typer.Exit(1)

    except KeyboardInterrupt:
        typer.echo("\n\nExecution interrupted by user (Ctrl+C)", err=True)
        raise typer.Exit(130)


@app.command()
def validate(
    file: Path = typer.Argument(..., help="Path to workflow YAML file"),
    detailed: bool = typer.Option(
        False, "--detailed", help="Show detailed validation info"
    ),
    strict: bool = typer.Option(
        False,
        "--strict",
        help=(
            "Promote soft warnings (unreferenced nodes, dead state-key "
            "references) to errors. Best-effort static analysis with known "
            "false-positive risk."
        ),
    ),
):
    """
    Validate a workflow without executing nodes (TEA-DX-001.6).

    Performs structural checks only; does NOT execute `run:` blocks,
    instantiate LLM clients, open LTM connections, or read API-key
    environment variables.

    Checks performed:
      - YAML parse errors
      - Required top-level fields (nodes)
      - Node-name uniqueness
      - Edge from/to references declared nodes (or __start__/__end__)
      - dynamic_parallel: exactly one of action/steps/subgraph + valid fan_in
      - parallel edges have fan_in target
      - condition: expressions parse as valid Jinja2
      - goto targets reference declared nodes

    Not checked (out of scope for v1):
      - Semantic correctness of `run:` block contents
      - Runtime template undefined errors
      - LLM API availability or credentials
      - LTM/storage backend reachability
    """
    # Lazy import: keep validate's import surface minimal so AC-13's allow-list
    # is not violated when running this command in isolation.
    from the_edge_agent.yaml_validation import (
        validate_workflow,
        format_error,
    )

    if not file.exists():
        typer.echo(f"Error: File not found: {file}", err=True)
        raise typer.Exit(1)

    errors = validate_workflow(str(file), strict=strict)

    if detailed and not any(e.code == "YAML_PARSE" for e in errors):
        try:
            config = yaml.safe_load(file.read_text())
        except yaml.YAMLError:
            config = None
        if isinstance(config, dict):
            typer.echo(f"Workflow: {config.get('name', 'unnamed')}")
            if config.get("description"):
                typer.echo(f"Description: {config.get('description')}")
            nodes = config.get("nodes", []) or []
            typer.echo(f"\nNodes: {len(nodes)}")
            for node in nodes:
                if not isinstance(node, dict):
                    continue
                name = node.get("name", "unnamed")
                action = node.get("uses") or node.get("action")
                if action:
                    typer.echo(f"  - {name} (uses: {action})")
                else:
                    typer.echo(f"  - {name}")
            edges = config.get("edges", []) or []
            typer.echo(f"\nEdges: {len(edges)}")
            for edge in edges:
                if not isinstance(edge, dict):
                    continue
                from_node = edge.get("from", "?")
                to_node = edge.get("to")
                targets = edge.get("targets")
                if to_node:
                    typer.echo(f"  - {from_node} -> {to_node}")
                if targets:
                    for result, target in targets.items():
                        typer.echo(f"  - {from_node} --[{result}]--> {target}")
            typer.echo("")

    if errors:
        for err in errors:
            typer.echo(format_error(err, str(file)), err=True)
            typer.echo("", err=True)
        # Summary line.
        n_err = sum(1 for e in errors if e.is_error())
        n_warn = sum(1 for e in errors if e.is_warning())
        summary_parts = []
        if n_err:
            summary_parts.append(f"{n_err} error(s)")
        if n_warn:
            summary_parts.append(f"{n_warn} warning(s)")
        typer.echo(
            f"FAIL: {file} ({', '.join(summary_parts)})",
            err=True,
        )
        raise typer.Exit(1)

    # Success — count nodes/edges from parsed config.
    try:
        config = yaml.safe_load(file.read_text())
    except yaml.YAMLError:
        config = {}
    if not isinstance(config, dict):
        config = {}
    n_nodes = len(config.get("nodes", []) or [])
    n_edges = len(config.get("edges", []) or [])
    typer.echo(
        f"OK: {file} ({n_nodes} nodes, {n_edges} edges) "
        f"[structural checks only — run blocks not executed]"
    )


@app.command()
def inspect(
    file: Path = typer.Argument(..., help="Path to workflow YAML file"),
    format: OutputFormat = typer.Option(
        OutputFormat.text, "--format", "-f", help="Output format (text, json, dot)"
    ),
):
    """Inspect workflow structure."""
    if not file.exists():
        typer.echo(f"Error: File not found: {file}", err=True)
        raise typer.Exit(1)

    try:
        content = file.read_text()
        config = yaml.safe_load(content)
    except yaml.YAMLError as e:
        typer.echo(f"Error: Invalid YAML syntax: {e}", err=True)
        raise typer.Exit(1)

    if format == OutputFormat.json:
        print(json.dumps(config, indent=2))

    elif format == OutputFormat.dot:
        name = config.get("name", "workflow").replace("-", "_")
        print(f"digraph {name} {{")
        print("  rankdir=TB;")
        print("  node [shape=box];")
        print()
        print('  "__start__" [label="START", shape=ellipse];')
        print('  "__end__" [label="END", shape=ellipse];')
        print()

        # Nodes
        for node in config.get("nodes", []):
            node_name = node.get("name", "unnamed")
            action = node.get("uses") or node.get("action")
            if node.get("run"):
                label = f"{node_name}\\n(lua)"
            elif action:
                label = f"{node_name}\\n[{action}]"
            else:
                label = node_name
            print(f'  "{node_name}" [label="{label}"];')

        print()

        # Edges
        for edge in config.get("edges", []):
            from_node = edge.get("from", "__start__")
            to_node = edge.get("to")
            condition = edge.get("condition") or edge.get("when")
            targets = edge.get("targets")
            parallel = edge.get("parallel")

            if to_node:
                if condition:
                    condition_escaped = condition.replace('"', '\\"')
                    print(
                        f'  "{from_node}" -> "{to_node}" [label="when: {condition_escaped}"];'
                    )
                else:
                    print(f'  "{from_node}" -> "{to_node}";')

            if targets:
                for result, target in targets.items():
                    print(f'  "{from_node}" -> "{target}" [label="{result}"];')

            if parallel:
                for branch in parallel:
                    print(f'  "{from_node}" -> "{branch}" [style=dashed];')

        print("}")

    else:
        # Text format
        typer.echo(f"Workflow: {config.get('name', 'unnamed')}")
        if config.get("description"):
            typer.echo(f"Description: {config.get('description')}")
        typer.echo()

        nodes = config.get("nodes", [])
        typer.echo(f"Nodes ({len(nodes)}):")
        for node in nodes:
            name = node.get("name", "unnamed")
            parts = [f"  {name}"]
            action = node.get("uses") or node.get("action")
            if action:
                parts.append(f"[{action}]")
            if node.get("run"):
                parts.append("(lua)")
            if node.get("retry"):
                parts.append("(retry)")
            if node.get("fallback"):
                parts.append(f"(fallback: {node.get('fallback')})")
            typer.echo(" ".join(parts))

        typer.echo()

        edges = config.get("edges", [])
        typer.echo(f"Edges ({len(edges)}):")
        for edge in edges:
            from_node = edge.get("from", "?")
            to_node = edge.get("to")
            condition = edge.get("condition") or edge.get("when")
            targets = edge.get("targets")
            parallel = edge.get("parallel")

            if to_node:
                line = f"  {from_node} -> {to_node}"
                if condition:
                    line += f" [when: {condition}]"
                typer.echo(line)

            if targets:
                for result, target in targets.items():
                    typer.echo(f"  {from_node} --[{result}]--> {target}")

            if parallel:
                typer.echo(f"  {from_node} => [{', '.join(parallel)}]")

        variables = config.get("variables", {})
        if variables:
            typer.echo()
            typer.echo("Variables:")
            for key, value in variables.items():
                typer.echo(f"  {key}: {value}")


# ============================================================
# Cache Subcommands (TEA-CLI-001)
# ============================================================

cache_app = typer.Typer(
    name="cache",
    help="Manage remote file cache",
    no_args_is_help=True,
)
app.add_typer(cache_app, name="cache")


@cache_app.command("list")
def cache_list(
    json_output: bool = typer.Option(False, "--json", "-j", help="Output as JSON"),
    expired: bool = typer.Option(False, "--expired", help="Show only expired entries"),
    valid: bool = typer.Option(
        False, "--valid", help="Show only valid (non-expired) entries"
    ),
):
    """
    Show cached remote files with URL, size, and age.

    Examples:
        tea cache list
        tea cache list --json
        tea cache list --expired
    """
    cache_manager = RemoteFileCache()
    entries = cache_manager.list_entries()

    # Apply filters
    if expired:
        entries = [e for e in entries if e["expired"]]
    elif valid:
        entries = [e for e in entries if not e["expired"]]

    if json_output:
        print(json.dumps(entries, indent=2))
        return

    if not entries:
        typer.echo("Cache is empty")
        return

    typer.echo(f"{'URL':<60} {'Size':<10} {'Age':<15} {'Status'}")
    typer.echo("-" * 100)

    for entry in entries:
        url = mask_credentials(entry["url"])
        if len(url) > 57:
            url = url[:57] + "..."

        size = RemoteFileCache._format_size(entry["size_bytes"])
        age_secs = entry["age_seconds"]
        if age_secs < 60:
            age = f"{age_secs}s"
        elif age_secs < 3600:
            age = f"{age_secs // 60}m"
        elif age_secs < 86400:
            age = f"{age_secs // 3600}h"
        else:
            age = f"{age_secs // 86400}d"

        status = "expired" if entry["expired"] else "valid"
        if entry["is_permanent"]:
            status = "permanent"
        if not entry["exists"]:
            status = "MISSING"

        typer.echo(f"{url:<60} {size:<10} {age:<15} {status}")

    typer.echo(f"\nTotal: {len(entries)} entries")


@cache_app.command("clear")
def cache_clear(
    older_than: Optional[str] = typer.Option(
        None,
        "--older-than",
        help="Clear only entries older than duration (e.g., '7d', '24h', '30m')",
    ),
    force: bool = typer.Option(False, "--force", "-f", help="Skip confirmation prompt"),
):
    """
    Clear cached remote files.

    Examples:
        tea cache clear
        tea cache clear --older-than 7d
        tea cache clear --force
    """
    from the_edge_agent.cache import parse_duration

    cache_manager = RemoteFileCache()
    entries = cache_manager.list_entries()

    if not entries:
        typer.echo("Cache is already empty")
        return

    # Calculate entries to clear
    duration = None
    if older_than:
        try:
            duration = parse_duration(older_than)
        except ValueError:
            typer.echo(
                f"Error: Invalid duration format '{older_than}'. "
                f"Use format like '7d', '24h', '30m', or '3600s'",
                err=True,
            )
            raise typer.Exit(1)

    # Preview what will be cleared
    if duration:
        cutoff = int(duration.total_seconds())
        to_clear = [e for e in entries if e["age_seconds"] > cutoff]
        typer.echo(
            f"Will clear {len(to_clear)} of {len(entries)} entries older than {older_than}"
        )
    else:
        to_clear = entries
        typer.echo(f"Will clear all {len(entries)} cache entries")

    if not to_clear:
        typer.echo("No entries match the criteria")
        return

    if not force:
        confirm = typer.confirm("Proceed?")
        if not confirm:
            typer.echo("Cancelled")
            return

    removed = cache_manager.clear(older_than=duration)
    typer.echo(f"Cleared {removed} cache entries")


@cache_app.command("info")
def cache_info(
    json_output: bool = typer.Option(False, "--json", "-j", help="Output as JSON"),
):
    """
    Show cache location and statistics.

    Examples:
        tea cache info
        tea cache info --json
    """
    cache_manager = RemoteFileCache()
    info = cache_manager.info()

    if json_output:
        print(json.dumps(info, indent=2))
        return

    typer.echo("Remote File Cache")
    typer.echo("=" * 40)
    typer.echo(f"Location:       {info['location']}")
    typer.echo(
        f"Entries:        {info['total_entries']} ({info['valid_entries']} valid, {info['expired_entries']} expired)"
    )
    typer.echo(
        f"Size:           {info['total_size_human']} / {info['max_size_human']} ({info['usage_percent']}%)"
    )
    typer.echo(f"TTL:            {info['ttl_seconds']}s")
    typer.echo(f"Fetch Timeout:  {info['fetch_timeout_seconds']}s")


# ============================================================
# Schema Subcommands (TEA-BUILTIN-008.3)
# ============================================================

schema_app = typer.Typer(
    name="schema",
    help="Schema manipulation commands",
    no_args_is_help=True,
)
app.add_typer(schema_app, name="schema")


@schema_app.command("merge")
def schema_merge(
    files: List[Path] = typer.Argument(
        None, help="Schema files to merge (JSON or YAML)"
    ),
    uses: Optional[List[str]] = typer.Option(
        None, "--uses", "-u", help="Git refs or fsspec URIs to merge"
    ),
    output: Optional[Path] = typer.Option(
        None, "--output", "-o", help="Output file path"
    ),
    validate_schema: bool = typer.Option(
        False,
        "--validate",
        help="Validate merged result against JSON Schema Draft 2020-12",
    ),
    dry_run: bool = typer.Option(
        False, "--dry-run", help="Print to stdout without writing file"
    ),
):
    """
    Deep merge multiple JSON Schemas with kubectl-style semantics.

    Schemas are merged in order (first = lowest priority, last = highest).

    Examples:

        tea schema merge base.json overlay.json -o merged.json

        tea schema merge --uses owner/repo@v1#a.json --uses owner/repo@v1#b.json

        tea schema merge *.json -o combined.json --validate

        tea schema merge base.json overlay.json --dry-run
    """
    from the_edge_agent.actions.schema_actions import schema_merge_cli

    file_list = [str(f) for f in files] if files else []
    uses_list = list(uses) if uses else None

    result = schema_merge_cli(
        files=file_list,
        uses=uses_list,
        output=str(output) if output and not dry_run else None,
        validate=validate_schema,
        dry_run=dry_run,
    )

    if not result["success"]:
        typer.echo(f"Error: {result.get('error', 'Unknown error')}", err=True)
        if "errors" in result:
            for err in result["errors"]:
                typer.echo(f"  - {err}", err=True)
        raise typer.Exit(1)

    if dry_run or not output:
        # Print merged schema to stdout
        print(json.dumps(result["merged"], indent=2))

    if validate_schema and "validation" in result:
        validation = result["validation"]
        if validation["valid"]:
            typer.echo("✓ Merged schema is valid JSON Schema", err=True)
        else:
            typer.echo("✗ Merged schema is NOT valid:", err=True)
            for err in validation.get("errors", []):
                typer.echo(f"  - {err}", err=True)

    if not dry_run and output and result["success"]:
        typer.echo(f"✓ Merged schema written to {output}", err=True)


def get_git_remote_repo() -> Optional[str]:
    """Get the repository owner/name from git remote origin."""
    import subprocess

    try:
        result = subprocess.run(
            ["git", "remote", "get-url", "origin"],
            capture_output=True,
            text=True,
            timeout=5,
        )
        if result.returncode == 0:
            url = result.stdout.strip()
            # Parse GitHub URL formats:
            # https://github.com/owner/repo.git
            # git@github.com:owner/repo.git
            if "github.com" in url:
                if url.startswith("git@"):
                    # git@github.com:owner/repo.git
                    path = url.split(":")[-1]
                else:
                    # https://github.com/owner/repo.git
                    path = url.split("github.com/")[-1]
                # Remove .git suffix
                if path.endswith(".git"):
                    path = path[:-4]
                return path
    except Exception:
        pass
    return None


# =============================================================================
# TEA-OBS-003.2 / TEA-OBS-003.3: tea trace subcommand group
# =============================================================================

trace_app = typer.Typer(
    help="Manage LLM payload trace files (cleanup, decompress, etc.).",
    no_args_is_help=True,
)
app.add_typer(trace_app, name="trace")


@trace_app.command("cleanup")
def trace_cleanup_cmd(
    directory: Optional[Path] = typer.Argument(
        None,
        help="Directory to scan (default: current working directory). "
        "Cleanup is non-recursive by default.",
    ),
    older_than: Optional[float] = typer.Option(
        None,
        "--older-than",
        help="Delete payload files whose mtime is older than N days. Required.",
    ),
    dry_run: bool = typer.Option(
        False,
        "--dry-run",
        help="List files that would be deleted; make no changes.",
    ),
    pattern: Optional[List[str]] = typer.Option(
        None,
        "--pattern",
        help="Override the file glob (default: *.llm.jsonl, *.llm.jsonl.gz). Repeatable.",
    ),
    recursive: bool = typer.Option(
        False,
        "--recursive",
        help="Descend into subdirectories. Symlinked subdirs are skipped, never followed.",
    ),
):
    """Delete LLM payload trace files older than the configured retention.

    Example: ``tea trace cleanup ./traces --older-than 30 --dry-run``

    Designed for cron / systemd timers - non-recursive by default and
    refuses to follow symlinks. ``--dry-run`` is the safety net before
    committing to a real deletion in scheduled jobs.
    """
    from the_edge_agent.trace_cleanup import (
        cleanup_trace_files,
        format_summary,
    )

    if older_than is None:
        typer.echo(
            "Error: --older-than is required. "
            "Set 'trace_payload_retention_days' in YAML or pass --older-than N.",
            err=True,
        )
        raise typer.Exit(2)
    if older_than <= 0:
        typer.echo(
            f"Error: --older-than must be > 0, got {older_than}. "
            "Refusing to delete fresh files (would race with active writers).",
            err=True,
        )
        raise typer.Exit(2)

    target = directory if directory is not None else Path.cwd()
    if not target.exists():
        typer.echo(f"Error: directory not found: {target}", err=True)
        raise typer.Exit(2)

    def _per_file_log(action, cand):
        size_mb = cand.size / (1024 * 1024)
        prefix = "[dry-run] would delete" if action == "would-delete" else "deleted"
        mtime_str = time.strftime(
            "%Y-%m-%dT%H:%M:%SZ", time.gmtime(cand.mtime)
        )
        typer.echo(
            f"{prefix}: {cand.path} ({size_mb:.2f} MB, mtime={mtime_str})"
        )

    try:
        result = cleanup_trace_files(
            target,
            older_than_days=older_than,
            patterns=pattern,
            recursive=recursive,
            dry_run=dry_run,
            log_each=_per_file_log,
        )
    except ValueError as exc:
        typer.echo(f"Error: {exc}", err=True)
        raise typer.Exit(2)

    typer.echo(format_summary(result))

    failed = result.get("failed", []) or []
    if failed:
        for entry in failed:
            typer.echo(
                f"ERROR: failed to delete {entry['path']}: {entry['error']}",
                err=True,
            )
        deleted_count = len(result.get("deleted", []) or [])
        typer.echo(
            f"Failed to delete {len(failed)} of "
            f"{len(failed) + deleted_count} files. Exit 1.",
            err=True,
        )
        raise typer.Exit(1)


@trace_app.command("cat")
def trace_cat_cmd(
    paths: List[Path] = typer.Argument(
        ..., help="One or more *.llm.jsonl or *.llm.jsonl.gz files to print."
    ),
):
    """Print one or more payload trace files to stdout (auto-decompresses .gz)."""
    from the_edge_agent.trace_cleanup import cat_payload_file

    exit_code = 0
    for p in paths:
        if not p.exists():
            typer.echo(f"Error: file not found: {p}", err=True)
            exit_code = 2
            continue
        try:
            sys.stdout.write(cat_payload_file(p))
        except OSError as exc:
            typer.echo(f"Error: failed to read {p}: {exc}", err=True)
            exit_code = 2
        except Exception as exc:
            typer.echo(f"Error: failed to decode {p}: {exc}", err=True)
            exit_code = 2
    if exit_code != 0:
        raise typer.Exit(exit_code)


@app.command("report-bug")
def report_bug(
    description: str = typer.Argument(..., help="Bug description"),
    workflow: Optional[Path] = typer.Option(
        None,
        "--workflow",
        "-w",
        help="Workflow YAML file for extended context (node names, actions, schema)",
    ),
    search_first: bool = typer.Option(
        False,
        "--search-first",
        "-s",
        help="Search for similar issues before creating",
    ),
    create_issue: bool = typer.Option(
        False,
        "--create-issue",
        "-c",
        help="Create GitHub issue directly (requires GITHUB_TOKEN)",
    ),
    repo: Optional[str] = typer.Option(
        None,
        "--repo",
        "-r",
        help="Repository owner/name (default: detected from git remote)",
    ),
    labels: Optional[str] = typer.Option(
        None,
        "--labels",
        "-l",
        help="Comma-separated labels (default: bug,auto-reported)",
    ),
):
    """
    Report a bug with optional GitHub integration.

    By default, generates a bug report URL (TEA-REPORT-001 style) for manual filing.
    With --create-issue, creates a GitHub issue directly.

    Examples:

        tea report-bug "Parser fails on nested lists"

        tea report-bug "LLM timeout" --workflow agent.yaml

        tea report-bug "Memory leak" --search-first --create-issue
    """
    from the_edge_agent.report import ErrorReport, ErrorType
    from the_edge_agent.report_encoder import encode_error_report
    from the_edge_agent.report_cli import REPORT_BASE_URL, add_extended_context

    # Parse labels
    label_list = ["bug", "auto-reported"]
    if labels:
        label_list = [label.strip() for label in labels.split(",")]

    # Determine repository
    target_repo = repo or get_git_remote_repo()
    if not target_repo and (create_issue or search_first):
        typer.echo(
            "Error: --repo is required when using --create-issue or --search-first "
            "(could not detect from git remote)",
            err=True,
        )
        raise typer.Exit(1)

    # Create base error report from description
    report = ErrorReport(
        error_type=ErrorType.ACTION_ERROR,
        message=description,
        stack=[],  # No stack trace for manual reports
    )

    # Extract extended context from workflow if provided
    workflow_config = None
    if workflow:
        if not workflow.exists():
            typer.echo(f"Error: Workflow file not found: {workflow}", err=True)
            raise typer.Exit(1)
        try:
            import yaml

            with open(workflow) as f:
                workflow_config = yaml.safe_load(f)
            report = add_extended_context(report, workflow_config)
        except Exception as e:
            typer.echo(f"Warning: Could not parse workflow file: {e}", err=True)

    # Search for similar issues first if requested
    if search_first and target_repo:
        try:
            # Get search action from registry
            from the_edge_agent.actions.github_actions import register_actions

            action_registry: Dict[str, Callable] = {}
            register_actions(action_registry, engine=None)
            github_search_issues = action_registry.get("github.search_issues")

            if not github_search_issues:
                raise ImportError("github.search_issues action not registered")

            typer.echo("Searching for similar issues...", err=True)
            search_result = github_search_issues(
                state={},  # Required first arg for actions
                query=f"{description[:50]} in:body label:bug",
                repo=target_repo,
                issue_state="all",  # Renamed to avoid conflict with state param
                per_page=5,
            )

            if search_result.get("total_count", 0) > 0:
                typer.echo("\n" + "━" * 68)
                typer.echo("🔍 Similar issues found:")
                for item in search_result.get("items", [])[:5]:
                    state = item.get("state", "unknown")
                    number = item.get("number")
                    title = item.get("title", "")[:60]
                    url = item.get("html_url") or item.get("url", "")
                    typer.echo(f'   #{number}: "{title}" ({state})')
                    typer.echo(f"        {url}")
                typer.echo("")
                typer.echo(
                    f"   Consider adding a comment to #{search_result['items'][0]['number']} "
                    "instead of filing a new issue."
                )
                typer.echo("━" * 68)

                if not create_issue:
                    # Don't create, just show similar issues
                    return
        except Exception as e:
            typer.echo(f"Warning: Could not search for similar issues: {e}", err=True)

    # Create GitHub issue if requested
    if create_issue and target_repo:
        try:
            # Get create action from registry
            from the_edge_agent.actions.github_actions import register_actions

            action_registry: Dict[str, Callable] = {}
            register_actions(action_registry, engine=None)
            github_create_issue = action_registry.get("github.create_issue")

            if not github_create_issue:
                raise ImportError("github.create_issue action not registered")

            # Build issue body
            body_parts = [f"## Bug Report\n\n{description}\n"]

            body_parts.append(f"\n**Version:** {report.version}")
            body_parts.append(f"**Platform:** {report.platform}")

            if report.extended:
                ext = report.extended
                if ext.workflow_name:
                    body_parts.append(f"**Workflow:** {ext.workflow_name}")
                if ext.nodes:
                    node_names = [n.name for n in ext.nodes[:10]]
                    body_parts.append(f"**Nodes:** {', '.join(node_names)}")
                if ext.active_node:
                    body_parts.append(f"**Active Node:** {ext.active_node}")

            body_parts.append("\n---\n*Auto-generated by TEA bug reporter*")

            body = "\n".join(body_parts)

            result = github_create_issue(
                state={},  # Required first arg for actions
                repo=target_repo,
                title=f"Bug: {description[:80]}",
                body=body,
                labels=label_list,
            )

            typer.echo("\n" + "━" * 68)
            typer.echo(f"✅ Issue created: #{result.get('number')}")
            typer.echo(f"   {result.get('html_url') or result.get('url')}")
            typer.echo("")
            typer.echo(f"   Title: Bug: {description[:80]}")
            typer.echo(f"   Labels: {', '.join(label_list)}")
            typer.echo("━" * 68)
            return

        except Exception as e:
            typer.echo(f"Error creating issue: {e}", err=True)
            typer.echo("Falling back to URL generation...", err=True)

    # Default: generate bug report URL (TEA-REPORT-001 style)
    try:
        url = encode_error_report(report, REPORT_BASE_URL)

        typer.echo("\n" + "━" * 68)
        typer.echo("🐛 Bug Report URL:")
        typer.echo(f"   {url}")
        typer.echo("")
        typer.echo("   This URL contains: description, version, platform.")
        if report.extended:
            typer.echo("   Extended context: workflow structure (node names, actions).")
        typer.echo("   Click to open in browser and file issue on GitHub.")
        typer.echo("━" * 68)

        # Try to copy to clipboard
        try:
            from the_edge_agent.report_cli import copy_to_clipboard

            if copy_to_clipboard(url):
                typer.echo("   📋 URL copied to clipboard")
        except Exception:
            pass

    except Exception as e:
        typer.echo(f"Error generating bug report URL: {e}", err=True)
        raise typer.Exit(1)


def version_callback(value: bool):
    """Handle --version flag."""
    if value:
        typer.echo(f"tea {__version__}")
        raise typer.Exit()


def impl_callback(ctx: typer.Context, value: bool):
    """Handle --impl flag."""
    if value:
        # Check if --version is also set
        version_param = ctx.params.get("version", False)
        if version_param:
            typer.echo(f"tea {__version__} ({IMPLEMENTATION})")
        else:
            typer.echo(IMPLEMENTATION)
        raise typer.Exit()


@app.callback(invoke_without_command=True)
def main_callback(
    ctx: typer.Context,
    version: bool = typer.Option(
        None,
        "--version",
        callback=version_callback,
        is_eager=True,
        help="Show version and exit",
    ),
    show_impl: bool = typer.Option(
        False,
        "--impl",
        callback=impl_callback,
        is_eager=True,
        help="Show implementation (python/rust)",
    ),
):
    """The Edge Agent - Lightweight State Graph Workflow Engine."""
    # Handle legacy invocation: tea workflow.yaml (without subcommand)
    if ctx.invoked_subcommand is None and len(sys.argv) > 1:
        first_arg = sys.argv[1]
        if not first_arg.startswith("-") and first_arg not in [
            "run",
            "resume",
            "validate",
            "inspect",
            "schema",
            "cache",
            "from",
            "report-bug",
        ]:
            # Looks like legacy invocation
            if first_arg.endswith((".yaml", ".yml")):
                typer.echo(
                    "Warning: Direct file argument is deprecated. Use 'tea run workflow.yaml'",
                    err=True,
                )
                # Rewrite args and invoke run command
                sys.argv.insert(1, "run")
                ctx.invoke(run)


def main():
    """Entry point for the tea CLI."""
    # TEA-REPORT-001a: Install excepthook for error capture
    from the_edge_agent.report import install_excepthook

    install_excepthook()

    # TEA-REPORT-001d: Install CLI excepthook for bug report URL display
    from the_edge_agent.report_cli import install_cli_excepthook

    install_cli_excepthook()

    app()


if __name__ == "__main__":
    main()
