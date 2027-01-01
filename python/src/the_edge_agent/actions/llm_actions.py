"""
LLM Actions for YAMLEngine (TEA-BUILTIN-001.2).

This module provides Language Model integration actions for YAMLEngine workflows.
Actions support OpenAI-compatible APIs with features like streaming, retry logic,
and function/tool calling.

Actions:
    - llm.call: LLM completion call with optional retry logic
    - llm.stream: Streaming LLM response with chunk aggregation
    - llm.retry: DEPRECATED - Use llm.call with max_retries parameter
    - llm.tools: Function/tool calling with automatic action dispatch
    - llm.similarity: Cosine similarity between two texts (via embeddings) or two vectors

Example:
    >>> # Basic call
    >>> result = registry['llm.call'](
    ...     state={},
    ...     model="gpt-4",
    ...     messages=[{"role": "user", "content": "Hello"}]
    ... )
    >>> print(result['content'])

    >>> # Streaming (aggregates chunks)
    >>> result = registry['llm.stream'](
    ...     state={},
    ...     model="gpt-4",
    ...     messages=[{"role": "user", "content": "Tell me a story"}]
    ... )
    >>> print(f"Received {result['chunk_count']} chunks")

    >>> # With retry logic (recommended)
    >>> result = registry['llm.call'](
    ...     state={},
    ...     model="gpt-4",
    ...     messages=[{"role": "user", "content": "Hello"}],
    ...     max_retries=3,
    ...     base_delay=1.0
    ... )
    >>> print(f"Completed in {result['attempts']} attempts")
"""

import json
import os
import signal
import subprocess
import tempfile
import time
from typing import Any, Callable, Dict, List, Optional, Tuple


class _ShellIdleTimeout(Exception):
    """Raised when a shell provider emits no output for idle_timeout seconds."""

    def __init__(self, idle_timeout: float):
        super().__init__(
            f"Shell command idle-timed out after {idle_timeout:g}s with no output"
        )
        self.idle_timeout = idle_timeout


def _terminate_process_group(
    proc: Any,
    *,
    started_new_session: bool,
    grace_seconds: float = 0.25,
    kill_proc_fallback: bool = True,
) -> None:
    """Terminate a child process and every descendant in its dedicated process group.

    Safety invariants:
    - Only signals ``-pgid`` on POSIX when ``start_new_session=True`` was used AND
      ``pgid != os.getpgrp()`` (never signals the caller's own process group).
    - Because ``start_new_session=True`` sets ``pgid == proc.pid``, signaling
      ``proc.pid`` still cleans up orphaned grandchildren after ``proc`` exits.
    - Falls back to ``proc.kill()`` on Windows, non-isolated launches, or mocked
      ``Popen`` objects in unit tests.
    """
    pid = getattr(proc, "pid", None)
    signaled_pg = False
    if started_new_session and os.name != "nt" and isinstance(pid, int) and pid > 0:
        try:
            my_pgid = os.getpgrp()
        except OSError:
            my_pgid = -1
        if pid != my_pgid:
            # Reap an already-exited direct child first so a zombie alone does
            # not make os.killpg(pid, 0) report an occupied process group.
            try:
                proc.poll()
            except Exception:
                pass
            try:
                os.killpg(pid, signal.SIGTERM)
                signaled_pg = True
            except (ProcessLookupError, OSError):
                signaled_pg = False
            if signaled_pg:
                deadline = time.monotonic() + max(0.0, grace_seconds)
                while time.monotonic() < deadline:
                    try:
                        proc.poll()
                    except Exception:
                        pass
                    try:
                        os.killpg(pid, 0)
                    except (ProcessLookupError, OSError):
                        break
                    time.sleep(0.02)
                try:
                    os.killpg(pid, signal.SIGKILL)
                except (ProcessLookupError, OSError):
                    pass

    if kill_proc_fallback and not signaled_pg:
        try:
            proc.kill()
        except Exception:
            pass
    try:
        proc.poll()
    except Exception:
        pass


def _close_proc_pipes(proc: Any) -> None:
    """Best-effort close of open stdio pipes on a Popen object."""
    for stream_name in ("stdin", "stdout", "stderr"):
        stream = getattr(proc, stream_name, None)
        if stream is not None:
            try:
                stream.close()
            except Exception:
                pass


def _resolve_positive_float(value: Any, default: Optional[float] = None) -> Optional[float]:
    if value is None or value == "":
        return default
    try:
        parsed = float(value)
    except (TypeError, ValueError):
        return default
    return parsed if parsed > 0 else default


def _is_claude_stream(provider: str, full_command: List[Any]) -> bool:
    """Tell whether the command is a claude CLI that prints ``stream-json`` events."""
    args = [str(arg) for arg in full_command]
    streams = "--output-format=stream-json" in args or any(
        pair == ("--output-format", "stream-json") for pair in zip(args, args[1:])
    )
    return streams and (
        "claude" in provider.lower() or "claude" in os.path.basename(args[0]).lower()
    )


def _claude_stream_outcome(stdout: str) -> Tuple[Optional[Dict[str, Any]], str]:
    """Return the last ``result`` event of a claude stream, and an error text.

    The error text is empty only for a run that finished. Some interrupted runs
    have ``is_error`` false and name the cause in ``subtype`` only.
    """
    result = None
    plain = []
    # str.splitlines() also cuts at U+2028 and U+0085, which JSON allows in a string.
    for line in stdout.split("\n"):
        try:
            event = json.loads(line)
        except ValueError:
            plain.append(line)
            continue
        if isinstance(event, dict) and event.get("type") == "result":
            result = event
    if result is None:
        # A CLI that fails before the first event writes the cause as plain text.
        text = "\n".join(plain).strip()[-2000:]
        return None, f"{text}\nThe stream-json output has no result event".strip()
    subtype = str(result.get("subtype") or "success")
    if result.get("is_error") or subtype != "success":
        return result, str(result.get("result") or "").strip() or subtype
    return result, ""


def _claude_stream_summary(line: str) -> str:
    """Render one ``stream-json`` event for a person who watches the terminal."""
    try:
        event = json.loads(line)
    except ValueError:
        return f"{line}\n"
    if not isinstance(event, dict):
        return f"{line}\n"
    if event.get("type") == "result":
        return str(event.get("result") or "") + "\n"
    message = event.get("message")
    blocks = message.get("content") if isinstance(message, dict) else None
    if event.get("type") != "assistant" or not isinstance(blocks, list):
        return ""
    parts = []
    for block in blocks:
        if not isinstance(block, dict):
            continue
        if block.get("type") == "text":
            parts.append(str(block.get("text") or ""))
        elif block.get("type") == "tool_use":
            parts.append(f"[{block.get('name')}]")
    return "".join(f"{part}\n" for part in parts if part)


def register_actions(registry: Dict[str, Callable], engine: Any) -> None:
    """
    Register LLM actions into the provided registry.

    Args:
        registry: Dictionary to register actions into
        engine: YAMLEngine instance for accessing shared resources
    """

    # Track wrapped clients to prevent double-wrapping
    _opik_wrapped_clients = set()

    def _capture_llm_payload_to_span(
        messages: Optional[list],
        result: Optional[Dict[str, Any]],
        response: Any = None,
    ) -> None:
        """Inject the captured LLM payload into the current trace span.

        TEA-OBS-003.1 wiring: when the engine has payload capture enabled
        for the parent YAML node, this helper:

          1. Locates the active span via ``engine._trace_context.current_span()``.
          2. Replaces bytes-typed message content with ``{"type": "binary_omitted", ...}``
             placeholders to avoid serializing raw PDFs/images.
          3. Stores the documented field set under
             ``span['metadata'][LLM_PAYLOAD_KEY]``.

        Wrapped in try/except so a tracing failure never breaks the
        underlying ``llm.call`` return value.
        """
        try:
            if engine is None:
                return
            capture_setting = getattr(engine, "_llm_payload_capture", False)
            if not capture_setting:
                return
            ctx = getattr(engine, "_trace_context", None)
            if ctx is None:
                return
            span = ctx.current_span()
            if span is None:
                return
            node_name = (span.get("metadata") or {}).get("node")
            from ..yaml_engine import YAMLEngine as _YAMLEngine
            if not _YAMLEngine._should_capture_payload(node_name, capture_setting):
                return

            from ..tracing import replace_binary_payloads, LLM_PAYLOAD_KEY

            sanitized_messages = (
                replace_binary_payloads(messages) if messages is not None else None
            )

            usage = (result or {}).get("usage") or {}
            tokens_input = usage.get("prompt_tokens") if isinstance(usage, dict) else None
            tokens_output = (
                usage.get("completion_tokens") if isinstance(usage, dict) else None
            )

            model_name = None
            stop_reason = None
            if response is not None:
                model_name = getattr(response, "model", None)
                try:
                    choice0 = response.choices[0]
                    stop_reason = getattr(choice0, "finish_reason", None)
                except (AttributeError, IndexError, TypeError):
                    stop_reason = None

            payload: Dict[str, Any] = {
                "messages_input": sanitized_messages,
                "response_content": (result or {}).get("content"),
                "tokens_input": tokens_input,
                "tokens_output": tokens_output,
                "model": model_name,
                "stop_reason": stop_reason,
                "cost_usd": (result or {}).get("cost_usd"),
            }

            metadata = span.get("metadata")
            if not isinstance(metadata, dict):
                metadata = {}
                span["metadata"] = metadata
            metadata[LLM_PAYLOAD_KEY] = payload
        except Exception:
            # Trace failures must never propagate to the LLM call.
            pass

    def _deep_serialize(obj):
        """
        Recursively serialize Pydantic objects and nested structures to plain dicts.

        This prevents PydanticSerializationUnexpectedValue warnings when LiteLLM
        returns simplified Pydantic models that don't match the full OpenAI schema.
        """
        if obj is None:
            return None
        if hasattr(obj, "model_dump"):
            # Pydantic v2 model - serialize and recurse
            return _deep_serialize(obj.model_dump())
        if hasattr(obj, "dict") and callable(obj.dict):
            # Pydantic v1 model - serialize and recurse
            return _deep_serialize(obj.dict())
        if isinstance(obj, dict):
            return {k: _deep_serialize(v) for k, v in obj.items()}
        if isinstance(obj, (list, tuple)):
            return [_deep_serialize(item) for item in obj]
        # Primitive types (str, int, float, bool, None)
        return obj

    def _convert_prompt_to_messages(
        messages: Optional[list],
        prompt: Optional[str],
        system: Optional[str],
    ) -> Optional[list]:
        """
        Convert prompt/system to messages format (TEA-LLM-005 - Rust parity).

        This helper provides API parity with the Rust implementation, allowing
        simpler single-prompt calls without constructing a messages array.

        Args:
            messages: Existing messages array (takes precedence if provided)
            prompt: Simple prompt string (converted to user message)
            system: Optional system message (prepended when using prompt)

        Returns:
            messages list, or None if neither messages nor prompt provided

        Priority:
            1. If messages is provided → return messages (unchanged)
            2. If prompt is provided → convert to messages format
            3. If neither → return None (caller handles error)

        Examples:
            >>> _convert_prompt_to_messages(None, "Hello", None)
            [{"role": "user", "content": "Hello"}]

            >>> _convert_prompt_to_messages(None, "Hello", "You are helpful")
            [{"role": "system", "content": "You are helpful"},
             {"role": "user", "content": "Hello"}]

            >>> _convert_prompt_to_messages([{"role": "user", "content": "Hi"}], "Ignored", None)
            [{"role": "user", "content": "Hi"}]  # messages takes precedence
        """
        if messages is not None:
            return messages
        if prompt is not None:
            result = []
            if system is not None:
                result.append({"role": "system", "content": system})
            result.append({"role": "user", "content": prompt})
            return result
        return None

    # Cache wrapped clients by (provider, api_base, project_name) to reuse across calls
    # This ensures only one track_openai wrapper is created per configuration
    _opik_client_cache: Dict[tuple, Any] = {}

    # Model pricing (per 1K tokens) - as of Dec 2024
    # Used for cost estimation when opik_trace=True
    MODEL_PRICING = {
        # GPT-4 Turbo and GPT-4o
        "gpt-4-turbo": {"input": 0.01, "output": 0.03},
        "gpt-4-turbo-preview": {"input": 0.01, "output": 0.03},
        "gpt-4-turbo-2024-04-09": {"input": 0.01, "output": 0.03},
        "gpt-4o": {"input": 0.005, "output": 0.015},
        "gpt-4o-2024-05-13": {"input": 0.005, "output": 0.015},
        "gpt-4o-2024-08-06": {"input": 0.0025, "output": 0.01},
        "gpt-4o-2024-11-20": {"input": 0.0025, "output": 0.01},
        "gpt-4o-mini": {"input": 0.00015, "output": 0.0006},
        "gpt-4o-mini-2024-07-18": {"input": 0.00015, "output": 0.0006},
        # GPT-4
        "gpt-4": {"input": 0.03, "output": 0.06},
        "gpt-4-0613": {"input": 0.03, "output": 0.06},
        "gpt-4-32k": {"input": 0.06, "output": 0.12},
        "gpt-4-32k-0613": {"input": 0.06, "output": 0.12},
        # GPT-3.5 Turbo
        "gpt-3.5-turbo": {"input": 0.0005, "output": 0.0015},
        "gpt-3.5-turbo-0125": {"input": 0.0005, "output": 0.0015},
        "gpt-3.5-turbo-1106": {"input": 0.001, "output": 0.002},
        "gpt-3.5-turbo-16k": {"input": 0.003, "output": 0.004},
        # o1 series (reasoning models)
        "o1": {"input": 0.015, "output": 0.06},
        "o1-preview": {"input": 0.015, "output": 0.06},
        "o1-mini": {"input": 0.003, "output": 0.012},
    }

    def calculate_cost(model: str, usage: dict) -> float:
        """
        Calculate estimated cost in USD based on model pricing.

        Args:
            model: Model name (e.g., "gpt-4", "gpt-4o-mini")
            usage: Usage dict with prompt_tokens and completion_tokens

        Returns:
            Estimated cost in USD (float)
        """
        # Normalize model name (handle deployment names, versions)
        model_lower = model.lower()

        # Try exact match first
        pricing = MODEL_PRICING.get(model_lower)

        # Fallback: try matching base model name
        if pricing is None:
            for key in MODEL_PRICING:
                if model_lower.startswith(key) or key.startswith(model_lower):
                    pricing = MODEL_PRICING[key]
                    break

        # Default to zero if model not found
        if pricing is None:
            pricing = {"input": 0, "output": 0}

        prompt_tokens = usage.get("prompt_tokens", 0)
        completion_tokens = usage.get("completion_tokens", 0)

        prompt_cost = (prompt_tokens / 1000) * pricing["input"]
        completion_cost = (completion_tokens / 1000) * pricing["output"]

        return round(prompt_cost + completion_cost, 6)

    def _get_default_shell_providers() -> Dict[str, Dict[str, Any]]:
        """Return default shell provider configurations."""
        return {
            "claude": {
                "command": "claude",
                "args": [
                    "-p",
                    "{prompt}",
                    "--dangerously-skip-permissions",
                    "--no-session-persistence",
                ],
                "timeout": 108000,  # 1800 minutes
            },
            "codex": {
                "command": "codex",
                "args": [
                    "--yolo",
                    "exec",
                    "-c", "model=gpt-5.5",
                    "-c", "model_reasoning_effort=xhigh",
                    "-",
                ],
                "stdin_mode": "pipe",
                "timeout": 108000,  # 1800 minutes
            },
            "gemini": {
                "command": "gemini",
                "args": ["prompt"],
                "stdin_mode": "pipe",
                "timeout": 108000,  # 1800 minutes
            },
            "qwen": {
                "command": "qwen",
                "args": [],
                "stdin_mode": "pipe",
                "timeout": 108000,  # 1800 minutes
            },
            # TEA-RALPHY-001.5: OpenCode provider
            "opencode": {
                "command": "opencode",
                "args": ["-p", "{prompt}", "-q"],  # -q suppresses spinner
                "timeout": 108000,  # 1800 minutes
            },
            # TEA-RALPHY-001.5: Cursor provider (CLI command is 'agent')
            "cursor": {
                "command": "agent",  # Cursor CLI is named 'agent'
                "args": ["-p", "{prompt}", "--output-format", "text"],
                "timeout": 108000,  # 1800 minutes
            },
            # Antigravity CLI (agy) headless text-via-stdin provider
            "agy": {
                "command": "agy",
                "args": [
                    "--dangerously-skip-permissions",
                    "--disable-slash-commands",
                    "--input-format",
                    "text",
                ],
                "stdin_mode": "pipe",
                "timeout": 108000,  # 1800 minutes
            },
        }

    def _expand_env_vars(value: str) -> str:
        """Expand environment variables in a string using ${VAR} syntax."""
        if not isinstance(value, str):
            return value
        import re

        def replace_env_var(match):
            var_name = match.group(1)
            return os.getenv(var_name, "")

        return re.sub(r"\$\{([^}]+)\}", replace_env_var, value)

    def _format_messages_for_cli(messages: list) -> str:
        """Format chat messages into plain text for CLI stdin."""
        parts = []
        for msg in messages:
            role = msg.get("role", "user")
            content = msg.get("content", "")
            if role == "system":
                parts.append(f"System: {content}")
            elif role == "assistant":
                parts.append(f"Assistant: {content}")
            else:
                # User message - just include content
                parts.append(content)
        return "\n\n".join(parts)

    def _execute_shell_provider(
        shell_provider: str,
        messages: list,
        timeout: Optional[int] = None,
        model: Optional[str] = None,
        shell_command: Optional[str] = None,
        **kwargs,
    ) -> Dict[str, Any]:
        """
        Execute LLM call via shell CLI command.

        Args:
            shell_provider: Name of shell provider to use (e.g., 'claude', 'gemini')
            messages: List of message dicts with 'role' and 'content'
            timeout: Override timeout in seconds (uses provider default if None)
            model: Optional model name used to replace the ``{model}`` argument
                placeholder in the shell provider configuration.
            shell_command: Optional executable/wrapper override (e.g., 'claude-b'
                or '/path/to/wrapper') that replaces the configured ``command``
                while keeping the provider's flags and protocol settings.
            **kwargs: Additional parameters (ignored for shell provider)

        Returns:
            {"content": str, "usage": {}, "provider": "shell", "shell_provider": str}
            Or {"error": str, "success": False} on failure
        """
        # Get shell provider config from engine settings or defaults
        shell_providers = {}
        if hasattr(engine, "shell_providers") and engine.shell_providers:
            shell_providers = engine.shell_providers

        # Merge with defaults (user config takes precedence)
        defaults = _get_default_shell_providers()
        for name, config in defaults.items():
            if name not in shell_providers:
                shell_providers[name] = config

        if shell_provider not in shell_providers:
            return {
                "error": f"Shell provider '{shell_provider}' not configured. "
                f"Available: {list(shell_providers.keys())}",
                "success": False,
            }

        config = shell_providers[shell_provider]

        # Build command
        raw_command = (
            shell_command.strip()
            if isinstance(shell_command, str) and shell_command.strip()
            else config.get("command", shell_provider)
        )
        command = os.path.expanduser(_expand_env_vars(raw_command))
        args = config.get("args", [])
        # Expand env vars in args
        args = [_expand_env_vars(a) if isinstance(a, str) else a for a in args]
        provider_timeout = (
            timeout if timeout is not None else config.get("timeout", 300)
        )
        if isinstance(provider_timeout, str):
            # A templated YAML value can arrive as text.
            provider_timeout = _resolve_positive_float(
                provider_timeout,
                default=_resolve_positive_float(config.get("timeout"), default=300.0),
            )
        provider_idle_timeout = _resolve_positive_float(
            kwargs.get("idle_timeout")
            if kwargs.get("idle_timeout") is not None
            else config.get("idle_timeout"),
            default=None,
        )
        pipe_drain_grace = _resolve_positive_float(
            kwargs.get("pipe_drain_grace")
            if kwargs.get("pipe_drain_grace") is not None
            else config.get("pipe_drain_grace"),
            default=2.0,
        )
        stdin_mode = config.get("stdin_mode", "pipe")

        # Set up environment
        env = os.environ.copy()
        provider_env = config.get("env", {})
        for key, value in provider_env.items():
            env[key] = _expand_env_vars(value)

        # Format messages into prompt text
        prompt_text = _format_messages_for_cli(messages)
        model_text = str(model or config.get("model", ""))

        if any("{model}" in str(a) for a in args) and not model_text:
            return {
                "error": f"Shell provider '{shell_provider}' requires a model parameter",
                "success": False,
            }

        # Build full command - replace {model} and {prompt} placeholders in args
        processed_args = [
            (
                a.replace("{model}", model_text).replace("{prompt}", prompt_text)
                if isinstance(a, str)
                else a
            )
            for a in args
        ]
        full_command = [command] + processed_args

        # `claude -p` prints only at the end with the text and json formats, so
        # idle_timeout kills a healthy agent. stream-json prints every event.
        claude_stream = _is_claude_stream(shell_provider, full_command)

        # Check if prompt was passed as arg (contains {prompt} placeholder)
        prompt_in_args = any("{prompt}" in str(a) for a in args)

        # If prompt is too large for CLI args (>100KB), fall back to stdin mode
        MAX_ARG_SIZE = 100000  # ~100KB safe limit for shell args
        if prompt_in_args and len(prompt_text) > MAX_ARG_SIZE:
            # Revert to stdin mode for large prompts
            prompt_in_args = False
            # Remove {prompt} from args while preserving already-substituted {model}
            full_command = [command] + [
                processed
                for orig, processed in zip(args, processed_args)
                if "{prompt}" not in str(orig)
            ]
            stdin_mode = "pipe"

        # TEA-LLM-004.1: Verbose mode - print output in real-time
        import sys

        verbose = config.get("verbose", False)
        if os.environ.get("TEA_SHELL_VERBOSE", "").lower() in ("1", "true", "yes"):
            verbose = True

        started_new_session = os.name != "nt"
        popen_extra: Dict[str, Any] = {}
        if started_new_session:
            popen_extra["start_new_session"] = True

        proc = None
        temp_path = None
        try:
            if prompt_in_args:
                # Prompt already in args, no stdin needed
                proc = subprocess.Popen(
                    full_command,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    text=True,
                    env=env,
                    **popen_extra,
                )
            elif stdin_mode == "pipe":
                proc = subprocess.Popen(
                    full_command,
                    stdin=subprocess.PIPE,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    text=True,
                    env=env,
                    **popen_extra,
                )
                # Selector mode feeds stdin inside the loop below
                # (interleaved with stdout/stderr drains) so a >64KB prompt
                # cannot deadlock when the child writes to stderr/stdout
                # before consuming all of stdin. Non-verbose mode without
                # idle_timeout hands stdin to communicate(), which manages
                # flush/close (Python 3.13 raises "I/O operation on closed
                # file" if we close stdin manually here).
            elif stdin_mode == "file":
                # Write to temp file for very large contexts
                with tempfile.NamedTemporaryFile(
                    mode="w", suffix=".txt", delete=False
                ) as f:
                    f.write(prompt_text)
                    temp_path = f.name
                # Replace {input_file} placeholder in args
                file_args = [a.replace("{input_file}", temp_path) for a in processed_args]
                proc = subprocess.Popen(
                    [command] + file_args,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    text=True,
                    env=env,
                    **popen_extra,
                )
            else:
                return {
                    "error": f"Unknown stdin_mode: {stdin_mode}. Use 'pipe' or 'file'.",
                    "success": False,
                }

            # TEA-LLM-004.1: Read output - multiplexed loop when verbose or
            # idle_timeout is enabled; otherwise communicate() all at once.
            if verbose or provider_idle_timeout is not None:
                # Multiplex stdin/stdout/stderr so neither side can deadlock
                # on a full pipe buffer (~64KB on Linux). Use os.read/os.write
                # on the raw fds so a chunk without a newline (e.g., a long
                # progress line) doesn't make readline() block while the other
                # streams have data ready.
                import selectors

                sel = selectors.DefaultSelector()
                stdout_chunks: list = []
                stderr_chunks: list = []
                stream_tail = ""

                def show(text: str) -> None:
                    """Write agent output to the terminal, one whole event at a time."""
                    nonlocal stream_tail
                    if not verbose:
                        return
                    if claude_stream:
                        *lines, stream_tail = (stream_tail + text).split("\n")
                        text = "".join(_claude_stream_summary(line) for line in lines)
                    sys.stderr.write(text)
                    sys.stderr.flush()

                try:
                    sel.register(proc.stdout, selectors.EVENT_READ, "stdout")
                    sel.register(proc.stderr, selectors.EVENT_READ, "stderr")

                    stdin_bytes = b""
                    stdin_offset = 0
                    stdin_done = proc.stdin is None
                    if proc.stdin is not None:
                        stdin_bytes = prompt_text.encode("utf-8")
                        if not stdin_bytes:
                            try:
                                proc.stdin.close()
                            except Exception:
                                pass
                            stdin_done = True
                        else:
                            sel.register(proc.stdin, selectors.EVENT_WRITE, "stdin")

                    select_timeout = 1.0
                    if provider_idle_timeout is not None:
                        select_timeout = min(select_timeout, provider_idle_timeout / 4.0)
                    if pipe_drain_grace is not None:
                        select_timeout = min(select_timeout, pipe_drain_grace / 2.0)
                    if provider_timeout < 4.0:
                        select_timeout = min(select_timeout, provider_timeout / 4.0)
                    select_timeout = max(0.02, select_timeout)

                    start_time = time.monotonic()
                    last_activity = start_time
                    child_exited_at: Optional[float] = None

                    while sel.get_map():
                        now = time.monotonic()
                        if now - start_time > provider_timeout:
                            raise subprocess.TimeoutExpired(full_command, provider_timeout)
                        if (
                            stdin_done
                            and provider_idle_timeout is not None
                            and now - last_activity >= provider_idle_timeout
                        ):
                            raise _ShellIdleTimeout(provider_idle_timeout)
                        if (
                            child_exited_at is not None
                            and pipe_drain_grace is not None
                            and now - child_exited_at >= pipe_drain_grace
                        ):
                            # Parent already exited, but an orphaned grandchild
                            # kept stdout/stderr open. Drain immediately ready
                            # bytes, then terminate the orphaned process group.
                            for key, _ in sel.select(timeout=0):
                                if key.data in ("stdout", "stderr"):
                                    data = os.read(key.fileobj.fileno(), 4096)
                                    if data:
                                        text_chunk = data.decode("utf-8", errors="replace")
                                        if key.data == "stdout":
                                            stdout_chunks.append(text_chunk)
                                            show(text_chunk)
                                        else:
                                            stderr_chunks.append(text_chunk)
                            break

                        events = sel.select(timeout=select_timeout)
                        for key, _ in events:
                            if key.data == "stdin":
                                if stdin_offset >= len(stdin_bytes):
                                    sel.unregister(key.fileobj)
                                    try:
                                        key.fileobj.close()
                                    except Exception:
                                        pass
                                    stdin_done = True
                                    continue
                                try:
                                    n = os.write(
                                        key.fileobj.fileno(),
                                        stdin_bytes[stdin_offset:stdin_offset + 65536],
                                    )
                                except BrokenPipeError:
                                    sel.unregister(key.fileobj)
                                    try:
                                        key.fileobj.close()
                                    except Exception:
                                        pass
                                    stdin_done = True
                                    continue
                                if n > 0:
                                    last_activity = time.monotonic()
                                stdin_offset += n
                                if stdin_offset >= len(stdin_bytes):
                                    sel.unregister(key.fileobj)
                                    try:
                                        key.fileobj.close()
                                    except Exception:
                                        pass
                                    stdin_done = True
                                continue
                            data = os.read(key.fileobj.fileno(), 4096)
                            if not data:
                                sel.unregister(key.fileobj)
                                continue
                            last_activity = time.monotonic()
                            text_chunk = data.decode("utf-8", errors="replace")
                            if key.data == "stdout":
                                stdout_chunks.append(text_chunk)
                                show(text_chunk)
                            else:
                                stderr_chunks.append(text_chunk)

                        if child_exited_at is None and proc.poll() is not None:
                            child_exited_at = time.monotonic()
                finally:
                    sel.close()
                    if stream_tail:
                        show("\n")

                stdout = "".join(stdout_chunks)
                stderr = "".join(stderr_chunks)
                _close_proc_pipes(proc)
                try:
                    proc.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    _terminate_process_group(
                        proc, started_new_session=started_new_session
                    )
                    proc.wait(timeout=2)
                # Mop up any orphaned background descendants still alive in the
                # child's dedicated process group after normal exit.
                _terminate_process_group(
                    proc,
                    started_new_session=started_new_session,
                    kill_proc_fallback=False,
                )
            else:
                # Original behavior - read all at once. Pass input via
                # communicate() when stdin is a pipe so it manages flush/close
                # correctly (Python 3.13 raises "I/O operation on closed file"
                # if stdin was already closed manually).
                if stdin_mode == "pipe" and not prompt_in_args:
                    stdout, stderr = proc.communicate(
                        input=prompt_text, timeout=provider_timeout
                    )
                else:
                    stdout, stderr = proc.communicate(timeout=provider_timeout)
                _terminate_process_group(
                    proc,
                    started_new_session=started_new_session,
                    kill_proc_fallback=False,
                )

            stream_result, stream_error = (
                _claude_stream_outcome(stdout) if claude_stream else (None, "")
            )

            if proc.returncode != 0:
                # stderr can hold only a warning while the stream names the cause.
                detail = f"{stderr}\n{stream_error}".strip() if stream_error else stderr
                return {
                    "error": f"Shell command failed (exit {proc.returncode}): {detail}",
                    "success": False,
                }

            content = stdout.strip()
            if claude_stream:
                if stream_error:
                    return {"error": stream_error, "success": False}
                content = json.dumps({"result": "", **(stream_result or {})})
            usage_dict: Dict[str, Any] = {}
            cost_usd: Optional[float] = None
            model_usage = None
            # If the CLI was invoked with --output-format=json (e.g. Claude
            # Code's `claude -p ... --output-format=json`), stdout is a single
            # JSON object carrying `result`, `usage`, `total_cost_usd`. Parse
            # it so the trace span gets real token/cost numbers instead of {}.
            try:
                parsed = json.loads(content)
            except (json.JSONDecodeError, ValueError):
                parsed = None
            if (
                isinstance(parsed, dict)
                and parsed.get("type") == "result"
                and "result" in parsed
            ):
                content = parsed.get("result") or ""
                u = parsed.get("usage") or {}
                if isinstance(u, dict):
                    input_tokens = u.get("input_tokens") or 0
                    output_tokens = u.get("output_tokens") or 0
                    cache_creation = u.get("cache_creation_input_tokens") or 0
                    cache_read = u.get("cache_read_input_tokens") or 0
                    # Map to OpenAI-style field names so TEA's tracing extractor
                    # (which reads `prompt_tokens` / `completion_tokens` /
                    # `total_tokens`) populates the span. Keep Anthropic-native
                    # names alongside for downstream attribution.
                    prompt_total = input_tokens + cache_creation + cache_read
                    usage_dict = {
                        "prompt_tokens": prompt_total,
                        "completion_tokens": output_tokens,
                        "total_tokens": prompt_total + output_tokens,
                        "input_tokens": input_tokens,
                        "output_tokens": output_tokens,
                        "cache_creation_input_tokens": cache_creation,
                        "cache_read_input_tokens": cache_read,
                    }
                cost_usd = parsed.get("total_cost_usd")
                model_usage = parsed.get("modelUsage")
            elif (
                isinstance(parsed, dict)
                and "conversation_id" in parsed
                and "status" in parsed
                and "response" in parsed
            ):
                # Antigravity CLI (`agy --output-format json`) envelope
                if parsed.get("status") != "SUCCESS":
                    return {
                        "error": parsed.get("error")
                        or f"Shell provider '{shell_provider}' returned status={parsed.get('status')}",
                        "success": False,
                    }
                content = (parsed.get("response") or "").strip()
                u = parsed.get("usage") or {}
                if isinstance(u, dict):
                    input_tokens = u.get("input_tokens") or 0
                    output_tokens = u.get("output_tokens") or 0
                    thinking_tokens = u.get("thinking_tokens") or 0
                    cache_read = u.get("cache_read_tokens") or 0
                    total_tokens = u.get("total_tokens") or (
                        input_tokens + output_tokens
                    )
                    usage_dict = {
                        "prompt_tokens": input_tokens,
                        "completion_tokens": output_tokens,
                        "total_tokens": total_tokens,
                        "input_tokens": input_tokens,
                        "output_tokens": output_tokens,
                        "thinking_tokens": thinking_tokens,
                        "cache_read_tokens": cache_read,
                    }

            result = {
                "content": content,
                "usage": usage_dict,
                "provider": "shell",
                "shell_provider": shell_provider,
            }
            if cost_usd is not None:
                result["cost_usd"] = cost_usd
            if model_usage is not None:
                result["model_usage"] = model_usage
            return result

        except _ShellIdleTimeout as exc:
            if proc is not None:
                _close_proc_pipes(proc)
                _terminate_process_group(
                    proc, started_new_session=started_new_session
                )
            return {
                "error": str(exc),
                "success": False,
            }
        except subprocess.TimeoutExpired:
            if proc is not None:
                _close_proc_pipes(proc)
                _terminate_process_group(
                    proc, started_new_session=started_new_session
                )
            return {
                "error": f"Shell command timed out after {provider_timeout}s",
                "success": False,
            }
        except FileNotFoundError:
            return {
                "error": f"Shell command not found: {command}",
                "success": False,
            }
        except Exception as e:
            if proc is not None:
                _terminate_process_group(
                    proc,
                    started_new_session=started_new_session,
                    kill_proc_fallback=False,
                )
            return {
                "error": f"Shell command execution error: {str(e)}",
                "success": False,
            }
        finally:
            if temp_path:
                try:
                    os.unlink(temp_path)
                except Exception:
                    pass

    def _stream_shell_provider(
        shell_provider: str,
        messages: list,
        timeout: Optional[int] = None,
        model: Optional[str] = None,
        shell_command: Optional[str] = None,
        **kwargs,
    ) -> Dict[str, Any]:
        """
        Execute LLM call via shell CLI command with line-by-line streaming.

        Args:
            shell_provider: Name of shell provider to use
            messages: List of message dicts with 'role' and 'content'
            timeout: Override timeout in seconds
            model: Optional model name used to replace the ``{model}`` argument
                placeholder in the shell provider configuration.
            shell_command: Optional executable/wrapper override (e.g., 'claude-b')
                that replaces the configured ``command`` while keeping provider args.
            **kwargs: Additional parameters (ignored for shell provider)

        Returns:
            {"content": str, "usage": {}, "streamed": True, "chunk_count": int, ...}
            Or {"error": str, "success": False} on failure
        """
        # Get shell provider config from engine settings or defaults
        shell_providers = {}
        if hasattr(engine, "shell_providers") and engine.shell_providers:
            shell_providers = engine.shell_providers

        # Merge with defaults
        defaults = _get_default_shell_providers()
        for name, config in defaults.items():
            if name not in shell_providers:
                shell_providers[name] = config

        if shell_provider not in shell_providers:
            return {
                "error": f"Shell provider '{shell_provider}' not configured. "
                f"Available: {list(shell_providers.keys())}",
                "success": False,
            }

        config = shell_providers[shell_provider]

        # Build command
        raw_command = (
            shell_command.strip()
            if isinstance(shell_command, str) and shell_command.strip()
            else config.get("command", shell_provider)
        )
        command = os.path.expanduser(_expand_env_vars(raw_command))
        args = config.get("args", [])
        args = [_expand_env_vars(a) if isinstance(a, str) else a for a in args]
        provider_timeout = (
            timeout if timeout is not None else config.get("timeout", 300)
        )
        provider_idle_timeout = _resolve_positive_float(
            kwargs.get("idle_timeout")
            if kwargs.get("idle_timeout") is not None
            else config.get("idle_timeout"),
            default=None,
        )
        pipe_drain_grace = _resolve_positive_float(
            kwargs.get("pipe_drain_grace")
            if kwargs.get("pipe_drain_grace") is not None
            else config.get("pipe_drain_grace"),
            default=2.0,
        )
        stdin_mode = config.get("stdin_mode", "pipe")

        # Set up environment
        env = os.environ.copy()
        provider_env = config.get("env", {})
        for key, value in provider_env.items():
            env[key] = _expand_env_vars(value)

        # Format messages into prompt text
        prompt_text = _format_messages_for_cli(messages)
        model_text = str(model or config.get("model", ""))

        if any("{model}" in str(a) for a in args) and not model_text:
            return {
                "error": f"Shell provider '{shell_provider}' requires a model parameter",
                "success": False,
            }

        # Build full command - replace {model} and {prompt} placeholders in args
        processed_args = [
            (
                a.replace("{model}", model_text).replace("{prompt}", prompt_text)
                if isinstance(a, str)
                else a
            )
            for a in args
        ]
        full_command = [command] + processed_args

        # Check if prompt was passed as arg (contains {prompt} placeholder)
        prompt_in_args = any("{prompt}" in str(a) for a in args)

        started_new_session = os.name != "nt"
        popen_extra: Dict[str, Any] = {}
        if started_new_session:
            popen_extra["start_new_session"] = True

        proc = None
        temp_path = None
        try:
            if prompt_in_args:
                # Prompt already in args, no stdin needed
                proc = subprocess.Popen(
                    full_command,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    text=True,
                    env=env,
                    bufsize=1,  # Line buffered for streaming
                    **popen_extra,
                )
            elif stdin_mode == "pipe":
                proc = subprocess.Popen(
                    full_command,
                    stdin=subprocess.PIPE,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    text=True,
                    env=env,
                    bufsize=1,  # Line buffered for streaming
                    **popen_extra,
                )
                # Stdin is fed inside the selector loop below (interleaved with
                # stdout/stderr drains) so a >64KB prompt cannot deadlock when
                # the child writes to stderr/stdout before consuming all input.
            elif stdin_mode == "file":
                with tempfile.NamedTemporaryFile(
                    mode="w", suffix=".txt", delete=False
                ) as f:
                    f.write(prompt_text)
                    temp_path = f.name
                # Replace {input_file} placeholder in args
                file_args = [a.replace("{input_file}", temp_path) for a in processed_args]
                proc = subprocess.Popen(
                    [command] + file_args,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    text=True,
                    env=env,
                    bufsize=1,
                    **popen_extra,
                )
            else:
                return {
                    "error": f"Unknown stdin_mode: {stdin_mode}. Use 'pipe' or 'file'.",
                    "success": False,
                }

            # Read output line by line
            full_content = []
            chunk_count = 0
            import sys

            # TEA-LLM-004.1: Verbose mode - print output in real-time
            verbose = config.get("verbose", False)
            # Also check environment variable for runtime override
            if os.environ.get("TEA_SHELL_VERBOSE", "").lower() in ("1", "true", "yes"):
                verbose = True

            start_time = time.monotonic()

            # Multiplex stdin/stdout/stderr so neither side can deadlock on a
            # full pipe buffer (~64KB on Linux). Falls back to a one-shot read
            # on platforms where pipes aren't selectable (e.g., Windows, mocks).
            stderr_chunks: list = []
            sel = None
            selector_ready = False
            try:
                import selectors

                sel = selectors.DefaultSelector()
                sel.register(proc.stdout, selectors.EVENT_READ, "stdout")
                sel.register(proc.stderr, selectors.EVENT_READ, "stderr")
                stdin_bytes = b""
                stdin_offset = 0
                stdin_done = proc.stdin is None
                if proc.stdin is not None:
                    stdin_bytes = prompt_text.encode("utf-8")
                    if not stdin_bytes:
                        try:
                            proc.stdin.close()
                        except Exception:
                            pass
                        stdin_done = True
                    else:
                        sel.register(proc.stdin, selectors.EVENT_WRITE, "stdin")
                selector_ready = True
            except Exception:
                if sel is not None:
                    try:
                        sel.close()
                    except Exception:
                        pass
                    sel = None
                selector_ready = False

            if selector_ready and sel is not None:
                try:
                    select_timeout = 1.0
                    if provider_idle_timeout is not None:
                        select_timeout = min(select_timeout, provider_idle_timeout / 4.0)
                    if pipe_drain_grace is not None:
                        select_timeout = min(select_timeout, pipe_drain_grace / 2.0)
                    if provider_timeout < 4.0:
                        select_timeout = min(select_timeout, provider_timeout / 4.0)
                    select_timeout = max(0.02, select_timeout)

                    last_activity = start_time
                    child_exited_at: Optional[float] = None

                    while sel.get_map():
                        now = time.monotonic()
                        if now - start_time >= provider_timeout:
                            _close_proc_pipes(proc)
                            _terminate_process_group(
                                proc, started_new_session=started_new_session
                            )
                            return {
                                "error": f"Shell command timed out after {provider_timeout}s",
                                "success": False,
                            }
                        if (
                            stdin_done
                            and provider_idle_timeout is not None
                            and now - last_activity >= provider_idle_timeout
                        ):
                            _close_proc_pipes(proc)
                            _terminate_process_group(
                                proc, started_new_session=started_new_session
                            )
                            return {
                                "error": f"Shell command idle-timed out after {provider_idle_timeout:g}s with no output",
                                "success": False,
                            }
                        if (
                            child_exited_at is not None
                            and pipe_drain_grace is not None
                            and now - child_exited_at >= pipe_drain_grace
                        ):
                            for key, _ in sel.select(timeout=0):
                                if key.data in ("stdout", "stderr"):
                                    data = os.read(key.fileobj.fileno(), 4096)
                                    if data:
                                        text_chunk = data.decode("utf-8", errors="replace")
                                        if key.data == "stdout":
                                            full_content.append(text_chunk)
                                            chunk_count += 1
                                            if verbose:
                                                sys.stderr.write(text_chunk)
                                                sys.stderr.flush()
                                        else:
                                            stderr_chunks.append(text_chunk)
                            break

                        events = sel.select(timeout=select_timeout)
                        for key, _ in events:
                            if key.data == "stdin":
                                if stdin_offset >= len(stdin_bytes):
                                    sel.unregister(key.fileobj)
                                    try:
                                        key.fileobj.close()
                                    except Exception:
                                        pass
                                    stdin_done = True
                                    continue
                                try:
                                    n = os.write(
                                        key.fileobj.fileno(),
                                        stdin_bytes[stdin_offset:stdin_offset + 65536],
                                    )
                                except BrokenPipeError:
                                    sel.unregister(key.fileobj)
                                    try:
                                        key.fileobj.close()
                                    except Exception:
                                        pass
                                    stdin_done = True
                                    continue
                                if n > 0:
                                    last_activity = time.monotonic()
                                stdin_offset += n
                                if stdin_offset >= len(stdin_bytes):
                                    sel.unregister(key.fileobj)
                                    try:
                                        key.fileobj.close()
                                    except Exception:
                                        pass
                                    stdin_done = True
                                continue
                            data = os.read(key.fileobj.fileno(), 4096)
                            if not data:
                                sel.unregister(key.fileobj)
                                continue
                            last_activity = time.monotonic()
                            text_chunk = data.decode("utf-8", errors="replace")
                            if key.data == "stdout":
                                full_content.append(text_chunk)
                                chunk_count += 1
                                if verbose:
                                    sys.stderr.write(text_chunk)
                                    sys.stderr.flush()
                            else:
                                stderr_chunks.append(text_chunk)

                        if child_exited_at is None and proc.poll() is not None:
                            child_exited_at = time.monotonic()
                finally:
                    sel.close()
                _close_proc_pipes(proc)
            else:
                # Fallback for environments where pipes aren't selectable
                # (e.g., Windows, mocked subprocess in tests). Feed stdin
                # synchronously and drain stdout via readline().
                if proc.stdin is not None:
                    try:
                        proc.stdin.write(prompt_text)
                        proc.stdin.close()
                    except Exception:
                        pass
                try:
                    while True:
                        line = proc.stdout.readline()
                        if not line:
                            break
                        full_content.append(line)
                        chunk_count += 1
                        if verbose:
                            sys.stderr.write(line)
                            sys.stderr.flush()
                except Exception:
                    remaining = proc.stdout.read() if proc.stdout else ""
                    if remaining:
                        full_content.append(remaining)
                        chunk_count += 1

            # Wait for process to complete and mop up any leaked descendants.
            try:
                proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                _terminate_process_group(
                    proc, started_new_session=started_new_session
                )
                proc.wait(timeout=2)
            _terminate_process_group(
                proc,
                started_new_session=started_new_session,
                kill_proc_fallback=False,
            )

            if stderr_chunks:
                stderr_output = "".join(stderr_chunks)
            elif not selector_ready:
                stderr_output = proc.stderr.read() if proc.stderr else ""
            else:
                stderr_output = ""

            if proc.returncode != 0:
                return {
                    "error": f"Shell command failed (exit {proc.returncode}): {stderr_output}",
                    "success": False,
                }

            return {
                "content": "".join(full_content).strip(),
                "usage": {},
                "streamed": True,
                "chunk_count": chunk_count,
                "provider": "shell",
                "shell_provider": shell_provider,
            }

        except FileNotFoundError:
            return {
                "error": f"Shell command not found: {command}",
                "success": False,
            }
        except Exception as e:
            if proc is not None:
                _terminate_process_group(
                    proc,
                    started_new_session=started_new_session,
                    kill_proc_fallback=False,
                )
            return {
                "error": f"Shell command execution error: {str(e)}",
                "success": False,
            }
        finally:
            if temp_path:
                try:
                    os.unlink(temp_path)
                except Exception:
                    pass

    def llm_call(
        state,
        model=None,
        messages=None,
        prompt=None,  # TEA-LLM-005: Rust parity - simple prompt string
        system=None,  # TEA-LLM-005: Rust parity - system message with prompt
        temperature=0.7,
        max_retries=0,
        base_delay=1.0,
        max_delay=60.0,
        opik_trace=False,
        opik_project_name=None,
        provider="auto",
        api_base=None,
        deployment=None,  # Azure deployment name (Rust parity)
        timeout=300,
        shell_provider=None,
        shell_command=None,
        **kwargs,
    ):
        """
        Call a language model (supports OpenAI, Azure OpenAI, Ollama, LiteLLM, and Shell CLI) with optional retry logic.

        Provider Detection Priority:
        1. Explicit `provider` parameter (highest priority)
        2. Environment variable detection:
           - OLLAMA_API_BASE → Ollama
           - AZURE_OPENAI_API_KEY + AZURE_OPENAI_ENDPOINT → Azure OpenAI
        3. Default → OpenAI

        Azure OpenAI configuration (supports both YAML params and environment variables):
        - deployment: Azure deployment name (YAML param, Rust parity)
        - AZURE_OPENAI_API_KEY: Azure OpenAI API key (env var)
        - AZURE_OPENAI_ENDPOINT: Azure OpenAI endpoint URL (env var, or use api_base)
        - AZURE_OPENAI_DEPLOYMENT: Deployment name fallback (env var)
        - OPENAI_API_VERSION: API version (defaults to 2024-02-15-preview)

        Deployment resolution order: deployment param → AZURE_OPENAI_DEPLOYMENT env → model param

        For Ollama:
        - OLLAMA_API_BASE: Ollama API endpoint (default: http://localhost:11434/v1)
        - No API key required

        For LiteLLM (TEA-LLM-003):
        - Supports 100+ LLM providers via unified interface
        - Model format: "provider/model-name" (e.g., "anthropic/claude-3-opus")
        - Requires: pip install litellm
        - Environment variables per provider (e.g., ANTHROPIC_API_KEY, etc.)

        For Shell CLI (TEA-LLM-004):
        - Execute local CLI commands (claude, gemini, qwen, etc.)
        - Use provider: "shell" with shell_provider: "claude" (or other)
        - Configure in settings.llm.shell_providers or use built-in defaults
        - No API key required for local CLI tools

        For Local LLM (TEA-RELEASE-004.5):
        - Uses llama-cpp-python for local GGUF model inference
        - Use provider: "local" with model pointing to a .gguf file
        - Model path resolution: model param > TEA_MODEL_PATH env > APPDIR > ~/.cache/tea/models
        - Supports Phi-4-mini (128K context) and Gemma (32K context) auto-detection
        - Requires: pip install the_edge_agent[llm-local]

        Args:
            state: Current state dictionary
            model: Model name (e.g., "gpt-4", "llama3.2", "anthropic/claude-3-opus", or path to .gguf file for local)
            messages: List of message dicts with 'role' and 'content'. Takes precedence over prompt.
            prompt: Simple prompt string (TEA-LLM-005 - Rust parity). Alternative to messages array.
                   When provided without messages, converts to [{"role": "user", "content": prompt}].
            system: System message (TEA-LLM-005 - Rust parity). Only used with prompt parameter.
                   When provided, prepends [{"role": "system", "content": system}] to messages.
            temperature: Sampling temperature (default: 0.7)
            max_retries: Maximum retry attempts (default: 0, no retry)
            base_delay: Initial delay in seconds for exponential backoff (default: 1.0)
            max_delay: Maximum delay between retries (default: 60.0)
            opik_trace: If True, wrap client with Opik's track_openai for rich LLM
                       telemetry (model, tokens, latency). Requires opik SDK installed.
                       Default: False (opt-in feature).
            provider: LLM provider - "auto" (detect), "openai", "azure", "ollama", "litellm", "shell", or "local"
            api_base: Custom API base URL (overrides defaults)
            timeout: Request timeout in seconds (default: 300 for slow local models like Ollama)
            shell_provider: Shell provider name when provider="shell" (e.g., "claude", "gemini", "qwen")
            **kwargs: Additional parameters passed to OpenAI/LiteLLM (for local: n_ctx, n_threads, n_gpu_layers, max_tokens, stop)

        Examples:
            # Using prompt (simple single-turn)
            result = llm_call(state, model="gpt-4", prompt="What is 2+2?")

            # Using prompt with system message
            result = llm_call(state, model="gpt-4", prompt="Hello", system="You are a helpful assistant")

            # Using messages (full control)
            result = llm_call(state, model="gpt-4", messages=[{"role": "user", "content": "Hello"}])

        Returns:
            When max_retries=0:
                {"content": str, "usage": dict}
            When max_retries>0:
                {"content": str, "usage": dict, "attempts": int, "total_delay": float}
            When opik_trace=True:
                Result dict also includes "cost_usd": float (estimated cost)
            When provider=litellm:
                Result dict also includes "cost_usd": float (from LiteLLM cost tracking)
            When provider=shell:
                {"content": str, "usage": {}, "provider": "shell", "shell_provider": str}
            When provider=local:
                {"content": str, "usage": {"total_tokens": int}, "provider": "local", "model": str, "finish_reason": str}
            Or {"error": str, "success": False, "attempts": int} on failure

        Retry behavior:
            - max_retries=0: Respects Retry-After header once, then fails
            - max_retries>0: Full exponential backoff with Retry-After support
            - Retries: HTTP 429, 5xx errors, timeouts, connection errors
            - Fails fast: HTTP 4xx (except 429)
        """
        # Determine provider based on priority:
        # 1. Explicit provider parameter
        # 2. Environment variable detection
        # 3. Default to OpenAI
        resolved_provider = provider.lower() if provider else "auto"

        # Normalize provider names (azure_openai -> azure)
        if resolved_provider in ("azure_openai", "azureopenai"):
            resolved_provider = "azure"

        if resolved_provider == "auto":
            # Check environment variables in priority order
            if os.getenv("OLLAMA_API_BASE"):
                resolved_provider = "ollama"
            elif os.getenv("AZURE_OPENAI_API_KEY") and os.getenv(
                "AZURE_OPENAI_ENDPOINT"
            ):
                resolved_provider = "azure"
            else:
                resolved_provider = "openai"

        # TEA-LLM-005: Convert prompt to messages if provided (Rust parity)
        messages = _convert_prompt_to_messages(messages, prompt, system)
        if messages is None:
            return {
                "error": "Missing required parameter: prompt or messages",
                "success": False,
            }

        # Shell provider - execute CLI commands (TEA-LLM-004)
        if resolved_provider == "shell":
            if not shell_provider:
                return {
                    "error": "provider='shell' requires shell_provider parameter "
                    "(e.g., shell_provider='claude')",
                    "success": False,
                }
            shell_result = _execute_shell_provider(
                shell_provider=shell_provider,
                messages=messages,
                timeout=timeout,
                model=model,
                shell_command=shell_command,
                **kwargs,
            )
            # Mirror what the LiteLLM/OpenAI/local branches do: hand the
            # captured usage/cost off to the trace exporter so spans for
            # shell-provider llm.call nodes get tokens_input/tokens_output/
            # cost_usd populated when auto_trace_llm_payloads is enabled.
            _capture_llm_payload_to_span(
                messages,
                shell_result if isinstance(shell_result, dict) else None,
            )
            return shell_result

        # Local provider - uses llama-cpp-python backend (TEA-RELEASE-004.5)
        if resolved_provider == "local":
            try:
                from .llm_local import (
                    LocalLlmBackend,
                    resolve_model_path,
                    LLAMA_CPP_AVAILABLE,
                )

                if not LLAMA_CPP_AVAILABLE:
                    return {
                        "error": "llama-cpp-python not installed. "
                        "Install with: pip install the_edge_agent[llm-local]",
                        "success": False,
                    }

                # Get settings from engine if available
                settings = {}
                if engine and hasattr(engine, "settings"):
                    settings = engine.settings or {}

                # TEA-CLI-001: Get CLI overrides if available
                cli_model_path = None
                if engine and hasattr(engine, "cli_overrides"):
                    cli_model_path = engine.cli_overrides.get("model_path")

                # Resolve model path - check explicit model param, then CLI, then settings, then env vars
                model_path = None
                if model and (model.endswith(".gguf") or os.path.exists(model)):
                    model_path = model
                else:
                    model_path = resolve_model_path(
                        settings, cli_model_path=cli_model_path
                    )

                if not model_path:
                    return {
                        "error": "No local model found. Set TEA_MODEL_PATH, configure settings.llm.model_path, "
                        "or pass a .gguf file path as the model parameter.",
                        "success": False,
                    }

                # Create local backend and make the call
                backend = LocalLlmBackend(
                    model_path=model_path,
                    n_ctx=kwargs.get("n_ctx", 4096),
                    n_threads=kwargs.get("n_threads"),
                    n_gpu_layers=kwargs.get("n_gpu_layers", 0),
                )

                result = backend.chat(
                    messages=messages,
                    max_tokens=kwargs.get("max_tokens", 100),
                    temperature=temperature,
                    stop=kwargs.get("stop"),
                )

                backend.close()

                return {
                    "content": result.content,
                    "usage": (
                        {
                            "total_tokens": result.tokens_used,
                        }
                        if result.tokens_used
                        else {}
                    ),
                    "provider": "local",
                    "model": result.model,
                    "finish_reason": result.finish_reason,
                }

            except FileNotFoundError as e:
                return {
                    "error": str(e),
                    "success": False,
                }
            except Exception as e:
                return {
                    "error": f"Local LLM error: {str(e)}",
                    "success": False,
                }

        # Validate model is provided for providers that require it
        # Shell provider doesn't need model (already returned above)
        # Local provider resolves model from settings/env (handled above)
        if not model:
            return {
                "error": f"model is required for provider '{resolved_provider}'",
                "success": False,
            }

        # LiteLLM provider - uses separate code path (TEA-LLM-003)
        if resolved_provider == "litellm":
            try:
                import litellm
            except ImportError:
                raise ImportError(
                    "LiteLLM library not installed. Install with: pip install litellm"
                )

            # Suppress Pydantic serialization warnings from LiteLLM's internal logging
            # This is a known issue where LiteLLM's response models don't match OpenAI's
            # full schema when using providers like Bedrock (TEA-BUILTIN-001.2)
            import warnings

            warnings.filterwarnings(
                "ignore",
                message="Pydantic serializer warnings",
                category=UserWarning,
            )

            # Set up Opik callback if requested
            if opik_trace:
                try:
                    from opik.integrations.litellm import OpikLogger

                    opik_logger = OpikLogger()
                    litellm.callbacks = [opik_logger]
                except ImportError:
                    import warnings

                    warnings.warn(
                        "opik_trace=True but opik SDK not installed. "
                        "Install with: pip install opik",
                        RuntimeWarning,
                    )

            # Filter out internal parameters
            filtered_kwargs = {
                k: v
                for k, v in kwargs.items()
                if k
                not in (
                    "state",
                    "config",
                    "node",
                    "graph",
                    "parallel_results",
                    "max_retries",
                    "base_delay",
                    "max_delay",
                    "opik_trace",
                    "opik_project_name",
                    "provider",
                    "api_base",
                )
            }

            # Add api_base if provided
            if api_base:
                filtered_kwargs["api_base"] = api_base

            # TEA-BUILTIN-005.5: Add opik project_name in metadata for LiteLLM
            if opik_trace and opik_project_name:
                existing_metadata = filtered_kwargs.get("metadata", {})
                if isinstance(existing_metadata, dict):
                    existing_metadata["opik"] = {"project_name": opik_project_name}
                    filtered_kwargs["metadata"] = existing_metadata
                else:
                    filtered_kwargs["metadata"] = {
                        "opik": {"project_name": opik_project_name}
                    }

            # Helper to make LiteLLM API call
            def make_litellm_call():
                return litellm.completion(
                    model=model,
                    messages=messages,
                    temperature=temperature,
                    **filtered_kwargs,
                )

            # Helper to build result from LiteLLM response
            def build_litellm_result(response, extra_fields=None):
                usage = {}
                if hasattr(response, "usage") and response.usage:
                    # Deep serialize to avoid Pydantic warnings from nested objects
                    usage = _deep_serialize(response.usage)

                result = {
                    "content": response.choices[0].message.content,
                    "usage": usage,
                }

                # LiteLLM has built-in cost calculation
                try:
                    cost = litellm.completion_cost(completion_response=response)
                    result["cost_usd"] = round(cost, 6)
                except Exception:
                    # Cost calculation may fail for some providers
                    pass

                if extra_fields:
                    result.update(extra_fields)
                # TEA-OBS-003.1: capture into trace span (best-effort)
                _capture_llm_payload_to_span(messages, result, response)
                return result

            # No retry logic (max_retries=0)
            if max_retries == 0:
                try:
                    response = make_litellm_call()
                    return build_litellm_result(response)
                except Exception as e:
                    # Check for rate limit with Retry-After
                    if hasattr(e, "response") and e.response is not None:
                        retry_after = e.response.headers.get("Retry-After")
                        if retry_after:
                            try:
                                time.sleep(float(retry_after))
                                response = make_litellm_call()
                                return build_litellm_result(response)
                            except Exception:
                                raise
                    raise

            # Full retry logic (max_retries>0)
            attempts = 0
            total_delay = 0.0
            last_error = None

            while attempts <= max_retries:
                try:
                    response = make_litellm_call()
                    return build_litellm_result(
                        response, {"attempts": attempts + 1, "total_delay": total_delay}
                    )
                except Exception as e:
                    last_error = e
                    attempts += 1

                    if attempts > max_retries:
                        break

                    # Check for Retry-After header
                    retry_after = None
                    if hasattr(e, "response") and e.response is not None:
                        retry_after = e.response.headers.get("Retry-After")
                        if retry_after:
                            try:
                                retry_after = float(retry_after)
                            except (ValueError, TypeError):
                                retry_after = None

                    if retry_after is not None:
                        delay = min(retry_after, max_delay)
                    else:
                        delay = min(base_delay * (2 ** (attempts - 1)), max_delay)

                    total_delay += delay
                    time.sleep(delay)

            return {
                "error": f"Max retries ({max_retries}) exceeded. Last error: {str(last_error)}",
                "success": False,
                "attempts": attempts,
                "total_delay": total_delay,
            }

        # OpenAI/Azure/Ollama providers - use OpenAI SDK
        try:
            from openai import (
                OpenAI,
                AzureOpenAI,
                APIError,
                APIConnectionError,
                RateLimitError,
                APITimeoutError,
            )
        except ImportError:
            raise ImportError(
                "OpenAI library not installed. Install with: pip install openai"
            )

        # Initialize client based on resolved provider
        is_ollama = False
        if resolved_provider == "ollama":
            # Ollama: Use OpenAI-compatible API with no auth
            ollama_base = api_base or os.getenv(
                "OLLAMA_API_BASE", "http://localhost:11434/v1"
            )
            # Ollama doesn't require API key but OpenAI SDK needs one, use dummy value
            client = OpenAI(base_url=ollama_base, api_key="ollama", timeout=timeout)
            resolved_deployment = model
            is_ollama = True
        elif resolved_provider == "azure":
            # Azure OpenAI
            azure_api_key = os.getenv("AZURE_OPENAI_API_KEY")
            azure_endpoint = api_base or os.getenv("AZURE_OPENAI_ENDPOINT")
            client = AzureOpenAI(
                api_key=azure_api_key,
                azure_endpoint=azure_endpoint,
                api_version=os.getenv("OPENAI_API_VERSION", "2024-02-15-preview"),
                timeout=timeout,
            )
            # Deployment resolution: YAML param → env var → model (Rust parity)
            resolved_deployment = (
                deployment or os.getenv("AZURE_OPENAI_DEPLOYMENT") or model
            )
        else:
            # Standard OpenAI
            if api_base:
                client = OpenAI(base_url=api_base, timeout=timeout)
            else:
                client = OpenAI(timeout=timeout)
            resolved_deployment = model

        # TEA-BUILTIN-005.6: Wrap client with track_openai for Opik tracing
        # This provides rich LLM telemetry (model, tokens, latency) in Opik dashboard
        if opik_trace:
            try:
                from opik.integrations.openai import track_openai
                from opik import opik_context
                import logging

                _logger = logging.getLogger(__name__)

                # Debug: Check trace context before wrapping
                trace_data = opik_context.get_current_trace_data()
                span_data = opik_context.get_current_span_data()
                _logger.debug(
                    f"[OPIK DEBUG llm_call] Before track_openai: "
                    f"trace={trace_data.id if trace_data else None}, "
                    f"span={span_data.id if span_data else None}, "
                    f"project={opik_project_name}"
                )

                # Wrap client with track_openai
                client = track_openai(client, project_name=opik_project_name)

                # Debug: Check trace context after wrapping
                trace_data = opik_context.get_current_trace_data()
                _logger.debug(
                    f"[OPIK DEBUG llm_call] After track_openai: "
                    f"trace={trace_data.id if trace_data else None}"
                )
            except ImportError:
                import warnings

                warnings.warn(
                    "opik_trace=True but opik SDK not installed. "
                    "Install with: pip install opik",
                    RuntimeWarning,
                )

        # Filter out The Edge Agent internal parameters and retry parameters
        filtered_kwargs = {
            k: v
            for k, v in kwargs.items()
            if k
            not in (
                "state",
                "config",
                "node",
                "graph",
                "parallel_results",
                "max_retries",
                "base_delay",
                "max_delay",
                "opik_trace",
                "opik_project_name",
                "provider",
                "api_base",
            )
        }

        # Helper function to extract Retry-After header
        def extract_retry_after(error):
            """Extract Retry-After value from error response headers."""
            retry_after = None
            if hasattr(error, "response") and error.response is not None:
                retry_after = error.response.headers.get("Retry-After")
                if retry_after:
                    try:
                        retry_after = float(retry_after)
                    except (ValueError, TypeError):
                        retry_after = None
            return retry_after

        # Helper function to make API call
        # TEA-BUILTIN-005.6: track_openai wrapper handles span creation automatically
        def make_api_call():
            """Make the OpenAI API call (wrapped by track_openai if opik_trace=True)."""
            return client.chat.completions.create(
                model=resolved_deployment,
                messages=messages,
                temperature=temperature,
                **filtered_kwargs,
            )

        # Helper function to build result with optional cost
        def build_result(response, extra_fields=None):
            """Build result dict with optional cost calculation."""
            # Deep serialize to avoid Pydantic warnings from nested objects
            usage = _deep_serialize(response.usage) if response.usage else {}
            result = {"content": response.choices[0].message.content, "usage": usage}
            # Add cost estimation when opik_trace is enabled (skip for Ollama - free/local)
            if opik_trace and usage and not is_ollama:
                result["cost_usd"] = calculate_cost(model, usage)
            if extra_fields:
                result.update(extra_fields)
            # TEA-OBS-003.1: capture into trace span (best-effort)
            _capture_llm_payload_to_span(messages, result, response)
            return result

        # No retry logic (max_retries=0) - respect Retry-After once
        if max_retries == 0:
            try:
                response = make_api_call()
                return build_result(response)
            except RateLimitError as e:
                # Respect Retry-After header once
                retry_after = extract_retry_after(e)
                if retry_after:
                    time.sleep(retry_after)
                    try:
                        response = make_api_call()
                        return build_result(response)
                    except Exception:
                        # Let the exception propagate for flow-level retry
                        raise
                else:
                    # No Retry-After header - let flow-level retry handle it
                    raise

        # Full retry logic (max_retries>0)
        attempts = 0
        total_delay = 0.0
        last_error = None

        while attempts <= max_retries:
            try:
                response = make_api_call()
                return build_result(
                    response, {"attempts": attempts + 1, "total_delay": total_delay}
                )

            except RateLimitError as e:
                # Rate limit - check for Retry-After header
                last_error = e
                attempts += 1

                if attempts > max_retries:
                    break

                # Try to parse Retry-After from response headers
                retry_after = extract_retry_after(e)

                # Use Retry-After if available, otherwise exponential backoff
                if retry_after is not None:
                    delay = min(retry_after, max_delay)
                else:
                    delay = min(base_delay * (2 ** (attempts - 1)), max_delay)

                total_delay += delay
                time.sleep(delay)

            except (APIConnectionError, APITimeoutError) as e:
                # Connection/timeout errors - retry
                last_error = e
                attempts += 1

                if attempts > max_retries:
                    break

                delay = min(base_delay * (2 ** (attempts - 1)), max_delay)
                total_delay += delay
                time.sleep(delay)

            except APIError as e:
                # Check if it's a 5xx error (retryable)
                status_code = getattr(e, "status_code", None)

                if status_code is not None and 500 <= status_code < 600:
                    # Server error - retry
                    last_error = e
                    attempts += 1

                    if attempts > max_retries:
                        break

                    delay = min(base_delay * (2 ** (attempts - 1)), max_delay)
                    total_delay += delay
                    time.sleep(delay)
                else:
                    # 4xx error (except 429) - fail fast
                    return {
                        "error": f"LLM API error (non-retryable): {str(e)}",
                        "success": False,
                        "attempts": attempts + 1,
                        "status_code": status_code,
                    }

            except Exception as e:
                # Unexpected error - fail fast
                return {
                    "error": f"Unexpected error: {str(e)}",
                    "success": False,
                    "attempts": attempts + 1,
                }

        # Max retries exceeded
        return {
            "error": f"Max retries ({max_retries}) exceeded. Last error: {str(last_error)}",
            "success": False,
            "attempts": attempts,
            "total_delay": total_delay,
        }

    registry["llm.call"] = llm_call
    registry["actions.llm_call"] = llm_call

    def llm_stream(
        state,
        model=None,
        messages=None,
        prompt=None,  # TEA-LLM-005: Rust parity - simple prompt string
        system=None,  # TEA-LLM-005: Rust parity - system message with prompt
        temperature=0.7,
        opik_trace=False,
        opik_project_name=None,
        provider="auto",
        api_base=None,
        deployment=None,  # Azure deployment name (Rust parity)
        timeout=300,
        shell_provider=None,
        shell_command=None,
        **kwargs,
    ):
        """
        Stream LLM responses token-by-token.

        Uses OpenAI streaming API to yield partial content chunks as they arrive.
        This action aggregates all chunks and returns the final result.

        Provider detection follows same priority as llm.call:
        1. Explicit `provider` parameter
        2. Environment variable detection (OLLAMA_API_BASE, AZURE_OPENAI_*)
        3. Default → OpenAI

        Azure deployment resolution: deployment param → AZURE_OPENAI_DEPLOYMENT env → model param

        For LiteLLM (TEA-LLM-003):
        - Supports 100+ LLM providers via unified streaming interface
        - Model format: "provider/model-name" (e.g., "anthropic/claude-3-opus")

        For Shell CLI (TEA-LLM-004):
        - Execute local CLI commands with line-by-line streaming
        - Use provider: "shell" with shell_provider: "claude" (or other)

        Args:
            state: Current state dictionary
            model: Model name (e.g., "gpt-4", "llama3.2", "anthropic/claude-3-opus")
            messages: List of message dicts with 'role' and 'content'. Takes precedence over prompt.
            prompt: Simple prompt string (TEA-LLM-005 - Rust parity). Alternative to messages array.
                   When provided without messages, converts to [{"role": "user", "content": prompt}].
            system: System message (TEA-LLM-005 - Rust parity). Only used with prompt parameter.
                   When provided, prepends [{"role": "system", "content": system}] to messages.
            temperature: Sampling temperature (default: 0.7)
            opik_trace: If True, wrap client with Opik's track_openai for rich LLM
                       telemetry. Opik's wrapper handles streaming chunk aggregation.
                       For LiteLLM, uses OpikLogger callback.
                       Default: False (opt-in feature).
            provider: LLM provider - "auto" (detect), "openai", "azure", "ollama", "litellm", or "shell"
            api_base: Custom API base URL (overrides defaults)
            timeout: Request timeout in seconds (default: 300)
            shell_provider: Shell provider name when provider="shell" (e.g., "claude", "gemini", "qwen")
            **kwargs: Additional parameters passed to OpenAI/LiteLLM

        Returns:
            {"content": str, "usage": dict, "streamed": True, "chunk_count": int}
            When opik_trace=True (and not Ollama):
                Result dict also includes "cost_usd": float (estimated cost)
            When provider=litellm:
                Result dict also includes "cost_usd": float (from LiteLLM cost tracking)
            When provider=shell:
                {"content": str, "usage": {}, "streamed": True, "chunk_count": int, ...}
            Or {"error": str, "success": False} on failure

        Examples:
            # Using prompt (simple)
            result = llm_stream(state, "gpt-4", prompt="Tell me a story")

            # Using prompt with system
            result = llm_stream(state, "gpt-4", prompt="Tell me a story", system="Be brief")

            # Using messages (traditional)
            result = llm_stream(state, "gpt-4", messages=[{"role": "user", "content": "Hello"}])
        """
        try:
            # Determine provider based on priority (same as llm.call)
            resolved_provider = provider.lower() if provider else "auto"

            if resolved_provider == "auto":
                if os.getenv("OLLAMA_API_BASE"):
                    resolved_provider = "ollama"
                elif os.getenv("AZURE_OPENAI_API_KEY") and os.getenv(
                    "AZURE_OPENAI_ENDPOINT"
                ):
                    resolved_provider = "azure"
                else:
                    resolved_provider = "openai"

            # TEA-LLM-005: Convert prompt to messages if provided (Rust parity)
            messages = _convert_prompt_to_messages(messages, prompt, system)
            if messages is None:
                return {
                    "error": "Missing required parameter: prompt or messages",
                    "success": False,
                }

            # Shell provider - execute CLI commands with streaming (TEA-LLM-004)
            if resolved_provider == "shell":
                if not shell_provider:
                    return {
                        "error": "provider='shell' requires shell_provider parameter "
                        "(e.g., shell_provider='claude')",
                        "success": False,
                    }
                return _stream_shell_provider(
                    shell_provider=shell_provider,
                    messages=messages,
                    timeout=timeout,
                    model=model,
                    shell_command=shell_command,
                    **kwargs,
                )

            # Validate model is provided for providers that require it
            if not model:
                return {
                    "error": f"model is required for provider '{resolved_provider}'",
                    "success": False,
                }

            # LiteLLM provider - uses separate streaming code path (TEA-LLM-003)
            if resolved_provider == "litellm":
                try:
                    import litellm
                except ImportError:
                    return {
                        "error": "LiteLLM library not installed. Install with: pip install litellm",
                        "success": False,
                    }

                # Set up Opik callback if requested
                if opik_trace:
                    try:
                        from opik.integrations.litellm import OpikLogger

                        opik_logger = OpikLogger()
                        litellm.callbacks = [opik_logger]
                    except ImportError:
                        import warnings

                        warnings.warn(
                            "opik_trace=True but opik SDK not installed. "
                            "Install with: pip install opik",
                            RuntimeWarning,
                        )

                # Filter out internal parameters
                filtered_kwargs = {
                    k: v
                    for k, v in kwargs.items()
                    if k
                    not in (
                        "state",
                        "config",
                        "node",
                        "graph",
                        "parallel_results",
                        "opik_trace",
                        "opik_project_name",
                        "provider",
                        "api_base",
                    )
                }

                if api_base:
                    filtered_kwargs["api_base"] = api_base

                # TEA-BUILTIN-005.5: Add opik project_name in metadata for LiteLLM
                if opik_trace and opik_project_name:
                    existing_metadata = filtered_kwargs.get("metadata", {})
                    if isinstance(existing_metadata, dict):
                        existing_metadata["opik"] = {"project_name": opik_project_name}
                        filtered_kwargs["metadata"] = existing_metadata
                    else:
                        filtered_kwargs["metadata"] = {
                            "opik": {"project_name": opik_project_name}
                        }

                # Use LiteLLM streaming
                stream = litellm.completion(
                    model=model,
                    messages=messages,
                    temperature=temperature,
                    stream=True,
                    **filtered_kwargs,
                )

                full_content = []
                chunk_index = 0
                usage_data = {}

                for chunk in stream:
                    if chunk.choices and chunk.choices[0].delta.content:
                        content = chunk.choices[0].delta.content
                        full_content.append(content)
                        chunk_index += 1

                    # Capture usage if available (deep serialize to avoid Pydantic warnings)
                    if hasattr(chunk, "usage") and chunk.usage is not None:
                        usage_data = _deep_serialize(chunk.usage)

                result = {
                    "content": "".join(full_content),
                    "usage": usage_data,
                    "streamed": True,
                    "chunk_count": chunk_index,
                }

                # LiteLLM cost calculation (if usage available)
                if usage_data:
                    try:
                        # For streaming, we need to estimate cost from usage
                        cost = litellm.cost_per_token(
                            model=model,
                            prompt_tokens=usage_data.get("prompt_tokens", 0),
                            completion_tokens=usage_data.get("completion_tokens", 0),
                        )
                        if isinstance(cost, tuple):
                            result["cost_usd"] = round(sum(cost), 6)
                        else:
                            result["cost_usd"] = round(cost, 6)
                    except Exception:
                        # Cost calculation may fail for some providers
                        pass

                return result

            # OpenAI/Azure/Ollama providers - use OpenAI SDK
            try:
                from openai import OpenAI, AzureOpenAI
            except ImportError:
                return {
                    "error": "OpenAI library not installed. Install with: pip install openai>=1.0.0",
                    "success": False,
                }

            # Initialize client based on resolved provider
            is_ollama = False
            if resolved_provider == "ollama":
                ollama_base = api_base or os.getenv(
                    "OLLAMA_API_BASE", "http://localhost:11434/v1"
                )
                client = OpenAI(base_url=ollama_base, api_key="ollama")
                resolved_deployment = model
                is_ollama = True
            elif resolved_provider == "azure":
                azure_api_key = os.getenv("AZURE_OPENAI_API_KEY")
                azure_endpoint = api_base or os.getenv("AZURE_OPENAI_ENDPOINT")
                client = AzureOpenAI(
                    api_key=azure_api_key,
                    azure_endpoint=azure_endpoint,
                    api_version=os.getenv("OPENAI_API_VERSION", "2024-02-15-preview"),
                )
                # Deployment resolution: YAML param → env var → model (Rust parity)
                resolved_deployment = (
                    deployment or os.getenv("AZURE_OPENAI_DEPLOYMENT") or model
                )
            else:
                if api_base:
                    client = OpenAI(base_url=api_base)
                else:
                    client = OpenAI()
                resolved_deployment = model

            # Apply Opik tracing wrapper if requested
            if opik_trace:
                try:
                    from opik.integrations.openai import track_openai

                    # TEA-BUILTIN-005.5: Always wrap with track_openai for each call
                    client = track_openai(client, project_name=opik_project_name)
                except ImportError:
                    import warnings

                    warnings.warn(
                        "opik_trace=True but opik SDK not installed. "
                        "Install with: pip install opik",
                        RuntimeWarning,
                    )

            # Filter out internal parameters
            filtered_kwargs = {
                k: v
                for k, v in kwargs.items()
                if k
                not in (
                    "state",
                    "config",
                    "node",
                    "graph",
                    "parallel_results",
                    "opik_trace",
                    "provider",
                    "api_base",
                )
            }

            stream = client.chat.completions.create(
                model=resolved_deployment,
                messages=messages,
                temperature=temperature,
                stream=True,
                stream_options={"include_usage": True},
                **filtered_kwargs,
            )

            # Collect full content for final result
            full_content = []
            chunk_index = 0
            usage_data = {}

            for chunk in stream:
                if chunk.choices and chunk.choices[0].delta.content:
                    content = chunk.choices[0].delta.content
                    full_content.append(content)
                    chunk_index += 1

                # Capture usage if available (deep serialize to avoid Pydantic warnings)
                if hasattr(chunk, "usage") and chunk.usage is not None:
                    usage_data = _deep_serialize(chunk.usage)

            result = {
                "content": "".join(full_content),
                "usage": usage_data,
                "streamed": True,
                "chunk_count": chunk_index,
            }

            # Add cost estimation when opik_trace is enabled (skip for Ollama - free/local)
            if opik_trace and usage_data and not is_ollama:
                result["cost_usd"] = calculate_cost(model, usage_data)

            return result

        except Exception as e:
            return {"error": f"LLM streaming failed: {str(e)}", "success": False}

    registry["llm.stream"] = llm_stream
    registry["actions.llm_stream"] = llm_stream

    def llm_retry(
        state,
        model=None,
        messages=None,
        max_retries=3,
        base_delay=1.0,
        max_delay=60.0,
        temperature=0.7,
        **kwargs,
    ):
        """
        DEPRECATED: Use llm.call with max_retries parameter instead.

        This action is deprecated and will be removed in v0.9.0.
        It now delegates to llm.call with the same parameters.

        Migration:
            # Before:
            uses: llm.retry
            with:
              max_retries: 3

            # After:
            uses: llm.call
            with:
              max_retries: 3

        Args:
            state: Current state dictionary
            model: Model name (e.g., "gpt-4", "gpt-3.5-turbo")
            messages: List of message dicts with 'role' and 'content'
            max_retries: Maximum number of retry attempts (default: 3)
            base_delay: Initial delay in seconds (default: 1.0)
            max_delay: Maximum delay between retries (default: 60.0)
            temperature: Sampling temperature (default: 0.7)
            **kwargs: Additional parameters passed to OpenAI

        Returns:
            {"content": str, "usage": dict, "attempts": int, "total_delay": float}
            Or {"error": str, "success": False, "attempts": int} on failure
        """
        import warnings

        warnings.warn(
            "llm.retry is deprecated. Use llm.call with max_retries parameter instead. "
            "This action will be removed in v0.9.0.",
            DeprecationWarning,
            stacklevel=2,
        )
        return llm_call(
            state,
            model,
            messages,
            max_retries=max_retries,
            base_delay=base_delay,
            max_delay=max_delay,
            temperature=temperature,
            **kwargs,
        )

    registry["llm.retry"] = llm_retry
    registry["actions.llm_retry"] = llm_retry

    def llm_tools(
        state,
        model=None,
        messages=None,
        prompt=None,  # TEA-LLM-005: Rust parity - simple prompt string
        system=None,  # TEA-LLM-005: Rust parity - system message with prompt
        tools=None,
        tool_choice="auto",
        max_tool_rounds=10,
        temperature=0.7,
        opik_trace=False,
        opik_project_name=None,
        provider="auto",
        api_base=None,
        deployment=None,  # Azure deployment name (Rust parity)
        **kwargs,
    ):
        """
        LLM call with tool/function calling support.

        Supports OpenAI function calling with automatic dispatch to registered
        actions. Handles multi-turn tool use (call -> result -> continue).

        Provider detection follows same priority as llm.call:
        1. Explicit `provider` parameter
        2. Environment variable detection (OLLAMA_API_BASE, AZURE_OPENAI_*)
        3. Default → OpenAI

        Azure deployment resolution: deployment param → AZURE_OPENAI_DEPLOYMENT env → model param

        For LiteLLM (TEA-LLM-003):
        - Supports 100+ LLM providers with tool calling via unified interface
        - Model format: "provider/model-name" (e.g., "anthropic/claude-3-opus")
        - Tool calling support varies by provider/model

        Note: Tool calling with Ollama requires models that support it
        (e.g., llama3.1+, mistral-nemo, qwen2.5).

        Args:
            state: Current state dictionary
            model: Model name (e.g., "gpt-4", "llama3.1", "anthropic/claude-3-opus")
            messages: List of message dicts with 'role' and 'content'. Takes precedence over prompt.
            prompt: Simple prompt string (TEA-LLM-005 - Rust parity). Alternative to messages array.
                   When provided without messages, converts to [{"role": "user", "content": prompt}].
            system: System message (TEA-LLM-005 - Rust parity). Only used with prompt parameter.
                   When provided, prepends [{"role": "system", "content": system}] to messages.
            tools: List of tool definitions (YAML-style or OpenAI-style)
            tool_choice: Tool selection mode - "auto", "none", or specific tool
            max_tool_rounds: Maximum tool call rounds (default: 10)
            temperature: Sampling temperature (default: 0.7)
            opik_trace: If True, enable Opik tracing for LLM calls.
                       For LiteLLM, uses OpikLogger callback.
                       Default: False (opt-in feature).
            provider: LLM provider - "auto" (detect), "openai", "azure", "ollama", or "litellm"
            api_base: Custom API base URL (overrides defaults)
            **kwargs: Additional parameters passed to OpenAI/LiteLLM

        Examples:
            # Using prompt with tools
            result = llm_tools(state, model="gpt-4", prompt="What's the weather?", tools=[...])

            # Using prompt with system and tools
            result = llm_tools(state, model="gpt-4", prompt="Check weather",
                             system="Use tools when helpful", tools=[...])

        Tool definition YAML schema:
            tools:
              - name: search_web
                description: Search the web for information
                parameters:
                  query:
                    type: string
                    description: Search query
                    required: true
                action: web.search  # Maps to registered action

        Returns:
            {
                "content": str,
                "tool_calls": List[dict],  # All tool calls made
                "tool_results": List[dict],  # Results from each tool call
                "rounds": int  # Number of tool call rounds
            }
            Or {"error": str, "success": False} on failure
        """
        import os

        # Convert YAML-style tools to OpenAI format
        def convert_tool_to_openai_format(tool_def):
            """Convert YAML tool definition to OpenAI function schema."""
            if "function" in tool_def:
                # Already in OpenAI format
                return tool_def

            # YAML-style definition
            name = tool_def.get("name")
            description = tool_def.get("description", "")
            params = tool_def.get("parameters", {})

            # Build JSON Schema for parameters
            properties = {}
            required = []

            for param_name, param_spec in params.items():
                if isinstance(param_spec, dict):
                    prop = {
                        "type": param_spec.get("type", "string"),
                        "description": param_spec.get("description", ""),
                    }
                    if "enum" in param_spec:
                        prop["enum"] = param_spec["enum"]
                    properties[param_name] = prop

                    if param_spec.get("required", False):
                        required.append(param_name)
                else:
                    # Simple type string
                    properties[param_name] = {"type": str(param_spec)}

            return {
                "type": "function",
                "function": {
                    "name": name,
                    "description": description,
                    "parameters": {
                        "type": "object",
                        "properties": properties,
                        "required": required,
                    },
                },
            }

        # Validate tool definitions
        def validate_tool_definition(tool_def):
            """Validate a tool definition and return error message if invalid."""
            if not isinstance(tool_def, dict):
                return "Tool definition must be a dictionary"

            # Check if it's OpenAI format
            if "function" in tool_def:
                func = tool_def["function"]
                if not func.get("name"):
                    return "Tool function must have a 'name'"
                return None

            # YAML-style format
            if not tool_def.get("name"):
                return "Tool must have a 'name'"

            # Validate action reference (security check)
            action_ref = tool_def.get("action")
            if action_ref:
                # Check that action doesn't contain dangerous patterns
                if ".." in action_ref or "/" in action_ref or "\\" in action_ref:
                    return f"Invalid action reference: {action_ref}"
                # Check action exists in registry
                if action_ref not in engine.actions_registry:
                    return f"Action '{action_ref}' not found in registry"

            return None

        # Build tool name to action mapping
        tool_action_map = {}
        for tool_def in tools:
            if isinstance(tool_def, dict):
                if "function" in tool_def:
                    name = tool_def["function"].get("name")
                else:
                    name = tool_def.get("name")

                action = tool_def.get("action")
                if name and action:
                    tool_action_map[name] = action

        # Validate all tools first
        openai_tools = []
        for tool_def in tools:
            error = validate_tool_definition(tool_def)
            if error:
                return {"error": f"Invalid tool definition: {error}", "success": False}
            openai_tools.append(convert_tool_to_openai_format(tool_def))

        # Determine provider based on priority (same as llm.call)
        resolved_provider = provider.lower() if provider else "auto"

        if resolved_provider == "auto":
            if os.getenv("OLLAMA_API_BASE"):
                resolved_provider = "ollama"
            elif os.getenv("AZURE_OPENAI_API_KEY") and os.getenv(
                "AZURE_OPENAI_ENDPOINT"
            ):
                resolved_provider = "azure"
            else:
                resolved_provider = "openai"

        # TEA-LLM-005: Convert prompt to messages if provided (Rust parity)
        messages = _convert_prompt_to_messages(messages, prompt, system)
        if messages is None:
            return {
                "error": "Missing required parameter: prompt or messages",
                "success": False,
            }

        # Validate model is provided (shell provider not supported for tool calling)
        if not model:
            return {
                "error": f"model is required for provider '{resolved_provider}'",
                "success": False,
            }

        # LiteLLM provider - uses separate tool calling code path (TEA-LLM-003)
        if resolved_provider == "litellm":
            try:
                import litellm
            except ImportError:
                return {
                    "error": "LiteLLM library not installed. Install with: pip install litellm",
                    "success": False,
                }

            # Set up Opik callback if requested
            if opik_trace:
                try:
                    from opik.integrations.litellm import OpikLogger

                    opik_logger = OpikLogger()
                    litellm.callbacks = [opik_logger]
                except ImportError:
                    import warnings

                    warnings.warn(
                        "opik_trace=True but opik SDK not installed. "
                        "Install with: pip install opik",
                        RuntimeWarning,
                    )

            # Filter out internal parameters
            filtered_kwargs = {
                k: v
                for k, v in kwargs.items()
                if k
                not in (
                    "state",
                    "config",
                    "node",
                    "graph",
                    "parallel_results",
                    "tools",
                    "tool_choice",
                    "max_tool_rounds",
                    "opik_trace",
                    "opik_project_name",
                    "provider",
                    "api_base",
                )
            }

            if api_base:
                filtered_kwargs["api_base"] = api_base

            # TEA-BUILTIN-005.5: Add opik project_name in metadata for LiteLLM
            if opik_trace and opik_project_name:
                existing_metadata = filtered_kwargs.get("metadata", {})
                if isinstance(existing_metadata, dict):
                    existing_metadata["opik"] = {"project_name": opik_project_name}
                    filtered_kwargs["metadata"] = existing_metadata
                else:
                    filtered_kwargs["metadata"] = {
                        "opik": {"project_name": opik_project_name}
                    }

            current_messages = list(messages)
            all_tool_calls = []
            all_tool_results = []
            rounds = 0

            while rounds < max_tool_rounds:
                try:
                    response = litellm.completion(
                        model=model,
                        messages=current_messages,
                        tools=openai_tools if openai_tools else None,
                        tool_choice=tool_choice if openai_tools else None,
                        temperature=temperature,
                        **filtered_kwargs,
                    )

                    message = response.choices[0].message

                    # Check if there are tool calls
                    if not message.tool_calls:
                        return {
                            "content": message.content or "",
                            "tool_calls": all_tool_calls,
                            "tool_results": all_tool_results,
                            "rounds": rounds,
                        }

                    # Process tool calls
                    rounds += 1
                    current_messages.append(message)

                    for tool_call in message.tool_calls:
                        tool_name = tool_call.function.name
                        try:
                            tool_args = json.loads(tool_call.function.arguments)
                        except json.JSONDecodeError:
                            tool_args = {}

                        call_record = {
                            "id": tool_call.id,
                            "name": tool_name,
                            "arguments": tool_args,
                        }
                        all_tool_calls.append(call_record)

                        action_name = tool_action_map.get(tool_name)
                        if action_name and action_name in engine.actions_registry:
                            action_func = engine.actions_registry[action_name]
                            try:
                                result = action_func(state=state, **tool_args)
                                result_str = json.dumps(result, default=str)
                            except Exception as e:
                                result_str = json.dumps({"error": str(e)})
                        else:
                            result_str = json.dumps(
                                {
                                    "note": f"Tool '{tool_name}' called but no action mapped",
                                    "arguments": tool_args,
                                }
                            )

                        result_record = {
                            "tool_call_id": tool_call.id,
                            "name": tool_name,
                            "result": result_str,
                        }
                        all_tool_results.append(result_record)

                        current_messages.append(
                            {
                                "role": "tool",
                                "tool_call_id": tool_call.id,
                                "content": result_str,
                            }
                        )

                except Exception as e:
                    return {
                        "error": f"LLM tool calling failed: {str(e)}",
                        "success": False,
                        "tool_calls": all_tool_calls,
                        "tool_results": all_tool_results,
                        "rounds": rounds,
                    }

            return {
                "content": "",
                "tool_calls": all_tool_calls,
                "tool_results": all_tool_results,
                "rounds": rounds,
                "warning": f"Max tool rounds ({max_tool_rounds}) reached",
            }

        # OpenAI/Azure/Ollama providers - use OpenAI SDK
        try:
            from openai import OpenAI, AzureOpenAI
        except ImportError:
            return {
                "error": "OpenAI library not installed. Install with: pip install openai>=1.0.0",
                "success": False,
            }

        # Initialize client based on resolved provider
        if resolved_provider == "ollama":
            ollama_base = api_base or os.getenv(
                "OLLAMA_API_BASE", "http://localhost:11434/v1"
            )
            client = OpenAI(base_url=ollama_base, api_key="ollama")
            resolved_deployment = model
        elif resolved_provider == "azure":
            azure_api_key = os.getenv("AZURE_OPENAI_API_KEY")
            azure_endpoint = api_base or os.getenv("AZURE_OPENAI_ENDPOINT")
            client = AzureOpenAI(
                api_key=azure_api_key,
                azure_endpoint=azure_endpoint,
                api_version=os.getenv("OPENAI_API_VERSION", "2024-02-15-preview"),
            )
            # Deployment resolution: YAML param → env var → model (Rust parity)
            resolved_deployment = (
                deployment or os.getenv("AZURE_OPENAI_DEPLOYMENT") or model
            )
        else:
            if api_base:
                client = OpenAI(base_url=api_base)
            else:
                client = OpenAI()
            resolved_deployment = model

        # Apply Opik tracing wrapper if requested (for OpenAI/Azure/Ollama)
        if opik_trace:
            try:
                from opik.integrations.openai import track_openai

                # TEA-BUILTIN-005.5: Always wrap with track_openai for each call
                client = track_openai(client, project_name=opik_project_name)
            except ImportError:
                import warnings

                warnings.warn(
                    "opik_trace=True but opik SDK not installed. "
                    "Install with: pip install opik",
                    RuntimeWarning,
                )

        current_messages = list(messages)  # Copy messages
        all_tool_calls = []
        all_tool_results = []
        rounds = 0

        while rounds < max_tool_rounds:
            try:
                response = client.chat.completions.create(
                    model=resolved_deployment,
                    messages=current_messages,
                    tools=openai_tools if openai_tools else None,
                    tool_choice=tool_choice if openai_tools else None,
                    temperature=temperature,
                    **{
                        k: v
                        for k, v in kwargs.items()
                        if k
                        not in (
                            "state",
                            "tools",
                            "tool_choice",
                            "max_tool_rounds",
                            "opik_trace",
                            "provider",
                            "api_base",
                        )
                    },
                )

                message = response.choices[0].message

                # Check if there are tool calls
                if not message.tool_calls:
                    # No more tool calls - return final content
                    return {
                        "content": message.content or "",
                        "tool_calls": all_tool_calls,
                        "tool_results": all_tool_results,
                        "rounds": rounds,
                    }

                # Process tool calls
                rounds += 1
                current_messages.append(message)  # Add assistant message

                for tool_call in message.tool_calls:
                    tool_name = tool_call.function.name
                    try:
                        tool_args = json.loads(tool_call.function.arguments)
                    except json.JSONDecodeError:
                        tool_args = {}

                    # Record tool call
                    call_record = {
                        "id": tool_call.id,
                        "name": tool_name,
                        "arguments": tool_args,
                    }
                    all_tool_calls.append(call_record)

                    # Dispatch to action if mapped
                    action_name = tool_action_map.get(tool_name)
                    if action_name and action_name in engine.actions_registry:
                        action_func = engine.actions_registry[action_name]
                        try:
                            result = action_func(state=state, **tool_args)
                            result_str = json.dumps(result, default=str)
                        except Exception as e:
                            result_str = json.dumps({"error": str(e)})
                    else:
                        # No action mapped - return tool call info for manual handling
                        result_str = json.dumps(
                            {
                                "note": f"Tool '{tool_name}' called but no action mapped",
                                "arguments": tool_args,
                            }
                        )

                    # Record result
                    result_record = {
                        "tool_call_id": tool_call.id,
                        "name": tool_name,
                        "result": result_str,
                    }
                    all_tool_results.append(result_record)

                    # Add tool result to messages for next round
                    current_messages.append(
                        {
                            "role": "tool",
                            "tool_call_id": tool_call.id,
                            "content": result_str,
                        }
                    )

            except Exception as e:
                return {
                    "error": f"LLM tool calling failed: {str(e)}",
                    "success": False,
                    "tool_calls": all_tool_calls,
                    "tool_results": all_tool_results,
                    "rounds": rounds,
                }

        # Max rounds exceeded
        return {
            "content": "",
            "tool_calls": all_tool_calls,
            "tool_results": all_tool_results,
            "rounds": rounds,
            "warning": f"Max tool rounds ({max_tool_rounds}) reached",
        }

    registry["llm.tools"] = llm_tools
    registry["actions.llm_tools"] = llm_tools

    def llm_similarity(
        state,
        text_a=None,
        text_b=None,
        vector_a=None,
        vector_b=None,
        model="text-embedding-3-small",
        provider="auto",
        api_base=None,
        **kwargs,
    ):
        """
        Compute cosine similarity between two texts or two pre-computed vectors.

        Operates in two modes:

        **Text mode** (``text_a`` + ``text_b``):
            Embeds both texts via the OpenAI embeddings API (or an
            OpenAI-compatible endpoint such as Ollama) and then computes
            cosine similarity on the resulting vectors.  Provider detection
            follows the same priority order as ``llm.call``:

            1. Explicit ``provider`` parameter.
            2. Environment variables: ``OLLAMA_API_BASE`` → Ollama,
               ``AZURE_OPENAI_API_KEY`` + ``AZURE_OPENAI_ENDPOINT`` → Azure.
            3. Default → OpenAI.

        **Vector mode** (``vector_a`` + ``vector_b``):
            Accepts pre-computed float vectors and computes cosine similarity
            directly — no API call is made.

        Args:
            state: Current state dictionary (used for Jinja-resolved values).
            text_a: First input text (text mode).
            text_b: Second input text (text mode).
            vector_a: First pre-computed embedding vector (vector mode).
            vector_b: Second pre-computed embedding vector (vector mode).
            model: Embedding model name (default: ``text-embedding-3-small``).
                   Only used in text mode.
            provider: LLM provider — ``"auto"`` (detect), ``"openai"``,
                      ``"azure"``, or ``"ollama"``.  Only used in text mode.
            api_base: Custom API base URL (overrides defaults).
                      Only used in text mode.
            **kwargs: Reserved for future use.

        Returns:
            dict with keys:

            * ``cosine_similarity`` (float): Score in the range [-1, 1].
            * ``interpretation`` (str): Human-readable label derived from
              thresholds: ``> 0.8`` → "Very similar", ``> 0.5`` →
              "Somewhat similar", ``> 0.2`` → "Not very similar",
              ``<= 0.2`` → "Unrelated".
            * ``text_a`` (str): Echoed back only in text mode.
            * ``text_b`` (str): Echoed back only in text mode.

            On error: ``{"error": str, "success": False}``.

        Examples:
            # Text mode — embed and compare
            result = llm_similarity(
                state,
                text_a="The cat sat on the mat",
                text_b="A feline rested on a rug",
                model="text-embedding-3-small",
            )
            # {"cosine_similarity": 0.91, "interpretation": "Very similar", ...}

            # Vector mode — no API call
            result = llm_similarity(
                state,
                vector_a=[0.1, 0.2, 0.3],
                vector_b=[0.1, 0.2, 0.4],
            )
            # {"cosine_similarity": 0.998..., "interpretation": "Very similar"}
        """
        # ------------------------------------------------------------------
        # Import the pure-Python cosine_similarity helper from rag_actions so
        # we don't duplicate the math.  The import is deferred to keep startup
        # fast and to avoid a circular dependency at module load time.
        # ------------------------------------------------------------------
        try:
            from .rag_actions import cosine_similarity as _cosine_similarity
        except ImportError:
            # Inline fallback — keeps llm_similarity self-contained if rag_actions
            # is ever unavailable.
            import math as _math

            def _cosine_similarity(a, b):
                dot = sum(x * y for x, y in zip(a, b))
                norm_a = _math.sqrt(sum(x * x for x in a))
                norm_b = _math.sqrt(sum(x * x for x in b))
                if norm_a == 0 or norm_b == 0:
                    return 0.0
                return dot / (norm_a * norm_b)

        def _interpret(score: float) -> str:
            if score > 0.8:
                return "Very similar"
            if score > 0.5:
                return "Somewhat similar"
            if score > 0.2:
                return "Not very similar"
            return "Unrelated"

        # ------------------------------------------------------------------
        # Vector mode — short-circuit before any API work
        # ------------------------------------------------------------------
        if vector_a is not None and vector_b is not None:
            if not isinstance(vector_a, (list, tuple)) or not isinstance(
                vector_b, (list, tuple)
            ):
                return {
                    "error": "vector_a and vector_b must be lists of floats",
                    "success": False,
                }
            if len(vector_a) != len(vector_b):
                return {
                    "error": (
                        f"vector_a length ({len(vector_a)}) does not match "
                        f"vector_b length ({len(vector_b)})"
                    ),
                    "success": False,
                }
            try:
                score = _cosine_similarity(
                    [float(x) for x in vector_a],
                    [float(x) for x in vector_b],
                )
            except (TypeError, ValueError) as exc:
                return {
                    "error": f"Could not convert vectors to floats: {exc}",
                    "success": False,
                }
            return {
                "cosine_similarity": score,
                "interpretation": _interpret(score),
            }

        # ------------------------------------------------------------------
        # Text mode — require both text inputs
        # ------------------------------------------------------------------
        if text_a is None or text_b is None:
            return {
                "error": (
                    "llm.similarity requires either (text_a + text_b) for text mode "
                    "or (vector_a + vector_b) for vector mode"
                ),
                "success": False,
            }

        # ------------------------------------------------------------------
        # Resolve provider (mirrors llm_call logic)
        # ------------------------------------------------------------------
        resolved_provider = (provider or "auto").lower()
        if resolved_provider in ("azure_openai", "azureopenai"):
            resolved_provider = "azure"

        if resolved_provider == "auto":
            if os.getenv("OLLAMA_API_BASE"):
                resolved_provider = "ollama"
            elif os.getenv("AZURE_OPENAI_API_KEY") and os.getenv(
                "AZURE_OPENAI_ENDPOINT"
            ):
                resolved_provider = "azure"
            else:
                resolved_provider = "openai"

        # ------------------------------------------------------------------
        # Build OpenAI-compatible client (same pattern as llm_call)
        # ------------------------------------------------------------------
        try:
            from openai import OpenAI, AzureOpenAI
        except ImportError:
            raise ImportError(
                "OpenAI library not installed. Install with: pip install openai"
            )

        if resolved_provider == "ollama":
            ollama_base = api_base or os.getenv(
                "OLLAMA_API_BASE", "http://localhost:11434/v1"
            )
            client = OpenAI(base_url=ollama_base, api_key="ollama")
        elif resolved_provider == "azure":
            azure_api_key = os.getenv("AZURE_OPENAI_API_KEY")
            azure_endpoint = api_base or os.getenv("AZURE_OPENAI_ENDPOINT")
            client = AzureOpenAI(
                api_key=azure_api_key,
                azure_endpoint=azure_endpoint,
                api_version=os.getenv("OPENAI_API_VERSION", "2024-02-15-preview"),
            )
        else:
            # Standard OpenAI
            if api_base:
                client = OpenAI(base_url=api_base)
            else:
                client = OpenAI()

        # ------------------------------------------------------------------
        # Embed both texts in a single API call (batch) to minimise latency
        # ------------------------------------------------------------------
        try:
            response = client.embeddings.create(
                model=model,
                input=[text_a, text_b],
            )
        except Exception as exc:
            return {
                "error": f"Embedding API error: {exc}",
                "success": False,
            }

        # Embeddings are returned in the same order as the input list
        embeddings = sorted(response.data, key=lambda item: item.index)
        if len(embeddings) < 2:
            return {
                "error": "Embedding API returned fewer vectors than expected",
                "success": False,
            }

        vec_a = embeddings[0].embedding
        vec_b = embeddings[1].embedding

        score = _cosine_similarity(vec_a, vec_b)

        return {
            "cosine_similarity": score,
            "interpretation": _interpret(score),
            "text_a": text_a,
            "text_b": text_b,
        }

    registry["llm.similarity"] = llm_similarity
    registry["actions.llm_similarity"] = llm_similarity
