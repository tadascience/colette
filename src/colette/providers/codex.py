"""Run a session with OpenAI Codex (`codex exec`).

Uses the existing Codex subscription login, but Colette's own Codex
home (`colette.toml`: `[paths] codex_home`, or `COLETTE_CODEX_HOME`), which
holds only a link to the login. The user's own Codex configuration and global
instructions are not loaded: they point at private material.

The session is fresh and not saved (`--ephemeral`), has no web search,
apps, plugins or memories, and runs in Codex's sandbox: read-only, or
writable in the run directory only when asked. The sandbox has no
network access.
"""

import json
import os
import re
import subprocess
import threading
from pathlib import Path

from colette.providers import Event, ProviderError, Result, Session
from colette.shell import english_env

DEFAULT_MODEL = "gpt-6.2-sol"
TIMEOUT_SECONDS = 60 * 60


def codex_home(configured: Path | None = None) -> Path:
    default = configured or Path.home() / ".config" / "colette" / "codex"
    return Path(os.environ.get("COLETTE_CODEX_HOME") or default)


def ensure_home(home: Path, user_home: Path = Path.home() / ".codex") -> Path:
    """Create Colette's Codex home, linked to the existing login."""
    home.mkdir(parents=True, exist_ok=True)
    auth = home / "auth.json"
    if not auth.exists():
        login = user_home / "auth.json"
        if not login.exists():
            raise ProviderError("Codex is not logged in: run `codex login` first.")
        auth.symlink_to(login)
    return home


def command(session: Session, schema_path: Path, last_message: Path) -> list[str]:
    return [
        "codex", "exec",
        "--cd", str(session.run_dir),
        "--sandbox", "workspace-write" if session.writable else "read-only",
        "--ephemeral",
        "--skip-git-repo-check",
        "--ignore-user-config",
        "--model", session.model or DEFAULT_MODEL,
        "--config", f'model_reasoning_effort="{session.effort}"',
        "--config", 'approval_policy="never"',
        "--config", 'web_search="disabled"',
        "--disable", "apps",
        "--disable", "plugins",
        "--disable", "memories",
        "--disable", "goals",
        "--output-schema", str(schema_path),
        "--output-last-message", str(last_message),
        "--json",
        "-",  # the prompt comes from standard input
    ]  # fmt: skip


def run(session: Session) -> Result:
    home = ensure_home(codex_home(session.provider_home))
    work = session.run_dir / "provider" / session.name
    work.mkdir(parents=True, exist_ok=True)
    schema_path = work / "schema.json"
    schema_path.write_text(json.dumps(session.schema, indent=2))
    last_message = work / "last-message.json"

    env = english_env()
    env["CODEX_HOME"] = str(home)
    # Credentials the session must not see.
    for name in ("GH_TOKEN", "GITHUB_TOKEN", "COLETTE_GH_TOKEN"):
        env.pop(name, None)

    with open(work / "events.jsonl", "wb") as events, open(work / "stderr.txt", "wb") as stderr:
        process = subprocess.Popen(
            command(session, schema_path, last_message),
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=stderr,
            env=env,
        )
        timed_out = threading.Event()
        timeout = session.timeout or TIMEOUT_SECONDS
        trouble = ""  # the last error Codex reported, to explain a failure

        def stop():
            timed_out.set()
            process.kill()

        watchdog = threading.Timer(timeout, stop)
        watchdog.start()
        try:
            process.stdin.write(session.prompt.encode())
            process.stdin.close()
            # Codex writes one JSON event per line: log each, and report progress.
            for line in process.stdout:
                events.write(line)
                events.flush()
                event = progress_event(line)
                if event and event.kind == "error":
                    trouble = event.text
                if event and session.progress:
                    session.progress(event)
            returncode = process.wait()
        finally:
            watchdog.cancel()
    reason = f": {trouble}" if trouble else ""
    if timed_out.is_set():
        raise ProviderError(f"Codex did not finish within {timeout} seconds{reason}")
    if returncode != 0:
        raise ProviderError(f"Codex failed (exit {returncode}){reason}; see {work}")
    try:
        output = json.loads(last_message.read_text())
    except (OSError, json.JSONDecodeError) as error:
        raise ProviderError(f"Codex returned no valid JSON; see {last_message}") from error
    return Result(output=output, provider="Codex", model=session.model or DEFAULT_MODEL)


_SHELL_WRAPPER = re.compile(r"""^/bin/(?:ba|z)?sh -lc (['"])(.*)\1$""", re.DOTALL)


def progress_event(line: bytes) -> Event | None:
    """A Codex JSON event, as a provider-neutral progress event."""
    try:
        data = json.loads(line)
    except (json.JSONDecodeError, UnicodeDecodeError):
        return None
    if data.get("type") == "error":
        return Event("error", data.get("message") or "unknown error")
    if data.get("type") == "turn.failed":
        return Event("error", (data.get("error") or {}).get("message") or "the turn failed")
    item = data.get("item") or {}
    kind = item.get("type")
    if data.get("type") == "item.completed" and kind == "agent_message":
        return Event("message", item.get("text", "").strip())
    if kind == "command_execution":
        text = item.get("command", "")
        if m := _SHELL_WRAPPER.match(text):
            text = m.group(2)
        if data.get("type") == "item.started":
            return Event("command", text)
        if data.get("type") == "item.completed":
            return Event("command_done", text, item.get("exit_code"))
    return None
