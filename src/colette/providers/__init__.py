"""Providers run a model session. Colette depends on none of them.

A provider takes a prepared run directory and Colette's instructions, runs
one fresh, isolated session in it, and returns the session's JSON
output. Validation, rendering and publication stay in the tool.
"""

from collections.abc import Callable
from dataclasses import dataclass
from pathlib import Path


@dataclass
class Event:
    """What a session is doing, as it runs: for progress, not for the result."""

    # "message" (the model's narration), "command" (started), "command_done", or
    # "error" (the provider is in trouble: it may recover, for example by reconnecting)
    kind: str
    text: str
    exit_code: int | None = None


@dataclass
class Session:
    """What a provider needs to run one session."""

    run_dir: Path  # the session's working directory
    prompt: str
    schema: dict
    writable: bool  # the session may write in the run directory
    effort: str  # "medium" or "high"
    model: str | None = None  # None: the provider's default
    name: str = "session"  # names the session's log directory: provider/<name>/
    progress: Callable[[Event], None] | None = None  # told what the session does, as it runs
    provider_home: Path | None = None  # the provider's configuration directory for Colette
    timeout: int | None = None  # seconds before the session is stopped; None: the provider's default


@dataclass
class Result:
    output: object  # the JSON the session returned
    provider: str
    model: str | None


# Runs a session; raises ProviderError on failure.
Provider = Callable[[Session], Result]


class ProviderError(RuntimeError):
    pass


# Who to credit in a commit that a session drafted: the provider, not Colette.
TRAILERS = {"Codex": "Codex <noreply@openai.com>"}


def get(name: str) -> Provider:
    if name == "codex":
        from colette.providers import codex

        return codex.run
    raise ProviderError(f"unknown provider: {name}")
