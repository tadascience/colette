import io
import re
import time

import pytest

from colette.progress import Progress, with_events
from colette.providers import Event, Session
from colette.terminal import SPINNER, Style


class Tty(io.StringIO):
    def isatty(self):
        return True


def test_plain_output_when_not_a_terminal():
    out = io.StringIO()
    with Progress(out).step("Fetching") as p:
        p.detail("ignored in a log")
    lines = out.getvalue().splitlines()
    assert lines[0] == "Fetching..." and lines[1].startswith("Fetching: done (") and "\r" not in out.getvalue()


ANSI = re.compile(r"\x1b\[[0-9;]*m")


def test_a_terminal_shows_a_status_line_with_the_detail(monkeypatch):
    monkeypatch.setenv("NO_COLOR", "1")
    out = Tty()
    with Progress(out).step("Drafting") as p:
        p.detail("searching is:pr\nmerged")
        time.sleep(0.4)
    text = out.getvalue()
    assert "\r" in text and "\x1b" not in text  # NO_COLOR: no escapes at all
    assert "Drafting 0s · searching is:pr merged" in text and "✓ Drafting (" in text


def test_colours_and_a_spinner_on_a_terminal(monkeypatch):
    monkeypatch.delenv("NO_COLOR", raising=False)
    out = Tty()
    with Progress(out).step("Drafting"):
        time.sleep(0.3)
    text = out.getvalue()
    assert "\x1b[38;5;211m" in text  # tada pink
    assert any(frame in ANSI.sub("", text) for frame in SPINNER) and "✓ Drafting" in ANSI.sub("", text)


def test_a_log_gets_no_colour_even_when_forced_off(monkeypatch):
    monkeypatch.delenv("FORCE_COLOR", raising=False)
    out = io.StringIO()
    with Progress(out).step("Fetching"):
        pass
    assert "\x1b" not in out.getvalue() and "✓" not in out.getvalue()


def test_style_follows_the_conventions(monkeypatch):
    for variable in ("NO_COLOR", "FORCE_COLOR"):
        monkeypatch.delenv(variable, raising=False)
    plain = Style(io.StringIO())
    assert not plain.enabled and Style(Tty()).enabled
    monkeypatch.setenv("NO_COLOR", "1")
    assert not Style(Tty()).enabled
    monkeypatch.delenv("NO_COLOR")
    monkeypatch.setenv("FORCE_COLOR", "1")
    assert Style(io.StringIO()).enabled
    monkeypatch.delenv("FORCE_COLOR")
    assert plain("x", "bold") == "x" and plain.emoji("✨") == "" and Style(Tty()).emoji("✨") == "✨ "


def test_a_failed_step_says_so():
    out = io.StringIO()
    with pytest.raises(RuntimeError):
        with Progress(out).step("Fetching"):
            raise RuntimeError("boom")
    assert "Fetching: failed" in out.getvalue()


def test_model_events_become_details():
    progress = Progress(io.StringIO())
    progress.on_event(Event("command", "cat persona/README.md"))
    assert progress._detail == "running cat persona/README.md"
    progress.on_event(Event("message", "{}"))
    assert progress._detail == "writing the answer"
    progress.on_event(Event("error", "Reconnecting... 1/5"))
    assert progress._detail == "Reconnecting... 1/5"


def test_sessions_report_to_the_display():
    seen = []
    provider = with_events(lambda session: seen.append(session.progress) or "result", Progress(io.StringIO()))
    session = Session(run_dir=None, prompt="", schema={}, writable=False, effort="medium")
    assert provider(session) == "result" and callable(seen[0])
