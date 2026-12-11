import io

import pytest

from colette.progress import Progress, with_events
from colette.providers import Event, Session


class Tty(io.StringIO):
    def isatty(self):
        return True


def test_plain_output_when_not_a_terminal():
    out = io.StringIO()
    with Progress(out).step("Fetching") as p:
        p.detail("ignored in a log")
    lines = out.getvalue().splitlines()
    assert lines[0] == "Fetching..." and lines[1].startswith("Fetching: done (") and "\r" not in out.getvalue()


def test_a_terminal_shows_a_status_line_with_the_detail():
    out = Tty()
    with Progress(out).step("Drafting") as p:
        p.detail("searching is:pr\nmerged")
        import time

        time.sleep(0.7)
    text = out.getvalue()
    assert "\r" in text and "Drafting 0s · searching is:pr merged" in text and "Drafting: done" in text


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


def test_sessions_report_to_the_display():
    seen = []
    provider = with_events(lambda session: seen.append(session.progress) or "result", Progress(io.StringIO()))
    session = Session(run_dir=None, prompt="", schema={}, writable=False, effort="medium")
    assert provider(session) == "result" and callable(seen[0])
