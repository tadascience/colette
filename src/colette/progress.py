"""Show that something is happening.

Gathering evidence and running a model session take seconds to minutes,
and print nothing meanwhile. On a terminal, a running step shows a status
line updated in place: the step, the time elapsed and what it is doing
now. When the output is not a terminal (a log, a pipe), each step prints
two plain lines instead, without carriage returns.
"""

import shutil
import sys
import threading
import time
from collections.abc import Callable
from contextlib import contextmanager

from colette.providers import Event


class Progress:
    def __init__(self, stream=None):
        self.stream = stream or sys.stderr
        self.tty = self.stream.isatty()
        self._label = ""
        self._detail = ""
        self._start = 0.0
        self._lock = threading.Lock()

    def detail(self, text: str) -> None:
        """What the running step is doing now."""
        with self._lock:
            self._detail = " ".join(text.split())

    def on_event(self, event: Event) -> None:
        """Report what a model session does, as it runs (see colette.providers.Event)."""
        if event.kind == "command":
            self.detail(f"running {event.text}")
        elif event.kind == "message":
            self.detail("writing the answer")

    def _line(self) -> str:
        seconds = int(time.monotonic() - self._start)
        with self._lock:
            detail = f" · {self._detail}" if self._detail else ""
        line = f"  {self._label} {seconds}s{detail}"
        width = shutil.get_terminal_size((100, 20)).columns - 1
        return line[:width].ljust(width)

    @contextmanager
    def step(self, label: str):
        """Run a step: show it while it runs, and its duration when it is done."""
        self._label, self._detail, self._start = label, "", time.monotonic()
        stop = threading.Event()
        ticker = None
        if self.tty:

            def tick():
                while not stop.is_set():
                    print(self._line(), end="\r", file=self.stream, flush=True)
                    stop.wait(0.5)

            ticker = threading.Thread(target=tick, daemon=True)
            ticker.start()
        else:
            print(f"{label}...", file=self.stream, flush=True)
        ok = False
        try:
            yield self
            ok = True
        finally:
            stop.set()
            if ticker:
                ticker.join()
            took = time.monotonic() - self._start
            mark = "done" if ok else "failed"
            clear = "\r" + " " * (shutil.get_terminal_size((100, 20)).columns - 1) + "\r" if self.tty else ""
            print(f"{clear}{label}: {mark} ({took:.1f}s)", file=self.stream, flush=True)


def with_events(provider, progress: Progress):
    """A provider whose sessions report what they do to the progress display."""

    def run(session):
        session.progress = progress.on_event
        return provider(session)

    return run


Note = Callable[[str], None]
