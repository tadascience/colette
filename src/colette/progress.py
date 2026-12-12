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
from colette.terminal import SPINNER, Style


class Progress:
    def __init__(self, stream=None):
        self.stream = stream or sys.stderr
        self.tty = self.stream.isatty()
        self.style = Style(self.stream)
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
        elif event.kind == "error":
            self.detail(event.text)

    def _line(self) -> str:
        seconds = int(time.monotonic() - self._start)
        with self._lock:
            detail = f" · {self._detail}" if self._detail else ""
        frame = SPINNER[int(time.monotonic() * 10) % len(SPINNER)]
        plain = f"  {frame} {self._label} {seconds}s{detail}"
        width = shutil.get_terminal_size((100, 20)).columns - 1
        plain = plain[:width].ljust(width)
        if not self.style.enabled:
            return plain
        # colour the frame and the label, dim the rest: the parts keep their lengths
        head = f"  {frame} {self._label}"
        return f"  {self.style(frame, 'pink')} {self.style(self._label, 'bold')}{self.style(plain[len(head):], 'dim')}"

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
                    stop.wait(0.1)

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
            if self.tty:
                clear = "\r" + " " * (shutil.get_terminal_size((100, 20)).columns - 1) + "\r"
                tick = self.style("✓", "bold", "green") if ok else self.style("✗", "bold", "red")
                print(f"{clear}  {tick} {label} {self.style(f'({took:.1f}s)', 'dim')}", file=self.stream, flush=True)
            else:
                print(f"{label}: {'done' if ok else 'failed'} ({took:.1f}s)", file=self.stream, flush=True)


def with_events(provider, progress: Progress):
    """A provider whose sessions report what they do to the progress display."""

    def run(session):
        session.progress = progress.on_event
        return provider(session)

    return run


Note = Callable[[str], None]
