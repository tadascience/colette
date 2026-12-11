"""Colours and a little joy for the terminal.

Colours follow the usual conventions: only when the output is a
terminal, never when `NO_COLOR` is set, always when `FORCE_COLOR` is.
Emoji come with colours, so a log or a pipe stays plain text. The palette
is tada.science's pink, with grey for what matters less.
"""

import os
import sys

CODES = {
    "bold": "1",
    "dim": "2",
    "pink": "38;5;211",
    "deep": "38;5;132",
    "green": "32",
    "red": "31",
    "yellow": "33",
    "cyan": "36",
    "underline": "4",
}
SPINNER = "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏"


def colours_wanted(stream=None) -> bool:
    stream = stream or sys.stdout
    if os.environ.get("NO_COLOR"):
        return False
    if os.environ.get("FORCE_COLOR"):
        return True
    return hasattr(stream, "isatty") and stream.isatty()


class Style:
    def __init__(self, stream=None):
        self.enabled = colours_wanted(stream)

    def __call__(self, text: str, *styles: str) -> str:
        """`text` in the given styles, for example style("Done", "bold", "green")."""
        if not self.enabled or not styles or not text:
            return text
        return f"\x1b[{';'.join(CODES[s] for s in styles)}m{text}\x1b[0m"

    def prompt(self, text: str, *styles: str) -> str:
        """A coloured prompt for `input()`, with the escapes marked as zero-width for readline."""
        if not self.enabled:
            return text
        return f"\x01\x1b[{';'.join(CODES[s] for s in styles)}m\x02{text}\x01\x1b[0m\x02"

    def link(self, url: str, text: str | None = None) -> str:
        """A clickable link where the terminal can show one (OSC 8); the plain text elsewhere.

        Terminals that do not know the escape ignore it and show the text.
        """
        text = text or url
        if not self.enabled:
            return text
        return f"\x1b]8;;{url}\x1b\\{self(text, 'underline', 'cyan')}\x1b]8;;\x1b\\"

    def emoji(self, symbol: str) -> str:
        """A symbol and a space, only where colours are: logs and pipes stay plain."""
        return f"{symbol} " if self.enabled else ""

    def name(self) -> str:
        return self("Colette", "bold", "pink")
