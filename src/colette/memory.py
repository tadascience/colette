"""The editorial memory: what past interviews and the journal hold.

The memory is private and lives outside this repository (`colette.toml`:
`[memory] path`). The journal is public. Both are only read here, apart
from `save_record`, which writes one new file and commits nothing: a
person reviews what Colette wrote before it is kept.
"""

import re
from datetime import date
from pathlib import Path


def previous_interviews(memory: Path | None, before: date, limit: int = 3) -> list[tuple[str, str]]:
    """The latest interview records before a date, oldest first: (name, text)."""
    if memory is None or not (memory / "interviews").is_dir():
        return []
    found = sorted(p for p in (memory / "interviews").glob("*.md") if re.match(r"\d{4}-\d{2}-\d{2}", p.name) and p.name[:10] < before.isoformat())
    return [(p.name, p.read_text()) for p in found[-limit:]]


def recent_journal(journal: Path | None, before: date, limit: int = 2) -> list[tuple[str, str]]:
    """The latest daily journal entries before a date, oldest first: (name, text)."""
    if journal is None or not journal.is_dir():
        return []
    found = sorted(p for p in journal.glob("*/*/????-??-??.md") if p.stem < before.isoformat())
    return [(p.name, p.read_text()) for p in found[-limit:]]


def save_record(memory: Path, day: date, kind: str, text: str) -> Path:
    """Write an interview record as a new file; never overwrite one."""
    folder = memory / "interviews"
    folder.mkdir(parents=True, exist_ok=True)
    path, n = folder / f"{day.isoformat()}-{kind}.md", 1
    while path.exists():
        n += 1
        path = folder / f"{day.isoformat()}-{kind}-{n}.md"
    path.write_text(text)
    return path
