"""The editorial memory: what past interviews and the journal hold.

The memory is private and lives outside this repository (`colette.toml`:
`[memory] path`). The journal is public. Both are only read here, apart
from `save_record`, which writes one new file and commits nothing: a
person reviews what Colette wrote before it is kept.
"""

import json
import re
from datetime import date
from pathlib import Path

from colette import git, github
from colette.shell import CommandError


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


def commit_record(memory: Path, files: list[Path], message: str) -> str:
    """Commit exactly these files in the memory repository. Returns the short SHA. Never pushes.

    Only the named files are committed (`git commit -- paths`), whatever else is staged or modified
    there, and only with the identity the repository is configured with: the human's.
    """
    relative = [str(f.relative_to(memory)) for f in files if f.exists()]
    git.git(["add", "--", *relative], cwd=memory)
    git.git(["commit", "--quiet", "-m", message, "--", *relative], cwd=memory)
    return git.git(["rev-parse", "--short", "HEAD"], cwd=memory)


def remote_repo(memory: Path) -> str | None:
    """`owner/repo` of the memory repository's `origin`, when it is on GitHub."""
    try:
        url = git.git(["remote", "get-url", "origin"], cwd=memory)
    except CommandError:
        return None
    found = re.search(r"github\.com[:/]([^/\s]+/[^/\s]+?)(?:\.git)?/?$", url)
    return found.group(1) if found else None


def push_record(memory: Path, gh=github.run_gh) -> str:
    """Push the memory repository's current branch to `origin`, only if that is a private repository.

    The memory holds interviews that must never become public by accident, so a remote
    that is public, unknown or not on GitHub is refused. It uses the human's own git
    credentials, never Colette's token. Returns `owner/repo`.
    """
    repo = remote_repo(memory)
    if repo is None:
        raise CommandError("the memory repository's origin is not a GitHub repository: not pushing")
    if not github.is_private(repo, gh):
        raise CommandError(f"{repo} is not confirmed private: not pushing the editorial memory")
    git.git(["push", "--quiet", "origin", "HEAD"], cwd=memory)
    return repo


def public_sidecar(record: Path) -> Path:
    return record.with_name(record.stem + ".public.json")


def save_public_passages(record: Path, passages: list[dict]) -> Path:
    """Keep the answers marked `public` next to the record.

    This is the only part of an interview that may leave the editorial memory, and only through a
    pull request. It is built from the marks typed during the interview, not from the model's
    record: the model never decides what is public. Edit this file to clear or withdraw a passage.
    """
    path = public_sidecar(record)
    path.write_text(json.dumps(passages, indent=2, ensure_ascii=False) + "\n")
    return path


def latest_public_passages(memory: Path | None, day: date) -> list[dict]:
    """The `public` passages of the day's interviews, oldest first.

    Older files also hold the questions, which may repeat something private: they are left out.
    """
    if memory is None or not (memory / "interviews").is_dir():
        return []
    passages = []
    for path in sorted((memory / "interviews").glob(f"{day.isoformat()}-*.public.json")):
        passages += [{"answer": p["answer"]} for p in json.loads(path.read_text())]
    return passages


def save_day_note(memory: Path, day: date, text: str) -> Path:
    """Write the private day note, replacing the one of the same day: it is derived, and git keeps the earlier ones."""
    folder = memory / "days"
    folder.mkdir(parents=True, exist_ok=True)
    path = folder / f"{day.isoformat()}-rene.md"
    path.write_text(text)
    return path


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
