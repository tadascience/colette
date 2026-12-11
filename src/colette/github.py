"""Read a person's public activity through the GitHub CLI (`gh`).

Reading uses whatever account `gh` is logged in with. Nothing here
writes to GitHub.
"""

import json
from collections.abc import Callable
from dataclasses import dataclass
from datetime import date, datetime, time, timedelta
from pathlib import Path
from zoneinfo import ZoneInfo

from colette import shell

# Runs a gh command (without the leading "gh") and returns its standard
# output. Tests replace it with a fake.
GhRunner = Callable[[list[str], Path | None], str]


def run_gh(args: list[str], cwd: Path | None = None) -> str:
    return shell.run_text(["gh", *args], cwd=cwd)


def day_window(day: date, zone: ZoneInfo) -> tuple[datetime, datetime]:
    """The local calendar day, as the instants it starts and ends."""
    start = datetime.combine(day, time.min, tzinfo=zone)
    return start, datetime.combine(day + timedelta(days=1), time.min, tzinfo=zone)


def search_range(day: date, zone: ZoneInfo) -> str:
    """The day as a GitHub search range, which accepts offsets: `START..END`."""
    start, end = day_window(day, zone)
    end -= timedelta(seconds=1)
    return f"{start.isoformat()}..{end.isoformat()}"


def parse_time(text: str) -> datetime:
    return datetime.fromisoformat(text.replace("Z", "+00:00"))


@dataclass(frozen=True)
class Item:
    """An issue or pull request."""

    repo: str  # owner/name
    number: int
    title: str
    url: str
    kind: str  # "pr" or "issue"
    author: str
    created_at: datetime
    closed_at: datetime | None
    merged_at: datetime | None

    @property
    def ref(self) -> str:
        return f"{self.repo}#{self.number}"


@dataclass(frozen=True)
class Commit:
    repo: str
    sha: str
    message: str  # first line
    url: str
    authored_at: datetime
    is_merge: bool


def _lines(output: str) -> list[dict]:
    return [json.loads(line) for line in output.splitlines() if line.strip()]


def search_items(query: str, gh: GhRunner = run_gh) -> list[Item]:
    """Issues and pull requests matching a GitHub search query."""
    raw = gh(["api", "--paginate", "-X", "GET", "search/issues", "-f", f"q={query}", "-f", "per_page=100", "--jq", ".items[]"], None)
    items = []
    for row in _lines(raw):
        pr = row.get("pull_request")
        merged = (pr or {}).get("merged_at")
        items.append(
            Item(
                repo=row["repository_url"].removeprefix("https://api.github.com/repos/"),
                number=row["number"],
                title=row["title"],
                url=row["html_url"],
                kind="pr" if pr else "issue",
                author=row["user"]["login"],
                created_at=parse_time(row["created_at"]),
                closed_at=parse_time(row["closed_at"]) if row.get("closed_at") else None,
                merged_at=parse_time(merged) if merged else None,
            )
        )
    return items


def search_commits(query: str, gh: GhRunner = run_gh) -> list[Commit]:
    """Commits matching a GitHub search query."""
    raw = gh(["api", "--paginate", "-X", "GET", "search/commits", "-f", f"q={query}", "-f", "per_page=100", "--jq", ".items[]"], None)
    return [
        Commit(
            repo=row["repository"]["full_name"],
            sha=row["sha"],
            message=row["commit"]["message"].splitlines()[0] if row["commit"]["message"] else "",
            url=row["html_url"],
            authored_at=parse_time(row["commit"]["author"]["date"]),
            is_merge=len(row.get("parents", [])) > 1,
        )
        for row in _lines(raw)
    ]


def closed_by(repo: str, number: int, gh: GhRunner = run_gh) -> str | None:
    """Who last closed an issue, from its events."""
    raw = gh(["api", "--paginate", f"repos/{repo}/issues/{number}/events", "--jq", '.[] | select(.event=="closed") | {actor: .actor.login, commit_id: .commit_id}'], None)
    events = _lines(raw)
    return events[-1]["actor"] if events else None


def is_private(repo: str, gh: GhRunner = run_gh) -> bool:
    """Whether a repository is private. Anything but a clear "true" counts as not private."""
    try:
        return gh(["api", f"repos/{repo}", "--jq", ".private"], None).strip() == "true"
    except Exception:  # noqa: BLE001: failing closed is the point
        return False


def is_public(repo: str, gh: GhRunner = run_gh) -> bool:
    """Whether a repository is public. A wildcard in the sources can match private ones."""
    return gh(["api", f"repos/{repo}", "--jq", ".private"], None).strip() == "false"
