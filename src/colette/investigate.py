"""Investigate: gather the evidence of a day, without a model.

This is the mechanical half of reconstructing a day. It lists what the
author opened, merged and closed, and their commits, on the author's
calendar, as dated, sourced evidence. Interpreting it, finding the
relationships and asking the questions that remain is what Colette does
with the result.

Only public repositories are read, even when a wildcard in the sources
would match a private one.

Counting follows the journal's rules (see the journal's `AGENTS.md`):
an issue closure counts only when the author closed it, and others'
closures are listed apart.
"""

from collections.abc import Callable
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass, field
from datetime import date
from zoneinfo import ZoneInfo

from colette import github, rene
from colette.config import Config
from colette.github import Commit, GhRunner, Item
from colette.rene import ReneEvidence


# How many "who closed it" requests run at once: GitHub limits bursts, so a few only.
CLOSER_LOOKUPS = 6


@dataclass
class Evidence:
    day: date
    author: str
    timezone: str
    prs_opened: list[Item] = field(default_factory=list)
    prs_merged: list[Item] = field(default_factory=list)
    prs_closed_unmerged: list[Item] = field(default_factory=list)
    issues_opened: list[Item] = field(default_factory=list)
    issues_closed: list[Item] = field(default_factory=list)  # closed by the author
    issues_closed_by_others: list[tuple[Item, str | None]] = field(default_factory=list)
    commits: list[Commit] = field(default_factory=list)  # without merge commits
    rene: ReneEvidence | None = None  # None: René's log is not a source for this assignment


def gather(
    config: Config,
    day: date,
    gh: GhRunner = github.run_gh,
    note: Callable[[str], None] = lambda text: None,
    rene_run: rene.ReneRunner = rene.run_rene,
) -> Evidence:
    window = github.search_range(day, config.zone())
    who = f"author:{config.author}"
    public: dict[str, bool] = {}

    def covered(repo: str) -> bool:
        """In the sources, and public: the logged-in account may see private repositories."""
        if not config.covers(repo):
            return False
        if repo not in public:
            note(f"checking that {repo} is public")
            public[repo] = github.is_public(repo, gh)
        return public[repo]

    def items(extra: str) -> list[Item]:
        note("searching " + extra.split(" created:")[0].split(" merged:")[0].split(" closed:")[0])
        found = github.search_items(f"{who} {extra}", gh)
        return sorted((i for i in found if covered(i.repo)), key=lambda i: (i.repo, i.number))

    evidence = Evidence(day, config.author, config.timezone)
    evidence.prs_opened = items(f"is:pr created:{window}")
    evidence.prs_merged = items(f"is:pr is:merged merged:{window}")
    evidence.prs_closed_unmerged = items(f"is:pr is:closed is:unmerged closed:{window}")
    evidence.issues_opened = items(f"is:issue created:{window}")
    closed = items(f"is:issue is:closed closed:{window}")

    def closer_of(issue: Item) -> str | None:
        note(f"who closed {issue.ref}")
        return github.closed_by(issue.repo, issue.number, gh)

    # One request per issue, independent of each other: a few at a time, results in order.
    with ThreadPoolExecutor(max_workers=CLOSER_LOOKUPS) as pool:
        closers = list(pool.map(closer_of, closed))
    for issue, closer in zip(closed, closers):
        if closer == config.author:
            evidence.issues_closed.append(issue)
        else:
            evidence.issues_closed_by_others.append((issue, closer))

    note("searching commits")
    commits = github.search_commits(f"{who} author-date:{window}", gh)
    evidence.commits = sorted(
        (c for c in commits if not c.is_merge and covered(c.repo)),
        key=lambda c: c.authored_at,
    )
    if config.rene_log:
        note("reading René's log")
        evidence.rene = rene.gather(config, day, lambda repo: github.is_public(repo, gh), rene_run)
    return evidence


def by_repo(e: Evidence) -> list[tuple[str, list[int]]]:
    """Counts per repository: PRs opened, merged, closed unmerged, issues opened, closed by the author, commits.

    The journal states these per repository. They are computed here, once, so that nobody (a model
    included) has to count them again.
    """
    columns = [e.prs_opened, e.prs_merged, e.prs_closed_unmerged, e.issues_opened, e.issues_closed, e.commits]
    repos = sorted({x.repo for column in columns for x in column})
    return [(repo, [sum(x.repo == repo for x in column) for column in columns]) for repo in repos]


def _link(item: Item) -> str:
    return f"[{item.ref}]({item.url}) {item.title}"


def render(evidence: Evidence) -> str:
    """The evidence as Markdown, grouped by repository, with counts first."""
    e = evidence
    zone = ZoneInfo(e.timezone)
    lines = [
        f"# Evidence for {e.day.isoformat()}",
        "",
        f"Activity of @{e.author} on GitHub, on the calendar of {e.timezone}. "
        "Gathered mechanically; not interpreted.",
        "",
        "| Pull requests opened | merged | closed unmerged | Issues opened | closed by the author | Commits |",
        "| ---: | ---: | ---: | ---: | ---: | ---: |",
        f"| {len(e.prs_opened)} | {len(e.prs_merged)} | {len(e.prs_closed_unmerged)} "
        f"| {len(e.issues_opened)} | {len(e.issues_closed)} | {len(e.commits)} |",
        "",
    ]
    lines += [
        "## By repository\n",
        "| Repository | PRs opened | merged | closed unmerged | issues opened | closed by the author | commits |",
        "| --- | ---: | ---: | ---: | ---: | ---: | ---: |",
    ]
    lines += [f"| {repo} | " + " | ".join(map(str, counts)) + " |" for repo, counts in by_repo(e)]
    lines.append("")
    sections = [
        ("Pull requests opened", e.prs_opened),
        ("Pull requests merged", e.prs_merged),
        ("Pull requests closed without merging", e.prs_closed_unmerged),
        ("Issues opened", e.issues_opened),
        ("Issues closed by the author", e.issues_closed),
    ]
    for title, items in sections:
        lines.append(f"## {title}\n")
        lines += [f"- {_link(i)}" for i in items] or ["(none)"]
        lines.append("")
    lines.append("## Issues closed by someone else (not counted)\n")
    lines += [f"- {_link(i)} (closed by @{who or 'unknown'})" for i, who in e.issues_closed_by_others] or ["(none)"]
    lines += ["", "## Commits (without merge commits)\n"]
    lines += [f"- {c.authored_at.astimezone(zone).strftime('%H:%M')} {c.repo} [{c.sha[:7]}]({c.url}) {c.message}" for c in e.commits] or ["(none)"]
    lines.append("")
    if e.rene is not None:
        lines += rene.render(e.rene)
    return "\n".join(lines)
