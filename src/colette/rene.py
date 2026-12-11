"""René's reviews as evidence: what GitHub does not show.

René, the reviewer, keeps a log of his runs on this machine and prints it with
`rene log --json`. From it Colette learns which AI agents and models worked on a
pull request, with which method and who chose it, which are things the
pull request itself does not say.

Only the **public tier** is read here, and only through fixed, structured
fields: the repository and number, the method, who chose it, the agents and
models, and the URLs of what René published. Never a free-text field (focus,
outcome, findings, reasons), because those can quote what René read in other
people's pull requests, and because they describe reviews that were not published.
Unpublished reviews, assessments made before running code and suggestions that
were not posted are private: nothing of them is read into the evidence.

Everything is dropped unless the repository is in the assignment's sources and
public, as for the rest of the evidence. We call `rene log` and nothing else of
René's: never `rene review` or `rene publish`.
"""

import json
import re
from collections.abc import Callable
from dataclasses import dataclass, field
from datetime import date, datetime, timedelta

from colette import shell
from colette.config import Config

SUPPORTED_VERSION = 1
METHODS = {"casual", "deep", "ecosystem"}
CHOSEN_BY = {"requested", "reviewer"}
KINDS = {"review", "comment", "issue", "issue comment"}
GITHUB_URL = re.compile(r"^https://github\.com/([\w.-]+/[\w.-]+)/(?:pull|issues)/\d+(?:#[\w-]+)?$")

ReneRunner = Callable[[list[str]], str]


def run_rene(args: list[str]) -> str:
    return shell.run_text(["rene", *args])


@dataclass
class Review:
    """A review René published on a pull request of the author's, as far as the public record goes."""

    repo: str
    number: int
    url: str
    method: str | None  # casual, deep, ecosystem
    chosen_by: str | None  # requested (by the person asking) or reviewer (René chose)
    agents: list[str] = field(default_factory=list)  # "Claude Code claude-sonnet-5-5"
    published: list[tuple[str, str]] = field(default_factory=list)  # (kind, url) of what is public


@dataclass
class ReneEvidence:
    reviews: list[Review] = field(default_factory=list)
    note: str = ""  # why there is nothing, when René's log could not be read


def _repo_of(url: str) -> str | None:
    found = GITHUB_URL.match(url or "")
    return found.group(1) if found else None


def _agent(contributor: dict) -> str | None:
    parts = [str(contributor.get(key) or "").strip() for key in ("provider", "model")]
    parts = [p for p in parts if p]
    if not parts or any(len(p) > 60 or not p.isprintable() for p in parts):
        return None  # a contributor with an odd part is dropped whole, not half shown
    return " ".join(parts)


def gather(
    config: Config,
    day: date,
    is_public: Callable[[str], bool],
    run: ReneRunner = run_rene,
) -> ReneEvidence:
    """The reviews René published on the author's pull requests on `day`, in the author's calendar."""
    zone = config.zone()
    since = (day - timedelta(days=1)).isoformat()  # `--since` takes a date: cut the local day below
    try:
        data = json.loads(run(["log", "--json", "--since", since]))
    except FileNotFoundError:
        return ReneEvidence(note="René is not installed on this machine")
    except (shell.CommandError, json.JSONDecodeError) as error:
        return ReneEvidence(note=f"René's log could not be read ({str(error).splitlines()[0][:120]})")
    if not isinstance(data, dict) or data.get("version") != SUPPORTED_VERSION:
        return ReneEvidence(note=f"René's log has format version {data.get('version') if isinstance(data, dict) else '?'}, not {SUPPORTED_VERSION}")

    visible: dict[str, bool] = {}

    def usable(repo: str | None) -> bool:
        if repo is None or not config.covers(repo):
            return False
        if repo not in visible:
            visible[repo] = is_public(repo)
        return visible[repo]

    found: dict[tuple[str, int], Review] = {}
    for run_ in data.get("runs", []):
        try:
            started = datetime.fromisoformat(run_["started_at"]).astimezone(zone)
            repo, number = run_["repository"], int(run_["number"])
            mine = str(run_.get("author", "")).lower() == config.author.lower()
        except (KeyError, TypeError, ValueError):
            continue
        public = [
            (item["kind"], item["url"])
            for item in run_.get("published") or []
            if isinstance(item, dict) and item.get("kind") in KINDS and usable(_repo_of(item.get("url")))
        ]
        if started.date() != day or not mine or not public or not usable(repo):
            continue
        review = found.setdefault(
            (repo, number),
            Review(repo, number, str(run_.get("pull_request") or ""), None, None),
        )
        # The latest published run gives the method; agents and what is public accumulate.
        review.method = run_.get("method") if run_.get("method") in METHODS else review.method
        review.chosen_by = run_.get("method_chosen_by") if run_.get("method_chosen_by") in CHOSEN_BY else review.chosen_by
        for contributor in run_.get("contributors") or []:
            agent = _agent(contributor) if isinstance(contributor, dict) else None
            if agent and agent not in review.agents:
                review.agents.append(agent)
        review.published += [p for p in public if p not in review.published]
    return ReneEvidence(reviews=sorted(found.values(), key=lambda r: (r.repo, r.number)))


def render(evidence: ReneEvidence) -> list[str]:
    """Markdown lines for the evidence document."""
    lines = ["## Reviews by René, published (who did the reviewing: not shown on GitHub)\n"]
    if evidence.note:
        return lines + [f"(not available: {evidence.note})", ""]
    for review in evidence.reviews:
        how = review.method or "method not recorded"
        who = {"requested": "requested", "reviewer": "chosen by René"}.get(review.chosen_by or "", "")
        agents = ", ".join(review.agents) or "agents not recorded"
        links = ", ".join(f"[{kind}]({url})" for kind, url in review.published)
        lines.append(f"- {review.repo}#{review.number}: {how}{f' ({who})' if who else ''}; {agents}; {links}")
    return lines + (["" ] if evidence.reviews else ["(none)", ""])
