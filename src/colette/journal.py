"""Journal: draft a day's entry, and propose it as a pull request.

The journal is public. An entry is built from public evidence and from
the interview passages the interviewee marked `public`: nothing else
reaches this module, so nothing else can reach the journal.

Whether Colette may open the pull request is the assignment's decision
(`[journal] pull_request`). She never merges, and she never marks a page
as edited by a person.
"""

import re
import shutil
import tempfile
from collections.abc import Callable
from contextlib import contextmanager
from dataclasses import dataclass
from datetime import date
from pathlib import Path

from colette import git, memory, shell
from colette.config import Config
from colette.persona import Persona
from colette.providers import TRAILERS, Provider, Result, Session

ENTRY_SCHEMA = {
    "type": "object",
    "properties": {"entry": {"type": "string"}, "summary": {"type": "string"}},
    "required": ["entry", "summary"],
    "additionalProperties": False,
}

GhRunner = Callable[[list[str], Path | None], str]


def entry_path(journal: Path, day: date) -> Path:
    return journal / f"{day:%Y}" / f"{day:%m}" / f"{day.isoformat()}.md"


def prompt(
    persona: Persona, config: Config, day: date, conventions: str, evidence: str, passages: list[dict], current: str | None,
    model_entry: tuple[str, str] | None = None,
) -> str:
    """Instructions for drafting the day's entry."""
    parts = [
        f"# You are Colette\n\nYou are Colette, technical editor and chronicler of {config.organisation}, "
        f"drafting the journal entry for {day.isoformat()}. Your principles and the chronicle method follow, "
        f"from {config.persona} at commit {persona.sha}.\n"
    ]
    for relative in ("README.md", "principles.md", "methods/chronicle.md"):
        parts.append(f"<!-- {config.persona}: {config.persona_dir}/{relative} -->\n\n{persona.read(relative)}\n")
    parts.append(f"# The journal's own conventions (they govern the entry)\n\n{conventions.strip()}\n")
    if model_entry:
        name, text = model_entry
        parts.append(f"# A previous entry, as the model for headings and level of detail ({name})\n\n```markdown\n{text.strip()}\n```\n")
    parts.append(f"# Evidence of {day.isoformat()} (public, gathered mechanically)\n\n{evidence.strip()}\n")
    if passages:
        shown = "\n\n".join(f"Question: {p['question']}\nAnswer (public, in {config.interviewee}'s words):\n> {p['answer']}" for p in passages)
        parts.append(f"# Interview passages cleared for the journal\n\n{shown}\n")
    else:
        parts.append("# Interview passages cleared for the journal\n\n(none: write no reflection of the author's.)\n")
    parts.append(
        "# Current entry\n\n" + (f"```markdown\n{current.strip()}\n```\n" if current else "(none: this entry does not exist yet.)\n")
    )
    parts.append(
        "# Your task\n\n"
        "Write the complete entry as the journal's conventions require, from the evidence.\n\n"
        "- **You write the day's summary** (`## summary`): what the day was about and why it matters, without a "
        "subject, from the evidence and the cleared passages, as the chronicle method says.\n"
        "- If an entry exists you may revise and reorganise it so that it is accurate and clear. But "
        f"every paragraph in the first person is {config.interviewee}'s own words: keep each one verbatim, and where it is: in the "
        "summary section, after your summary, with no heading of its own (a heading above their reflections was "
        "removed by hand). A check refuses the draft otherwise.\n"
        "- Numbers come from the evidence's per-repository table. Do not count again.\n"
        "- Use only the evidence and the cleared passages above. Add no fact, link, number or reflection that is "
        "not in them. Link every issue and pull request as the conventions say.\n"
        f"- The author's cleared words go in as they said them, verbatim, in the first person, attributed as the "
        f"conventions say. Do not reword them, and do not write any reflection of {config.interviewee}'s that is not among them.\n"
        "- Name other people by their GitHub login exactly as the evidence gives it. Never turn a login into a "
        "real name.\n"
        "- Follow the status line rules exactly: a new entry ends with a `*Draft by ...*` line naming Colette "
        "and the sources; a page a person edited keeps `edited by`, keeps every name already in "
        "`since revised by ...`, and adds Colette (for example `since revised by Claude and Colette`).\n"
        "- Reply with JSON: `entry` (the whole page) and `summary` (one sentence saying what you added or changed).\n"
    )
    return "\n".join(parts)


def _normal(text: str) -> str:
    return re.sub(r"\s+", " ", text).strip()


def first_person_paragraphs(text: str) -> list[str]:
    """Paragraphs written in the first person: the author's own reflections, which stay in their words.

    The journal's rule is that reflections are first person and are not reworded. A paragraph with
    "I", "I'm", "I've", "my" or "me" counts as one, quotations from interviews aside.
    """
    found = []
    for paragraph in re.split(r"\n\s*\n", text):
        if paragraph.lstrip().startswith((">", "#", "|", "*", "-")):
            continue
        if re.search(r"\b(I|I'm|I've|I'll|my|me)\b", paragraph):
            found.append(paragraph)
    return found


def headings_above_reflections(old: str | None, new: str) -> list[str]:
    """New headings placed directly above first-person paragraphs: the author's words go without one."""
    blocks = [b.strip() for b in re.split(r"\n\s*\n", new)]
    known = set(old.splitlines()) if old else set()
    first_person = set(first_person_paragraphs(new))
    return [
        blocks[i - 1]
        for i, block in enumerate(blocks)
        if i and blocks[i - 1].startswith("#") and "\n" not in blocks[i - 1] and blocks[i - 1] not in known
        and any(block == p.strip() for p in first_person)
    ]


def problems(old: str | None, new: str) -> list[str]:
    """What is wrong with a drafted entry, mechanically. Empty means it may be proposed."""
    found = []
    first = new.strip().splitlines()[0] if new.strip() else ""
    if not re.fullmatch(r"# \d{1,2} [A-Z][a-z]+ \d{4}", first):
        found.append(f"the title is not in the journal's form, '# 11 December 2026': {first!r}")
    last = new.strip().splitlines()[-1] if new.strip() else ""
    if not (last.startswith("*Draft by") or last.startswith("*Drafted by") or last.startswith("*Edited by")):
        found.append("the page does not end with a status line")
    if old and "dited by" in old.strip().splitlines()[-1]:
        if "dited by" not in last:
            found.append("the person's 'edited by' was removed from the status line")
        if "since revised by" not in last:
            found.append("the status line of an edited page must say 'since revised by'")
    for heading in headings_above_reflections(old, new):
        found.append(f"a heading was added above the author's own words ({heading!r}): they go in the summary section without one")
    revised = re.search(r"since revised by ([^*]*?)\.?\*?$", old.strip().splitlines()[-1]) if old else None
    if revised and revised.group(1) not in last:
        found.append(f"the status line lost an earlier credit: {revised.group(1)!r}")
    if old and "dited by" not in old.strip().splitlines()[-1] and "dited by" in last:
        found.append("the page was marked as edited by a person, who did not say so")
    if old:
        # Colette may revise a page, but the author's own words are not hers to change.
        kept = _normal(new)
        for paragraph in first_person_paragraphs(old):
            if _normal(paragraph) not in kept:
                found.append(f"the author's own words were changed or removed: {paragraph.strip()[:80]!r}")
    # A reference such as owner/repo#12 outside a Markdown link: GitHub does not link it in a file.
    bare = re.sub(r"\[[^\]]*\]\([^)]*\)", "", new)
    for m in re.finditer(r"(?<![\w/\[])[\w.-]+/[\w.-]+#\d+", bare):
        found.append(f"unlinked reference {m.group(0)}")
    return found


@dataclass
class Proposal:
    path: Path  # the entry in the journal's repository
    text: str
    summary: str
    problems: list[str]
    result: Result


def draft(
    config: Config, persona: Persona, day: date, evidence: str, passages: list[dict], provider: Provider, run_dir: Path, model: str | None = None
) -> Proposal:
    """Ask the model for the day's entry, and check it."""
    journal = config.journal
    if journal is None or not journal.is_dir():
        raise shell.CommandError("colette.toml: [journal] path must be a checkout of the journal")
    conventions = "\n\n".join((journal / name).read_text() for name in ("AGENTS.md", "README.md") if (journal / name).exists())
    path = entry_path(journal, day)
    current = path.read_text() if path.exists() else None
    earlier = memory.recent_journal(journal, day, 1)
    text_prompt = prompt(persona, config, day, conventions, evidence, passages, current, earlier[0] if earlier else None)
    (run_dir / "prompt.md").write_text(text_prompt)
    session = Session(
        run_dir=run_dir,
        prompt=text_prompt,
        schema=ENTRY_SCHEMA,
        writable=False,
        effort="medium",
        model=model,
        name="journal-entry",
        provider_home=config.codex_home,
    )
    result = provider(session)
    text = str(result.output["entry"]).strip() + "\n"
    return Proposal(path, text, str(result.output["summary"]).strip(), problems(current, text), result)


def pull_request_body(day: date, proposal: Proposal) -> str:
    """The pull request's text. It is public: it never points at the private editorial memory."""
    return (
        f"Colette's draft of the entry for {day.isoformat()}, from public GitHub activity and the "
        f"interview passages marked public.\n\n{proposal.summary}\n\n"
        "A draft for Romain to edit. The status line says who drafted it."
    )


@contextmanager
def entry_branch(config: Config, day: date, proposal: Proposal, sandbox: Path, name: str, email: str):
    """Commit the entry on a new branch, in a throwaway worktree of the journal checkout.

    Yields (worktree, branch, base). The checkout itself is left as it was found, and the worktree
    is removed afterwards. Nothing is pushed here.
    """
    journal = config.journal
    git.git(["fetch", "--quiet", "origin"], cwd=journal)
    base = git.default_branch(journal)
    branch = f"colette/{day.isoformat()}"
    worktree = Path(tempfile.mkdtemp(prefix=f"journal-{day.isoformat()}-", dir=sandbox))
    try:
        git.git(["worktree", "add", "--quiet", "-B", branch, str(worktree), f"origin/{base}"], cwd=journal)
        target = worktree / proposal.path.relative_to(journal)
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(proposal.text)
        git.git(["add", str(target)], cwd=worktree)
        trailer = TRAILERS.get(proposal.result.provider)
        message = f"Journal entry for {day.isoformat()}: {proposal.summary}\n"
        if trailer:
            message += f"\nCo-authored-by: {trailer}\n"
        git.git(["-c", f"user.name={name}", "-c", f"user.email={email}", "commit", "--quiet", "-m", message], cwd=worktree)
        yield worktree, branch, base
    finally:
        shutil.rmtree(worktree, ignore_errors=True)
        git.git(["worktree", "prune"], cwd=journal)
        try:
            git.git(["branch", "-D", branch], cwd=journal)  # the branch was ours: leave the checkout as found
        except shell.CommandError:
            pass


def open_pull_request(config: Config, day: date, proposal: Proposal, gh: GhRunner, sandbox: Path, name: str, email: str) -> str:
    """Push the branch to the journal's own remote and open the pull request, as the checkout's identity.

    Returns the pull request's URL. For Colette's own account, see `colette.publish`.
    """
    with entry_branch(config, day, proposal, sandbox, name, email) as (worktree, branch, base):
        git.git(["push", "--quiet", "-u", "origin", branch], cwd=worktree)
        args = ["pr", "create", "-R", config.journal_repo, "--base", base, "--head", branch, "--title", f"Journal: {day.isoformat()}", "--body", pull_request_body(day, proposal)]
        return gh(args, worktree).strip().splitlines()[-1]
