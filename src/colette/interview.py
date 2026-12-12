"""Interview: a conversation, turn by turn, and the record it leaves.

Each of Colette's turns is a fresh, isolated model session that gets her
persona, a private briefing and the transcript so far, and returns her
next message. The transcript is owned here, in plain files, not by a
provider's conversation: another provider can take any turn, and nothing
depends on a session's memory.

The interviewee marks an answer by starting it with `/public`,
`/internal` or `/off`, and ends the interview with `/end`. An unmarked
answer is `internal` (see the persona's interview format).
"""

import json
import re
from collections.abc import Callable
from dataclasses import dataclass
from datetime import date

from colette.config import Config
from colette.persona import Persona
from colette.providers import Provider, ProviderError, Result, Session

KINDS = ("daily", "retrospective", "architectural", "contributor", "article", "exploratory")
MARKS = {"/public": "public", "/internal": "internal", "/off": "off-record"}
MAX_QUESTIONS = 8  # a daily interview is short: stop here whatever happens
TURN_TIMEOUT_SECONDS = 2 * 60  # a turn takes seconds, and someone is waiting for it

TURN_SCHEMA = {
    "type": "object",
    "properties": {"message": {"type": "string"}, "finished": {"type": "boolean"}},
    "required": ["message", "finished"],
    "additionalProperties": False,
}
RECORD_SCHEMA = {
    "type": "object",
    "properties": {"body": {"type": "string"}},
    "required": ["body"],
    "additionalProperties": False,
}


@dataclass
class Turn:
    speaker: str  # "colette" or "interviewee"
    text: str
    mark: str | None = None  # public, internal or off-record, for the interviewee's answers


def parse_answer(raw: str) -> tuple[str, str | None, bool]:
    """An answer typed by the interviewee: its text, its mark, and whether it ends the interview."""
    text = raw.strip()
    if text == "/end":
        return "", None, True
    first, _, rest = text.partition(" ")
    if first in MARKS:
        return rest.strip(), MARKS[first], False
    return text, None, False


def transcript_markdown(turns: list[Turn], name: str, default_mark: str = "internal") -> str:
    lines = []
    for turn in turns:
        if turn.speaker == "colette":
            lines.append(f"**Colette:** {turn.text}\n")
        else:
            mark = f" [{turn.mark}]" if turn.mark else f" [unmarked: {default_mark}]"
            lines.append(f"**{name}**{mark}: {turn.text}\n")
    return "\n".join(lines)


def instructions(persona: Persona, config: Config, day: date, kind: str, focus: str | None) -> str:
    """Who Colette is and the rules of the session: everything but the briefing and the transcript."""
    parts = [
        f"# You are Colette\n\nYou are Colette, technical editor and chronicler of {config.organisation}. "
        f"Your persona, principles and method follow, from {config.persona} at commit {persona.sha}.\n"
    ]
    for relative in ("README.md", "principles.md", "methods/interview.md", "methods/investigate.md", "interview-format.md"):
        parts.append(f"<!-- {config.persona}: {config.persona_dir}/{relative} -->\n\n{persona.read(relative)}\n")
    focus_line = f"\nRequested focus: {focus}\n" if focus else ""
    parts.append(
        f"# This session\n\n"
        f"- Interview: **{kind}**, about the period ending {day.isoformat()} ({config.timezone} calendar).\n"
        f"- Interviewee: {config.interviewee}. Organisation: {config.organisation}.{focus_line}\n"
        "- You are in a live conversation in a terminal. Write plain text, no Markdown headings, "
        "short messages. Ask **one** question at a time. Write in English, unless the interviewee writes "
        "in another language: then follow theirs. Do not guess a language from their name.\n"
        "- A daily interview is 5 to 10 minutes: three to five questions that matter, plus the follow-ups "
        "their answers invite. Never ask what the briefing already answers.\n"
        "- The tool has already shown the interviewee how marking works (`/public`, `/internal`, `/off`, `/end`, "
        f"and that unmarked answers are {config.default_mark}). Do not repeat it: go straight to your first question.\n"
        "- Your last question, asked once, covers three things in one message: whether you missed something, "
        "whether anything should be marked differently or discarded, and whether they want to add something "
        "of their own to the day's journal entry, which you write (what they type goes in as they wrote it, "
        "marked as the default says). When they have answered, close with a short thanks and what happens next, "
        "with `finished` true. The closing message must not ask for or invite anything more: the interview is over.\n"
        "- You cannot browse or run commands. Use only the briefing and what is said. "
        "Do not recite the briefing; use it to ask better questions.\n"
        "- Never invent what the interviewee thinks or intends. When you offer a reading of your own, "
        "say that it is yours and ask them to correct it.\n"
        '- Reply with JSON: `message` (what you say next) and `finished` (true only on your closing message).\n'
    )
    return "\n".join(parts)


def briefing(evidence: str, interviews: list[tuple[str, str]], entries: list[tuple[str, str]]) -> str:
    """What Colette read before the interview. Private: never recite it."""
    parts = ["# Briefing (private)\n", "## Evidence of the day\n", evidence.strip() + "\n"]
    for title, items in (("Previous interviews (editorial memory)", interviews), ("Recent journal entries", entries)):
        parts.append(f"## {title}\n")
        parts += [f"### {name}\n\n{text.strip()}\n" for name, text in items] or ["(none)\n"]
    return "\n".join(parts)


def turn_prompt(base: str, turns: list[Turn], name: str, last: bool, default_mark: str = "internal") -> str:
    done = transcript_markdown(turns, name, default_mark) if turns else "(the interview has not started)\n"
    task = (
        "This is your last turn: close the interview now, with `finished` true."
        if last
        else "Write your next message." if turns else "Open the interview."
    )
    return f"{base}\n\n# Transcript so far\n\n{done}\n# Your turn\n\n{task}\n"


def conduct(
    base: str,
    config: Config,
    run_dir,
    provider: Provider,
    ask: Callable[[], str | None],
    say: Callable[[str], None],
    model: str | None = None,
    retry: Callable[[ProviderError], bool] = lambda error: False,
) -> tuple[list[Turn], list[Result]]:
    """Run the conversation until it finishes, the interviewee ends it, or the limit is reached.

    The transcript is saved after every message, so that a failure or an interruption never loses
    an answer. When a turn fails, `retry` says whether to run it again.
    """
    turns: list[Turn] = []
    results: list[Result] = []
    name = config.interviewee
    for n in range(1, MAX_QUESTIONS + 3):
        last = sum(t.speaker == "colette" for t in turns) >= MAX_QUESTIONS
        session = Session(
            run_dir=run_dir,
            prompt=turn_prompt(base, turns, name, last, config.default_mark),
            schema=TURN_SCHEMA,
            writable=False,
            effort="medium",
            model=model,
            name=f"turn-{n:02d}",
            provider_home=config.codex_home,
            timeout=TURN_TIMEOUT_SECONDS,
        )
        while True:
            try:
                result = provider(session)
                break
            except ProviderError as error:
                if not retry(error):
                    raise
        results.append(result)
        message = str(result.output["message"]).strip()
        turns.append(Turn("colette", message))
        save_transcript(run_dir, turns, name)
        say(message)
        if result.output["finished"] or last:
            break
        raw = ask()
        if raw is None:  # end of input
            break
        text, mark, end = parse_answer(raw)
        if end:
            break
        if not text:
            continue
        turns.append(Turn("interviewee", text, mark))
        save_transcript(run_dir, turns, name)
    return turns, results


WITHHELD = "(given off the record: withheld from the record)"


def withhold_off_record(turns: list[Turn]) -> list[Turn]:
    """The turns as the record writer may see them: off-record answers are replaced.

    The record is the source of later journal drafts, so an off-record answer must not be in it,
    not even as background. Colette used it in the conversation; only the raw transcript, private
    to the run directory, keeps it.
    """
    return [Turn(t.speaker, WITHHELD, t.mark) if t.mark == "off-record" else t for t in turns]


def record_prompt(base: str, turns: list[Turn], name: str, default_mark: str = "internal") -> str:
    return (
        f"{base}\n\n# Transcript\n\n{transcript_markdown(withhold_off_record(turns), name, default_mark)}\n# Your task\n\n"
        "The interview is over. Write the **body** of the interview record, in Markdown, following the "
        "persona's interview format: `## Context`, `## Exchange`, `## Colette's interpretation`, "
        "`## For later`, `## Integrated`. Do not write the YAML header; the tool adds it.\n\n"
        "- In the Exchange, give each question in bold and each answer as a blockquote (`> `), "
        "**verbatim** from the transcript, with its mark. Typos are the interviewee's: keep them. "
        "Condense only if you say so.\n"
        f"- Unmarked answers are `{default_mark}`. An answer marked `/off` has been withheld from this transcript: "
        "write only that an answer was given off the record, under its question, and never guess, paraphrase "
        "or allude to its content anywhere. Do not let it shape Colette's interpretation or 'For later'.\n"
        "- Add no link, name or fact that is not in the briefing or the transcript.\n"
        "- Colette's interpretation is labelled as hers, with what supports it, and never inside the "
        "interviewee's words. If the interviewee corrected one of your readings, say so.\n"
        "- In 'For later', only themes, stories and questions that the transcript supports.\n"
        "- In 'Integrated', write `Nothing yet.` and list which passages are cleared (`public`).\n"
    )


def header(config: Config, day: date, kind: str, persona: Persona, results: list[Result]) -> str:
    models = sorted({f"{r.provider} {r.model}" if r.model else r.provider for r in results})
    return (
        "---\n"
        f"date: {day.isoformat()}\n"
        f"kind: {kind}\n"
        f"interviewee: {config.interviewee}\n"
        "interviewer: Colette\n"
        f"provider: {', '.join(models) or 'unknown'}\n"
        f"persona: {config.persona}@{persona.sha[:12]}\n"
        f"period: {day.isoformat()}\n"
        "---\n\n"
    )


def _normal(text: str) -> str:
    return re.sub(r"\s+", " ", text).strip()


def unverified_quotes(body: str, turns: list[Turn]) -> list[str]:
    """Quoted blocks in the record that are not verbatim in the interviewee's answers.

    Quotations are verbatim (the persona's principle 11): the model writes the record, so the tool
    checks it.
    """
    said = _normal(" \n ".join(t.text for t in turns if t.speaker == "interviewee"))
    blocks, current = [], []
    for line in body.splitlines() + [""]:
        if line.startswith(">"):
            current.append(line.lstrip("> ").rstrip())
        elif current:
            blocks.append(_normal(" ".join(current)))
            current = []
    return [b for b in blocks if b and b not in said]


def write_record(
    base: str,
    config: Config,
    run_dir,
    provider: Provider,
    turns: list[Turn],
    results: list[Result],
    day: date,
    kind: str,
    persona: Persona,
    model: str | None = None,
) -> tuple[str, list[str]]:
    """The interview record, as text, and the quotations that could not be verified."""
    session = Session(
        run_dir=run_dir,
        prompt=record_prompt(base, turns, config.interviewee, config.default_mark),
        schema=RECORD_SCHEMA,
        writable=False,
        effort="medium",
        model=model,
        name="record",
        provider_home=config.codex_home,
    )
    result = provider(session)
    body = str(result.output["body"]).strip() + "\n"
    return header(config, day, kind, persona, results + [result]) + body, unverified_quotes(body, turns)


def public_passages(turns: list[Turn], default_mark: str = "internal") -> list[dict]:
    """The answers that are `public`, marked or by the assignment's default, each with its question."""
    found, question = [], ""
    for turn in turns:
        if turn.speaker == "colette":
            question = turn.text
        elif (turn.mark or default_mark) == "public":
            found.append({"question": question, "answer": turn.text})
    return found


def save_transcript(run_dir, turns: list[Turn], name: str) -> None:
    """Keep the raw conversation in the run directory (private, outside any repository)."""
    (run_dir / "transcript.json").write_text(json.dumps([t.__dict__ for t in turns], indent=2, ensure_ascii=False) + "\n")
    (run_dir / "transcript.md").write_text(transcript_markdown(turns, name))
