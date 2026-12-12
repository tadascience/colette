import json
from datetime import date
from pathlib import Path

import pytest

from colette import config, interview, memory
from colette.interview import Turn
from colette.persona import Persona
from colette.providers import ProviderError, Result


def persona(tmp_path) -> Persona:
    for name in ("README.md", "principles.md", "methods/interview.md", "methods/investigate.md", "interview-format.md"):
        path = tmp_path / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(f"# {name}\n")
    return Persona(tmp_path, "abc1234567890")


class Script:
    """A provider that answers from a list, and remembers the prompts it was given."""

    def __init__(self, outputs):
        self.outputs, self.prompts = list(outputs), []

    def __call__(self, session):
        self.prompts.append(session.prompt)
        return Result(output=self.outputs.pop(0), provider="Fake", model="m1")


def answers(*typed):
    items = list(typed)
    return lambda: items.pop(0) if items else None


def test_parse_answer():
    assert interview.parse_answer("plain") == ("plain", None, False)
    assert interview.parse_answer("/off keep this quiet") == ("keep this quiet", "off-record", False)
    assert interview.parse_answer("/public yes") == ("yes", "public", False)
    assert interview.parse_answer("/end") == ("", None, True)
    assert interview.parse_answer("not /off mid-sentence")[1] is None


def test_the_conversation_follows_the_answers(tmp_path):
    provider = Script(
        [
            {"message": "Why did you switch?", "finished": False},
            {"message": "And the splits?", "finished": False},
            {"message": "Anything to mark? Thanks.", "finished": True},
        ]
    )
    said = []
    turns, results = interview.conduct("BASE", config.load(), tmp_path, provider, answers("/public deliberate", "after the fact"), said.append)
    assert [(t.speaker, t.mark) for t in turns] == [
        ("colette", None), ("interviewee", "public"), ("colette", None), ("interviewee", None), ("colette", None)
    ]
    assert said == ["Why did you switch?", "And the splits?", "Anything to mark? Thanks."]
    # the second turn sees the first answer, with its mark
    assert "[public]: deliberate" in provider.prompts[1]
    assert "BASE" in provider.prompts[0] and "has not started" in provider.prompts[0]
    assert len(results) == 3


def test_end_command_and_end_of_input_stop_the_interview(tmp_path):
    for typed in (("/end",), ()):
        provider = Script([{"message": "q1", "finished": False}])
        turns, _ = interview.conduct("B", config.load(), tmp_path, provider, answers(*typed), lambda t: None)
        assert [t.speaker for t in turns] == ["colette"]


def test_the_interview_is_bounded(tmp_path):
    n = interview.MAX_QUESTIONS
    provider = Script([{"message": f"q{i}", "finished": False} for i in range(n + 1)])
    turns, _ = interview.conduct("B", config.load(), tmp_path, provider, lambda: "an answer", lambda t: None)
    # n questions, then a forced closing message
    assert sum(t.speaker == "colette" for t in turns) == n + 1
    assert "close the interview now" in provider.prompts[-1]


class Flaky(Script):
    """A provider that raises the exceptions in its list."""

    def __call__(self, session):
        if isinstance(self.outputs[0], BaseException):
            raise self.outputs.pop(0)
        return super().__call__(session)


@pytest.mark.parametrize("failure", [ProviderError("429"), KeyboardInterrupt()])
def test_an_interrupted_interview_keeps_the_answers(tmp_path, failure):
    provider = Flaky([{"message": "Why?", "finished": False}, failure])
    with pytest.raises(type(failure)):
        interview.conduct("B", config.load(), tmp_path, provider, answers("because"), lambda t: None)
    saved = json.loads((tmp_path / "transcript.json").read_text())
    assert [t["text"] for t in saved] == ["Why?", "because"]
    assert "because" in (tmp_path / "transcript.md").read_text()


def test_a_failed_turn_can_be_tried_again(tmp_path):
    provider = Flaky([ProviderError("429"), ProviderError("429 again"), {"message": "Thanks.", "finished": True}])
    errors = []
    turns, results = interview.conduct(
        "B", config.load(), tmp_path, provider, answers(), lambda t: None, retry=lambda e: errors.append(str(e)) or True
    )
    assert errors == ["429", "429 again"]
    assert [t.text for t in turns] == ["Thanks."] and len(results) == 1


def test_unverified_quotes():
    turns = [Turn("colette", "Why?"), Turn("interviewee", "it was  deliberate,\nreally", "public")]
    body = "**Why?**\n\n> it was deliberate, really\n\nlater\n\n> it was accidental\n"
    assert interview.unverified_quotes(body, turns) == ["it was accidental"]


def test_instructions_carry_persona_and_rules(tmp_path):
    text = interview.instructions(persona(tmp_path), config.load(), date(2026, 12, 11), "daily", "the splits")
    assert "commit abc1234567890" in text and "# methods/interview.md" in text
    assert "/public" in text and "one** question" in text and "Requested focus: the splits" in text


def test_record_has_a_header_from_the_tool_and_a_body_from_the_model(tmp_path):
    turns = [Turn("colette", "Why?"), Turn("interviewee", "because", None)]
    provider = Script([{"body": "## Context\n\n**Why?**\n\n> because\n"}])
    text, bad = interview.write_record(
        "B", config.load(), tmp_path, provider, turns, [Result({}, "Fake", "m1")], date(2026, 12, 11), "daily", persona(tmp_path)
    )
    assert text.startswith("---\ndate: 2026-12-11\nkind: daily\ninterviewee: alice\n")
    assert "persona: example/team@abc123456789" in text and "provider: Fake m1" in text
    assert bad == []
    assert "off the record" in provider.prompts[0] and "verbatim" in provider.prompts[0]


def test_unmarked_answers_take_the_assignments_default():
    turns = [Turn("colette", "Q?"), Turn("interviewee", "a"), Turn("colette", "R?"), Turn("interviewee", "b", "internal")]
    assert interview.public_passages(turns) == []
    assert interview.public_passages(turns, "public") == [{"question": "Q?", "answer": "a"}]  # /internal still opts out
    assert "[unmarked: public]" in interview.transcript_markdown(turns, "Alice", "public")


def test_the_default_mark_is_in_the_instructions_and_validated(tmp_path):
    public = config.parse(
        '[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n[interview]\ndefault_mark="public"\n'
    )
    assert config.load().default_mark == "internal" and public.default_mark == "public"
    assert "unmarked answers are public" in interview.instructions(persona(tmp_path), public, date(2026, 12, 11), "daily", None)
    with pytest.raises(config.ConfigError, match="default_mark"):
        config.parse('[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n[interview]\ndefault_mark="off-record"\n')


def test_off_record_answers_never_reach_the_record_writer(tmp_path):
    turns = [Turn("colette", "Why?"), Turn("interviewee", "secret reason", "off-record"), Turn("interviewee", "fine", "public")]
    provider = Script([{"body": "## Context\n"}])
    interview.write_record("B", config.load(), tmp_path, provider, turns, [], date(2026, 12, 11), "daily", persona(tmp_path))
    assert "secret reason" not in provider.prompts[0]
    assert interview.WITHHELD in provider.prompts[0] and "fine" in provider.prompts[0]


def test_memory(tmp_path):
    mem, journal = tmp_path / "mem", tmp_path / "journal"
    assert memory.previous_interviews(None, date(2026, 12, 11)) == []
    for d in ("2026-12-09", "2026-12-10", "2026-12-11", "2026-12-12"):
        memory.save_record(mem, date.fromisoformat(d), "daily", d)
    (journal / "2026" / "12").mkdir(parents=True)
    for d in ("2026-12-08", "2026-12-09", "2026-12-10"):
        (journal / "2026" / "12" / f"{d}.md").write_text(d)
    assert [n for n, _ in memory.previous_interviews(mem, date(2026, 12, 11))] == ["2026-12-09-daily.md", "2026-12-10-daily.md"]
    assert [n for n, _ in memory.recent_journal(journal, date(2026, 12, 11))] == ["2026-12-09.md", "2026-12-10.md"]


def test_a_record_is_never_overwritten(tmp_path):
    first = memory.save_record(tmp_path, date(2026, 12, 11), "daily", "one")
    second = memory.save_record(tmp_path, date(2026, 12, 11), "daily", "two")
    assert first.name == "2026-12-11-daily.md" and second.name == "2026-12-11-daily-2.md"
    assert first.read_text() == "one"
