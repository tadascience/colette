import subprocess
from datetime import date

import pytest

from colette import config, memory

BASE = '[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n'


def git(path, *args):
    return subprocess.run(["git", *args], cwd=path, check=True, capture_output=True, text=True).stdout.strip()


def repository(tmp_path):
    path = tmp_path / "editorial"
    path.mkdir()
    git(path, "init", "-q", "-b", "main")
    git(path, "config", "user.name", "Human")
    git(path, "config", "user.email", "human@example.org")
    return path


def test_only_the_record_and_its_sidecar_are_committed(tmp_path):
    path = repository(tmp_path)
    record = memory.save_record(path, date(2026, 12, 10), "retrospective", "# Record\n")
    memory.save_public_passages(record, [{"question": "Q?", "answer": "a"}])
    (path / "notes.md").write_text("unrelated work in progress\n")
    git(path, "add", "notes.md")  # staged by the human: must not be swept in

    sha = memory.commit_record(path, [record, memory.public_sidecar(record)], "Interview\n\nCo-authored-by: Codex <noreply@openai.com>\n")

    assert git(path, "rev-parse", "--short", "HEAD") == sha
    assert sorted(git(path, "show", "--name-only", "--format=", "HEAD").split("\n")) == [
        "interviews/2026-12-10-retrospective.md",
        "interviews/2026-12-10-retrospective.public.json",
    ]
    assert "notes.md" in git(path, "status", "--short")  # still staged, not committed
    assert git(path, "log", "-1", "--format=%an") == "Human"  # the human's identity


def test_a_record_without_a_sidecar_is_committed_alone(tmp_path):
    path = repository(tmp_path)
    record = memory.save_record(path, date(2026, 12, 10), "daily", "# Record\n")
    memory.commit_record(path, [record, memory.public_sidecar(record)], "Interview")
    assert git(path, "show", "--name-only", "--format=", "HEAD") == "interviews/2026-12-10-daily.md"


def test_the_settings_for_after_an_interview():
    plain = config.parse(BASE)
    assert (plain.commit_memory, plain.after_interview) == (False, "")
    full = config.parse(
        BASE + '[memory]\npath="/tmp/m"\ncommit=true\n[journal]\npath="/tmp/j"\n[interview]\nafter="daily"\n'
    )
    assert (full.commit_memory, full.after_interview) == (True, "daily")


@pytest.mark.parametrize(
    ("extra", "message"),
    [
        ("[memory]\ncommit=true\n", "need \\[memory\\] path"),
        ('[journal]\npath="/tmp/j"\n[interview]\nafter="publish"\n', "after must be"),
        ('[memory]\npath="/tmp/m"\n[interview]\nafter="daily"\n', "needs \\[journal\\] path"),
    ],
)
def test_inconsistent_settings_are_refused(extra, message):
    with pytest.raises(config.ConfigError, match=message):
        config.parse(BASE + extra)
