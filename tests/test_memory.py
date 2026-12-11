import subprocess
from datetime import date

import pytest

from colette import config, memory
from colette.shell import CommandError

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


def remote(tmp_path, url):
    path = repository(tmp_path)
    git(path, "remote", "add", "origin", url)
    return path


def test_the_remote_is_found_in_either_url_form(tmp_path):
    assert memory.remote_repo(remote(tmp_path, "git@github.com:tadascience/editorial.git")) == "tadascience/editorial"
    other = tmp_path / "b"
    other.mkdir()
    assert memory.remote_repo(remote(other, "https://github.com/tadascience/editorial")) == "tadascience/editorial"


def test_a_private_remote_is_pushed_to(tmp_path, fake_gh, monkeypatch):
    bare = tmp_path / "bare.git"
    subprocess.run(["git", "init", "-q", "--bare", str(bare)], check=True)
    path = remote(tmp_path, str(bare))
    monkeypatch.setattr(memory, "remote_repo", lambda _: "tadascience/editorial")  # the bare repository stands in for GitHub
    memory.commit_record(path, [memory.save_record(path, date(2026, 12, 10), "daily", "# R\n")], "Interview")
    assert memory.push_record(path, fake_gh(private=["tadascience/editorial"])) == "tadascience/editorial"
    assert git(bare, "rev-parse", "--short", "main") == git(path, "rev-parse", "--short", "HEAD")


@pytest.mark.parametrize("url", ["git@github.com:tadascience/editorial.git", "/some/local/path"])
def test_a_remote_not_confirmed_private_is_refused(tmp_path, fake_gh, url):
    path = remote(tmp_path, url)
    with pytest.raises(CommandError, match="not"):
        memory.push_record(path, fake_gh())  # the fake answers "false": public


def test_a_failing_visibility_check_fails_closed(tmp_path):
    def broken(args, cwd=None):
        raise RuntimeError("network down")

    with pytest.raises(CommandError, match="not confirmed private"):
        memory.push_record(remote(tmp_path, "git@github.com:tadascience/editorial.git"), broken)


def test_the_settings_for_after_an_interview():
    plain = config.parse(BASE)
    assert (plain.commit_memory, plain.push_memory, plain.after_interview) == (False, False, "")
    full = config.parse(
        BASE + '[memory]\npath="/tmp/m"\ncommit=true\npush=true\n[journal]\npath="/tmp/j"\n[interview]\nafter="daily"\n'
    )
    assert (full.commit_memory, full.push_memory, full.after_interview) == (True, True, "daily")


@pytest.mark.parametrize(
    ("extra", "message"),
    [
        ('[memory]\npath="/tmp/m"\npush=true\n', "push needs commit"),
        ("[memory]\ncommit=true\n", "need \\[memory\\] path"),
        ('[journal]\npath="/tmp/j"\n[interview]\nafter="publish"\n', "after must be"),
        ('[memory]\npath="/tmp/m"\n[interview]\nafter="daily"\n', "needs \\[journal\\] path"),
    ],
)
def test_inconsistent_settings_are_refused(extra, message):
    with pytest.raises(config.ConfigError, match=message):
        config.parse(BASE + extra)
