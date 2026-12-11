import pytest

from colette import cli


def test_bad_date_is_a_usage_error(capsys):
    with pytest.raises(SystemExit) as stop:
        cli.main(["investigate", "--date", "yesterday"])
    assert stop.value.code == 2
    assert "YYYY-MM-DD" in capsys.readouterr().err


def test_missing_configuration_is_reported(monkeypatch, tmp_path, capsys):
    monkeypatch.setenv("COLETTE_CONFIG", str(tmp_path / "none.toml"))
    assert cli.main(["investigate"]) == 1
    assert "No configuration" in capsys.readouterr().err


def run_daily(monkeypatch, tmp_path, capsys, extra_config, argv, problems=()):
    """`colette daily` with everything outside the tool replaced: returns (exit code, stdout, stderr)."""
    import os
    from datetime import date

    from colette import cli, investigate, journal, memory, persona
    from colette.providers import Result

    path = os.environ["COLETTE_CONFIG"]
    base = open(path).read()
    open(path, "w").write(base + f'\n[paths]\nworkspace = "{tmp_path / "ws"}"\n{extra_config}')
    (tmp_path / "journal").mkdir(exist_ok=True)
    monkeypatch.setattr(investigate, "gather", lambda *a, **k: investigate.Evidence(date(2026, 12, 10), "alice", "Europe/Paris"))
    monkeypatch.setattr(persona, "fetch", lambda *a, **k: persona.Persona(tmp_path, "sha"))
    monkeypatch.setattr(memory, "latest_public_passages", lambda *a, **k: [])
    proposal = journal.Proposal(tmp_path / "e.md", "# 10 December 2026\nTHE ENTRY TEXT\n", "A summary.", list(problems), Result({}, "Codex", "m"))
    monkeypatch.setattr(journal, "draft", lambda *a, **k: proposal)
    monkeypatch.setattr(cli, "git_config", lambda key, cwd: "Human")
    monkeypatch.setattr(journal, "open_pull_request", lambda *a, **k: "https://github.com/a/journal/pull/7")
    code = cli.main(["daily", "--date", "2026-12-10", *argv])
    out, err = capsys.readouterr()
    return code, out, err


JOURNAL = '[journal]\nrepo = "a/journal"\npath = "{path}"\npull_request = true\n'


def test_a_pull_request_is_linked_not_dumped(monkeypatch, tmp_path, capsys):
    code, out, err = run_daily(monkeypatch, tmp_path, capsys, JOURNAL.format(path=tmp_path / "journal"), [])
    assert code == 0 and "THE ENTRY TEXT" not in out and "THE ENTRY TEXT" not in err
    assert "A summary." in err and "https://github.com/a/journal/pull/7" in err


def test_a_dry_run_shows_the_draft(monkeypatch, tmp_path, capsys):
    code, out, err = run_daily(monkeypatch, tmp_path, capsys, JOURNAL.format(path=tmp_path / "journal"), ["--dry-run"])
    assert code == 0 and "THE ENTRY TEXT" in out and "pull/7" not in err


def test_a_draft_with_problems_is_shown_so_it_can_be_fixed(monkeypatch, tmp_path, capsys):
    code, out, err = run_daily(monkeypatch, tmp_path, capsys, JOURNAL.format(path=tmp_path / "journal"), [], problems=["a title"])
    assert code == 1 and "THE ENTRY TEXT" in out and "problem" in err


def test_links_are_clickable_on_a_terminal_and_plain_elsewhere(monkeypatch):
    import io

    from colette.terminal import Style

    class Tty(io.StringIO):
        def isatty(self):
            return True

    monkeypatch.delenv("NO_COLOR", raising=False)
    monkeypatch.delenv("FORCE_COLOR", raising=False)
    assert Style(io.StringIO()).link("https://x.example/1") == "https://x.example/1"
    link = Style(Tty()).link("https://x.example/1")
    assert "\x1b]8;;https://x.example/1\x1b\\" in link and "https://x.example/1" in link
