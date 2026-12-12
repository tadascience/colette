import dataclasses
import sys
from pathlib import Path

import pytest

from colette.providers import Event, ProviderError, Session, codex


def session(model=None):
    return Session(run_dir=Path("/runs/x"), prompt="p", schema={}, writable=False, effort="medium", model=model)


def test_command_isolates_the_session():
    args = codex.command(session(), Path("/s.json"), Path("/o.json"))
    assert args[:2] == ["codex", "exec"]
    for flag in ["--ephemeral", "--ignore-user-config", "--skip-git-repo-check", "--json"]:
        assert flag in args
    assert args[args.index("--sandbox") + 1] == "read-only"
    assert args[args.index("--model") + 1] == codex.DEFAULT_MODEL
    assert 'web_search="disabled"' in args and args[-1] == "-"


def test_ensure_home_links_the_existing_login(tmp_path):
    user = tmp_path / "user-codex"
    user.mkdir()
    (user / "auth.json").write_text("{}")
    home = codex.ensure_home(tmp_path / "colette-codex", user)
    assert (home / "auth.json").resolve() == (user / "auth.json").resolve()


def test_errors_are_progress_events():
    assert codex.progress_event(b'{"type":"error","message":"Reconnecting... 1/5"}') == Event("error", "Reconnecting... 1/5")
    assert codex.progress_event(b'{"type":"turn.failed","error":{"message":"429"}}') == Event("error", "429")


@pytest.mark.parametrize(
    "ending, expected", [("sys.exit(1)", r"exit 1\): 429"), ("time.sleep(60)", "within 2 seconds: 429")]
)
def test_a_failure_gives_the_reason_codex_reported(tmp_path, monkeypatch, ending, expected):
    script = f"""import sys, time; print('{{"type":"error","message":"429"}}', flush=True); {ending}"""
    monkeypatch.setattr(codex, "command", lambda *args: [sys.executable, "-c", script])
    monkeypatch.setattr(codex, "ensure_home", lambda home: home)
    seen = []
    failing = dataclasses.replace(session(), run_dir=tmp_path, timeout=2, progress=seen.append)
    with pytest.raises(ProviderError, match=expected):
        codex.run(failing)
    assert seen == [Event("error", "429")]
