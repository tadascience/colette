from pathlib import Path

from colette.providers import Session, codex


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
