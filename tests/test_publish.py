import subprocess
from datetime import date

import pytest

from colette import config, journal, publish, shell
from colette.providers import Result

CFG = (
    '[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n'
    '[journal]\nrepo="up/journal"\npath="{path}"\npull_request=true\n'
    '[publication]\naccount="colette-tada"\nkeychain_service="svc"\n'
)


def cfg(path="/j"):
    return config.parse(CFG.format(path=path))


def user_response(login="colette-tada", scopes="public_repo"):
    return f'HTTP/2.0 200 OK\nx-oauth-scopes: {scopes}\nx-accepted-oauth-scopes: \n\n{{"login": "{login}", "id": 1}}'


class Gh:
    """A fake gh as Colette: answers by command, records the calls."""

    def __init__(self, login="colette-tada", scopes="public_repo", push="false", fork=True):
        self.login, self.scopes, self.push, self.fork, self.calls = login, scopes, push, fork, []

    def __call__(self, args, cwd=None):
        self.calls.append(args)
        if args[:2] == ["api", "user"]:
            return user_response(self.login, self.scopes)
        if args[0] == "api" and args[1] == "repos/up/journal":
            return self.push + "\n"
        if args[0] == "api" and args[1] == "repos/colette-tada/journal":
            if not self.fork:
                raise shell.CommandError("404")
            return "up/journal\n"
        if args[:2] == ["repo", "fork"]:
            self.fork = True
            return ""
        if args[:2] == ["pr", "create"]:
            return "https://github.com/up/journal/pull/9\n"
        raise AssertionError(args)


def test_config_publication():
    c = cfg()
    assert c.account == "colette-tada" and c.keychain_service == "svc"
    base = '[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n'
    assert config.parse(base).account == ""
    with pytest.raises(config.ConfigError, match="account needs"):
        config.parse(base + '[publication]\naccount="c"\n')


def test_the_token_comes_from_the_environment_or_the_keychain(monkeypatch):
    monkeypatch.setenv("COLETTE_GH_TOKEN", " ghp_env \n")
    assert publish.read_token(cfg()) == "ghp_env"
    monkeypatch.delenv("COLETTE_GH_TOKEN")
    seen = []
    monkeypatch.setattr(shell, "run_text", lambda args, **kw: seen.append(args) or "ghp_key\n")
    assert publish.read_token(cfg()) == "ghp_key"
    assert seen[0][:2] == ["security", "find-generic-password"] and "svc" in seen[0] and "colette-tada" in seen[0]


def test_a_missing_token_says_how_to_store_one(monkeypatch):
    monkeypatch.delenv("COLETTE_GH_TOKEN", raising=False)

    def fail(args, **kw):
        raise shell.CommandError("not found")

    monkeypatch.setattr(shell, "run_text", fail)
    with pytest.raises(publish.PublishError, match="add-generic-password -a colette-tada -s svc"):
        publish.read_token(cfg())


@pytest.mark.parametrize(
    "args",
    [
        ["api", "-X", "POST", "repos/up/journal/issues"],
        ["api", "user", "-f", "name=x"],
        ["api", "repos/other/repo"],
        ["api", "repos/up/journal/issues"],
        ["api", "repos/up/journal", "--method", "DELETE"],
        ["repo", "delete", "colette-tada/journal"],
        ["repo", "fork", "other/repo"],
        ["pr", "merge", "1", "-R", "up/journal"],
        ["pr", "create", "-R", "other/repo"],
        ["issue", "comment", "1"],
        ["auth", "token"],
    ],
)
def test_gh_refuses_anything_but_the_few_commands(args):
    called = []
    gh = publish.GhAs("tok", cfg(), runner=lambda *a, **k: called.append(a))
    with pytest.raises(publish.PublishError, match="Refused"):
        gh(args)
    assert called == []


def test_gh_allows_its_commands_with_the_token_in_the_environment_only():
    seen = []
    gh = publish.GhAs("ghp_secret", cfg(), runner=lambda args, cwd=None, env=None: seen.append((args, env)) or "")
    for args in (["api", "user", "-i"], ["api", "repos/up/journal", "--jq", ".permissions.push"], ["repo", "fork", "up/journal", "--clone=false"], ["pr", "create", "-R", "up/journal", "--title", "t"]):
        gh(args)
    assert len(seen) == 4
    for args, env in seen:
        assert env["GH_TOKEN"] == "ghp_secret" and "ghp_secret" not in " ".join(args)


def test_git_push_environment_keeps_the_token_off_the_command_line():
    env = publish.git_push_environment("ghp_secret")
    assert env["GIT_CONFIG_KEY_1"] == "credential.helper" and env["GIT_CONFIG_VALUE_1"] == ""  # the user's helper is off
    assert env["GIT_TERMINAL_PROMPT"] == "0" and "authorization: basic" in env["GIT_CONFIG_VALUE_0"].lower()
    assert publish.fork_url(cfg()) == "https://github.com/colette-tada/journal.git"


def test_problems():
    assert publish.problems(Gh(), cfg()) == []
    assert any("belongs to bob" in p for p in publish.problems(Gh(login="bob"), cfg()))
    assert any("scopes" in p for p in publish.problems(Gh(scopes="public_repo, repo"), cfg()))
    assert any("scopes" in p for p in publish.problems(Gh(scopes=""), cfg()))
    assert any("can push" in p for p in publish.problems(Gh(push="true"), cfg()))


def test_the_fork_is_created_on_first_use():
    gh = Gh(fork=False)
    assert publish.ensure_fork(gh, cfg(), wait=lambda s: None) == "https://github.com/colette-tada/journal.git"
    assert ["repo", "fork", "up/journal", "--clone=false"] in gh.calls


def git(cwd, *args):
    return subprocess.run(["git", "-c", "user.name=T", "-c", "user.email=t@e.org", *args], cwd=cwd, check=True, capture_output=True, text=True).stdout.strip()


def test_publication_pushes_to_the_fork_and_never_to_upstream(tmp_path):
    upstream, fork = tmp_path / "upstream.git", tmp_path / "fork.git"
    git(tmp_path, "init", "--bare", "--initial-branch=main", str(upstream))
    git(tmp_path, "init", "--bare", "--initial-branch=main", str(fork))
    checkout = tmp_path / "journal"
    git(tmp_path, "clone", str(upstream), str(checkout))
    (checkout / "2026" / "12").mkdir(parents=True)
    (checkout / "2026" / "12" / "2026-12-10.md").write_text("old\n")
    git(checkout, "add", "-A")
    git(checkout, "commit", "-m", "first")
    git(checkout, "push", "-u", "origin", "main")
    git(checkout, "remote", "set-head", "origin", "main")
    c = cfg(checkout)
    proposal = journal.Proposal(checkout / "2026" / "12" / "2026-12-11.md", "# 11 December 2026\n\n*Draft by Colette.*\n", "Added the day.", [], Result({}, "Codex", "m"))
    (tmp_path / "sb").mkdir()
    gh = Gh()
    url = publish.open_pull_request(c, date(2026, 12, 11), proposal, gh, "tok", tmp_path / "sb", "Human", "h@e.org", url=str(fork))

    assert url == "https://github.com/up/journal/pull/9"
    pr = next(a for a in gh.calls if a[:2] == ["pr", "create"])
    assert pr[pr.index("--head") + 1] == "colette-tada:colette/2026-12-11" and "-R" in pr and "up/journal" in pr
    assert "colette/2026-12-11" in git(tmp_path, "--git-dir", str(fork), "branch", "--list")  # on the fork
    assert git(tmp_path, "--git-dir", str(upstream), "branch", "--list", "colette/*") == ""  # never upstream
    assert git(tmp_path, "--git-dir", str(fork), "log", "-1", "--format=%an|%b", "colette/2026-12-11").startswith("Human|Co-authored-by: Codex")
    # the checkout is as found: on main, no leftover branch or file, no worktree left
    assert git(checkout, "branch", "--show-current") == "main" and git(checkout, "branch", "--list", "colette/*") == ""
    assert list((tmp_path / "sb").iterdir()) == []


def test_publication_stops_when_the_account_may_push_upstream(tmp_path):
    (tmp_path / "sb").mkdir()
    proposal = journal.Proposal(tmp_path / "x.md", "t", "s", [], Result({}, "Codex", "m"))
    with pytest.raises(publish.PublishError, match="can push"):
        publish.open_pull_request(cfg(tmp_path), date(2026, 12, 11), proposal, Gh(push="true"), "tok", tmp_path / "sb", "H", "h@e.org", url="x")
