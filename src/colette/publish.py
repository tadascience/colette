"""Publish as Colette: open a pull request from Colette's own GitHub account.

The account has no write access to the organisation's repositories, so it
works through a fork: the branch is pushed to `<account>/<repo>` and the
pull request is opened from there. GitHub itself refuses any push to the
upstream repository, whatever this code does.

The account's token is a classic token with the `public_repo` scope only.
It is read here, at publication, and nowhere else: never in a model
session (`providers/codex.py` removes it from the environment), never in
a file or a command line. It reaches `gh` and `git` through their
environment, and `gh` is only ever run for the few commands listed below.

`colette auth` checks the token and the account without publishing.
"""

import base64
import os
import re
import time
from collections.abc import Callable
from datetime import date
from pathlib import Path

from colette import journal, shell
from colette.config import Config

TOKEN_ENV = "COLETTE_GH_TOKEN"
REQUIRED_SCOPES = {"public_repo"}
# `gh api` options that can write: refused. Reading is all this token is for, besides the pull request.
_WRITING_API_OPTIONS = {"-X", "--method", "-f", "-F", "--field", "--raw-field", "--input"}

GhRunner = Callable[[list[str], Path | None], str]


class PublishError(RuntimeError):
    """Publication was refused, or could not be done. The message says what to do."""


def read_token(config: Config) -> str:
    """The account's token, from the environment or the macOS Keychain."""
    token = os.environ.get(TOKEN_ENV, "").strip()
    if token:
        return token
    command = ["security", "find-generic-password", "-a", config.account, "-s", config.keychain_service, "-w"]
    try:
        return shell.run_text(command).strip()
    except (shell.CommandError, FileNotFoundError) as error:
        raise PublishError(
            f"No token for {config.account}. Store one with: "
            f"security add-generic-password -a {config.account} -s {config.keychain_service} -w "
            f"(or set {TOKEN_ENV})."
        ) from error


class GhAs:
    """`gh`, as Colette's account, for a short list of commands only.

    Anything else is refused: the token is for opening pull requests, and for the reads that check it.
    """

    def __init__(self, token: str, config: Config, runner: Callable[..., str] = shell.run_text):
        self._token, self._config, self._runner = token, config, runner

    def _check(self, args: list[str]) -> None:
        upstream, account = self._config.journal_repo, self._config.account
        if args[:2] == ["api", "user"] and not _WRITING_API_OPTIONS & set(args):
            return
        name = upstream.split("/")[1]
        if args[:1] == ["api"] and len(args) > 1 and args[1] in {f"repos/{upstream}", f"repos/{account}/{name}"} and not _WRITING_API_OPTIONS & set(args):
            return
        if args[:2] == ["repo", "fork"] and len(args) >= 3 and args[2] == upstream:
            return
        if args[:2] == ["pr", "create"] and ["-R", upstream] == args[2:4]:
            return
        raise PublishError(f"Refused: `gh {' '.join(args[:3])}` is not something Colette's token may do.")

    def __call__(self, args: list[str], cwd: Path | None = None) -> str:
        self._check(args)
        env = shell.english_env()
        env["GH_TOKEN"] = self._token
        return self._runner(["gh", *args], cwd=cwd, env=env)


def git_push_environment(token: str) -> dict[str, str]:
    """Environment for `git push`, so that the token is in neither a file nor a command line.

    The user's own credential helper is switched off, so that the push can only use this token.
    """
    basic = base64.b64encode(f"x-access-token:{token}".encode()).decode()
    env = shell.english_env()
    env.update(
        GIT_CONFIG_COUNT="2",
        GIT_CONFIG_KEY_0="http.https://github.com/.extraheader",
        GIT_CONFIG_VALUE_0=f"Authorization: basic {basic}",
        GIT_CONFIG_KEY_1="credential.helper",
        GIT_CONFIG_VALUE_1="",
        GIT_TERMINAL_PROMPT="0",
    )
    return env


def fork_url(config: Config) -> str:
    """The only place Colette pushes to: their own fork of the journal."""
    return f"https://github.com/{config.account}/{config.journal_repo.split('/')[1]}.git"


def parse_user(response: str) -> tuple[str, set[str]]:
    """The login and the token's scopes, from `gh api -i user`."""
    head, _, body = response.partition("\n\n")
    scopes = {s.strip() for line in head.splitlines() if line.lower().startswith("x-oauth-scopes:") for s in line.split(":", 1)[1].split(",") if s.strip()}
    login = re.search(r'"login"\s*:\s*"([^"]+)"', body)
    return (login.group(1) if login else ""), scopes


def problems(gh: GhRunner, config: Config) -> list[str]:
    """What is wrong with the account or the token. Empty means Colette may publish."""
    found = []
    login, scopes = parse_user(gh(["api", "user", "-i"], None).replace("\r\n", "\n"))
    if login != config.account:
        found.append(f"the token belongs to {login or 'nobody'}, not {config.account}")
    if scopes != REQUIRED_SCOPES:
        found.append(f"the token's scopes are {sorted(scopes) or 'none'}; they must be exactly {sorted(REQUIRED_SCOPES)}")
    if gh(["api", f"repos/{config.journal_repo}", "--jq", ".permissions.push"], None).strip() != "false":
        found.append(f"{config.account} can push to {config.journal_repo}: remove its write access, publication goes through a fork")
    return found


def ensure_fork(gh: GhRunner, config: Config, wait: Callable[[float], None] = time.sleep) -> str:
    """The account's fork of the journal, created on first use. Returns its URL."""
    upstream, name = config.journal_repo, config.journal_repo.split("/")[1]
    path = f"repos/{config.account}/{name}"

    def parent() -> str | None:
        try:
            return gh(["api", path, "--jq", ".parent.full_name"], None).strip()
        except shell.CommandError:
            return None

    if parent() is None:
        gh(["repo", "fork", upstream, "--clone=false"], None)
        for _ in range(10):  # GitHub creates the fork in the background
            wait(2)
            if parent() is not None:
                break
    if parent() != upstream:
        raise PublishError(f"{config.account}/{name} exists and is not a fork of {upstream}")
    return fork_url(config)


def open_pull_request(
    config: Config, day: date, proposal: journal.Proposal, gh: GhRunner, token: str, sandbox: Path, name: str, email: str, url: str | None = None
) -> str:
    """Push the entry's branch to Colette's fork and open the pull request from it.

    `name` and `email` are the commit's author, the human's: Colette is credited by the pull
    request's account and the provider's trailer. Returns the pull request's URL.
    """
    found = problems(gh, config)
    if found:
        raise PublishError("Not publishing: " + "; ".join(found))
    url = url or ensure_fork(gh, config)
    with journal.entry_branch(config, day, proposal, sandbox, name, email) as (worktree, branch, base):
        shell.run_text(["git", "push", "--quiet", "--force", url, f"{branch}:{branch}"], cwd=worktree, env=git_push_environment(token))
        args = [
            "pr", "create", "-R", config.journal_repo, "--base", base, "--head", f"{config.account}:{branch}",
            "--title", f"Journal: {day.isoformat()}", "--body", journal.pull_request_body(day, proposal),
        ]  # fmt: skip
        return gh(args, worktree).strip().splitlines()[-1]
