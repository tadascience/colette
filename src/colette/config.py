"""What Colette is working on: the assignment, in `colette.toml`.

Colette's profession, principles and methods come from a persona
repository. Everything about where and for whom she works comes from
this file, found at `COLETTE_CONFIG`, or else
`~/.config/colette/colette.toml`.

    [assignment]
    organisation = "tada.science"
    persona = "tadascience/team"     # repository with the persona
    persona_ref = "main"
    persona_dir = "colette"          # her directory in it

    [author]
    github = "romainfrancois"        # whose activity is chronicled
    name = "Romain François"         # how they are named in interviews (default: the login)
    timezone = "Europe/Paris"        # the calendar of the days

    [sources]
    # Repositories whose activity counts. Required: the logged-in `gh`
    # account may see private repositories that must never reach a public journal.
    repos = ["tadascience/*", "jupyter-xeus/xeus-r"]
    rene_log = true   # read René's log (`rene log --json`): the reviews he published, with which
                      # agents and models. Default false; only public repositories, structured fields.

    [interview]
    # The mark of an answer the interviewee does not mark: "internal" (default) or "public".
    # Someone who works in the open may prefer "public"; `/internal` and `/off` still opt out.
    default_mark = "public"
    after = "daily"                  # what to do once the record is saved: "" (nothing, default) or
                                     # "daily": draft the day's journal entry, as `colette daily` does

    [journal]
    path = "~/work/journal"          # a checkout of the journal, read for context
    repo = "tadascience/journal"     # its repository on GitHub
    pull_request = true              # may Colette open a pull request with a drafted entry?
                                     # false (default): she only shows the draft

    [memory]
    path = "~/work/editorial"        # the private editorial memory
    commit = true                    # commit each new interview record there (default: false)
    push = true                      # and push it, if origin is a private repository (default: false)

    [publication]
    # Optional. Without it, pull requests are opened under the identity of the
    # journal checkout (the author). With it, Colette opens them from their own
    # GitHub account, through a fork, with a token that can open pull requests
    # and nothing else (`colette auth` checks).
    account = "colette-tada"
    keychain_service = "tada.colette.github-token"

    [privacy]
    forbidden = ['acme/private-repo\b']   # never in published material

    [paths]
    workspace = "~/.local/share/colette"  # runs and mirrors
    codex_home = "~/.config/colette/codex" # her own Codex home
"""

import fnmatch
import os
import re
import tomllib
from dataclasses import dataclass
from pathlib import Path
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError

DEFAULT_PATH = Path.home() / ".config" / "colette" / "colette.toml"


class ConfigError(ValueError):
    pass


@dataclass(frozen=True)
class Config:
    organisation: str
    persona: str  # owner/repo
    author: str  # GitHub login
    persona_ref: str = "main"
    persona_dir: str = "colette"
    timezone: str = "UTC"
    repos: tuple[str, ...] = ()  # owner/name or owner/*
    rene_log: bool = False  # read René's published reviews as evidence
    name: str = ""  # the author as named in interviews; the login when empty
    default_mark: str = "internal"  # what an unmarked interview answer is
    after_interview: str = ""  # "" or "daily"
    commit_memory: bool = False  # commit each new record in the memory repository
    push_memory: bool = False  # and push it
    journal: Path | None = None
    journal_repo: str = ""  # owner/repo of the journal on GitHub
    journal_pr: bool = False  # the assignment lets Colette open pull requests on it
    account: str = ""  # Colette's own GitHub account; empty: pull requests go out under the author
    keychain_service: str = "colette.github-token"
    memory: Path | None = None
    forbidden: tuple[str, ...] = ()
    workspace: Path = Path.home() / ".local" / "share" / "colette"
    codex_home: Path = Path.home() / ".config" / "colette" / "codex"

    def zone(self) -> ZoneInfo:
        return ZoneInfo(self.timezone)

    @property
    def interviewee(self) -> str:
        return self.name or self.author

    def covers(self, repo: str) -> bool:
        """Whether a repository (`owner/name`) is in the assignment's sources."""
        return any(fnmatch.fnmatchcase(repo.lower(), p.lower()) for p in self.repos)


def _path(value: str) -> Path:
    return Path(os.path.expanduser(value))


def parse(text: str) -> Config:
    try:
        data = tomllib.loads(text)
    except tomllib.TOMLDecodeError as error:
        raise ConfigError(f"colette.toml is not valid TOML: {error}") from error
    assignment, author = data.get("assignment", {}), data.get("author", {})
    missing = [f"[assignment] {k}" for k in ("organisation", "persona") if not assignment.get(k)]
    missing += [f"[author] {k}" for k in ("github",) if not author.get(k)]
    if not data.get("sources", {}).get("repos"):
        missing.append("[sources] repos")
    if missing:
        raise ConfigError(f"colette.toml needs {', '.join(missing)}")
    journal_repo = data.get("journal", {}).get("repo", "")
    if journal_repo and not re.fullmatch(r"[\w.-]+/[\w.-]+", journal_repo):
        raise ConfigError("colette.toml: [journal] repo must be owner/repo")
    if data.get("journal", {}).get("pull_request") and not (journal_repo and data["journal"].get("path")):
        raise ConfigError("colette.toml: [journal] pull_request needs repo and path")
    publication = data.get("publication", {})
    after = data.get("interview", {}).get("after", "")
    if after not in ("", "daily"):
        raise ConfigError('colette.toml: [interview] after must be "" or "daily"')
    if after == "daily" and not (data.get("journal", {}).get("path")):
        raise ConfigError('colette.toml: [interview] after = "daily" needs [journal] path')
    if data.get("memory", {}).get("push") and not data["memory"].get("commit"):
        raise ConfigError("colette.toml: [memory] push needs commit")
    if (data.get("memory", {}).get("commit") or after) and not data.get("memory", {}).get("path"):
        raise ConfigError("colette.toml: [memory] commit and [interview] after need [memory] path")
    default_mark = data.get("interview", {}).get("default_mark", "internal")
    if default_mark not in ("internal", "public"):
        raise ConfigError('colette.toml: [interview] default_mark must be "internal" or "public"')
    if publication.get("account") and not (journal_repo and data.get("journal", {}).get("pull_request")):
        raise ConfigError("colette.toml: [publication] account needs [journal] repo and pull_request")
    if not re.fullmatch(r"[\w.-]+/[\w.-]+", assignment["persona"]):
        raise ConfigError("colette.toml: [assignment] persona must be owner/repo")
    zone = author.get("timezone", "UTC")
    try:
        ZoneInfo(zone)
    except ZoneInfoNotFoundError as error:
        raise ConfigError(f"colette.toml: [author] timezone {zone!r} is unknown") from error
    forbidden = tuple(data.get("privacy", {}).get("forbidden", []))
    for pattern in forbidden:
        try:
            re.compile(pattern)
        except re.error as error:
            raise ConfigError(f"colette.toml: [privacy] forbidden: {pattern!r}: {error}") from error
    defaults = Config("", "a/b", "")
    paths, memory, journal = data.get("paths", {}), data.get("memory", {}), data.get("journal", {})
    return Config(
        organisation=assignment["organisation"],
        persona=assignment["persona"],
        persona_ref=assignment.get("persona_ref", defaults.persona_ref),
        persona_dir=assignment.get("persona_dir", defaults.persona_dir),
        author=author["github"],
        timezone=zone,
        repos=tuple(data.get("sources", {}).get("repos", [])),
        rene_log=bool(data.get("sources", {}).get("rene_log", False)),
        name=author.get("name", ""),
        default_mark=default_mark,
        after_interview=after,
        commit_memory=bool(memory.get("commit", False)),
        push_memory=bool(memory.get("push", False)),
        journal=_path(journal["path"]) if "path" in journal else None,
        journal_repo=journal.get("repo", ""),
        journal_pr=bool(journal.get("pull_request", False)),
        account=publication.get("account", ""),
        keychain_service=publication.get("keychain_service", defaults.keychain_service),
        memory=_path(memory["path"]) if "path" in memory else None,
        forbidden=forbidden,
        workspace=_path(paths["workspace"]) if "workspace" in paths else defaults.workspace,
        codex_home=_path(paths["codex_home"]) if "codex_home" in paths else defaults.codex_home,
    )


def default_path() -> Path:
    """Where the configuration is: `COLETTE_CONFIG`, or `~/.config/colette/colette.toml`."""
    return Path(os.environ.get("COLETTE_CONFIG") or DEFAULT_PATH)


def load(path: Path | None = None) -> Config:
    path = path or default_path()
    if not path.exists():
        raise ConfigError(f"No configuration at {path}. Point COLETTE_CONFIG to one.")
    return parse(path.read_text())
