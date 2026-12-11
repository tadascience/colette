"""Shared fixtures: a test configuration, and a fake `gh`."""

import json

import pytest

TEST_CONFIG = """
[assignment]
organisation = "Example"
persona = "example/team"

[author]
github = "alice"
timezone = "Europe/Paris"

[sources]
repos = ["example/*", "other/kept"]
"""


@pytest.fixture(autouse=True)
def config_file(tmp_path, monkeypatch):
    """Every test runs with the test configuration, never the user's."""
    path = tmp_path / "colette.toml"
    path.write_text(TEST_CONFIG)
    monkeypatch.setenv("COLETTE_CONFIG", str(path))
    return path


def issue_row(repo, number, title="t", pr=False, merged_at=None, user="alice",
              created="2026-12-10T08:00:00Z", closed=None):
    row = {
        "repository_url": f"https://api.github.com/repos/{repo}",
        "number": number,
        "title": title,
        "html_url": f"https://github.com/{repo}/{'pull' if pr else 'issues'}/{number}",
        "user": {"login": user},
        "created_at": created,
        "closed_at": closed,
    }
    if pr:
        row["pull_request"] = {"merged_at": merged_at}
    return row


class FakeGh:
    """Answers `gh api` calls from a table keyed by a fragment of the query."""

    def __init__(self, answers=None, closers=None, private=()):
        self.private = set(private)  # repositories that are private
        self.answers = answers or {}  # query fragment -> list of rows
        self.closers = closers or {}  # "repo#n" -> login
        self.calls = []

    def __call__(self, args, cwd=None):
        self.calls.append(args)
        if args[0] == "api" and args[1].startswith("repos/") and "/issues/" not in args[1]:
            return "true\n" if args[1].removeprefix("repos/") in self.private else "false\n"
        if any(a.startswith("repos/") and a.endswith("/events") for a in args):
            path = next(a for a in args if a.startswith("repos/"))
            repo, number = path.removeprefix("repos/").removesuffix("/events").split("/issues/")
            who = self.closers.get(f"{repo}#{number}")
            return json.dumps({"actor": who, "commit_id": None}) + "\n" if who else ""
        query = next(a for a in args if a.startswith("q="))
        for fragment, rows in self.answers.items():
            if fragment in query:
                return "".join(json.dumps(r) + "\n" for r in rows)
        return ""


@pytest.fixture
def fake_gh():
    return FakeGh
