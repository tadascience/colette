import json
import subprocess
from datetime import date

import pytest

from colette import config, interview, journal, memory
from colette.interview import Turn
from colette.persona import Persona
from colette.providers import Result


def test_public_passages_are_only_the_public_ones():
    turns = [
        Turn("colette", "Q1?"), Turn("interviewee", "a1", "public"),
        Turn("colette", "Q2?"), Turn("interviewee", "a2", None),
        Turn("colette", "Q3?"), Turn("interviewee", "a3", "off-record"),
        Turn("colette", "Q4?"), Turn("interviewee", "a4", "internal"),
        Turn("colette", "Q5?"), Turn("interviewee", "a5", "public"),
    ]
    assert interview.public_passages(turns) == [{"answer": "a1"}, {"answer": "a5"}]


def test_sidecar_round_trip(tmp_path):
    record = memory.save_record(tmp_path, date(2026, 12, 11), "daily", "r")
    memory.save_public_passages(record, [{"question": "Q", "answer": "A"}])
    assert memory.latest_public_passages(tmp_path, date(2026, 12, 11)) == [{"answer": "A"}]  # not the question
    assert memory.latest_public_passages(tmp_path, date(2026, 12, 12)) == []
    assert memory.latest_public_passages(None, date(2026, 12, 11)) == []


def test_pull_requests_are_off_unless_the_assignment_allows_them():
    base = '[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n'
    assert config.parse(base).journal_pr is False
    with pytest.raises(config.ConfigError, match="needs repo and path"):
        config.parse(base + "[journal]\npull_request = true\n")
    ok = config.parse(base + '[journal]\nrepo="a/journal"\npath="/j"\npull_request = true\n')
    assert ok.journal_pr and ok.journal_repo == "a/journal"


def test_problems_new_entry():
    assert journal.problems(None, "# 11 December 2026\n\n*Draft by Colette from GitHub activity.*\n") == []
    assert any("status line" in p for p in journal.problems(None, "# 11 December 2026\n\ntext\n"))
    assert any("title" in p for p in journal.problems(None, "# 2026-12-11\n\n*Draft by Colette.*\n"))


def test_problems_never_mark_a_page_as_edited_by_a_person():
    old = "# 10 December 2026\n\n*Draft by Codex.*\n"
    assert any("did not say so" in p for p in journal.problems(old, "# 10 December 2026\n\n*Edited by Romain.*\n"))


def test_problems_keep_a_persons_edit():
    old = "# 10 December 2026\n\n*Edited by [Romain](https://github.com/romainfrancois).*\n"
    assert any("removed" in p for p in journal.problems(old, "# 10 December 2026\n\n*Draft by Colette.*\n"))
    good = "# 10 December 2026\n\n*Edited by [Romain](https://github.com/romainfrancois); since revised by Colette.*\n"
    assert journal.problems(old, good) == []
    assert any("since revised" in p for p in journal.problems(old, "# 10 December 2026\n\n*Edited by Romain.*\n"))


def test_colette_may_revise_a_page_but_not_the_authors_first_person_words():
    old = "# 10 December 2026\n\nThe day was busy.\n\nI think the split will pay off.\nIt adds some sync cost.\n\n*Draft by Codex.*\n"
    revised = "# 10 December 2026\n\nA different summary.\n\nI think the split will pay off.\nIt adds some sync cost.\n\n*Draft by Codex and Colette.*\n"
    assert journal.problems(old, revised) == []  # reworded summary, own words kept, no heading of their own
    reworded = revised.replace("will pay off", "is worthwhile")
    assert any("own words" in p for p in journal.problems(old, reworded))
    dropped = "# 10 December 2026\n\nA different summary.\n\n*Draft by Colette.*\n"
    assert any("own words" in p for p in journal.problems(old, dropped))
    # a line wrapped differently is still the same words
    rewrapped = revised.replace("pay off.\nIt adds", "pay off. It adds")
    assert journal.problems(old, rewrapped) == []


def test_problems_keep_earlier_credits():
    old = "# 10 December 2026\n\nx\n\n*Edited by [Romain](https://github.com/romainfrancois); since revised by Claude.*\n"
    new = "# 10 December 2026\n\nx\n\n*Edited by [Romain](https://github.com/romainfrancois); since revised by Claude and Colette.*\n"
    assert journal.problems(old, new) == []
    lost = new.replace("Claude and Colette", "Colette")
    assert any("earlier credit" in p for p in journal.problems(old, lost))


def test_problems_unlinked_references():
    entry = "# 11 December 2026\n\nMerged [a/b#1](https://github.com/a/b/pull/1) and a/b#2.\n\n*Draft by Colette.*\n"
    assert journal.problems(None, entry) == ["unlinked reference a/b#2"]


def run(cwd, *args):
    subprocess.run(["git", "-c", "user.name=T", "-c", "user.email=t@e.org", *args], cwd=cwd, check=True, capture_output=True)


def test_the_pull_request_is_opened_from_a_throwaway_worktree(tmp_path):
    origin = tmp_path / "origin.git"
    run(tmp_path, "init", "--bare", "--initial-branch=main", str(origin))
    checkout = tmp_path / "journal"
    run(tmp_path, "clone", str(origin), str(checkout))
    (checkout / "2026" / "12").mkdir(parents=True)
    (checkout / "2026" / "12" / "2026-12-10.md").write_text("old\n")
    run(checkout, "add", "-A")
    run(checkout, "commit", "-m", "first")
    run(checkout, "push", "-u", "origin", "main")
    # no `origin/HEAD` here, as in a checkout not made by `git clone`: the default branch comes from the remote
    assert subprocess.run(["git", "symbolic-ref", "refs/remotes/origin/HEAD"], cwd=checkout, capture_output=True).returncode != 0

    cfg = config.parse(
        '[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n'
        f'[journal]\nrepo="a/journal"\npath="{checkout}"\npull_request=true\n'
    )
    proposal = journal.Proposal(
        checkout / "2026" / "12" / "2026-12-11.md", "# 11 December 2026\n\n*Draft by Colette.*\n", "Added the day.", [], Result({}, "Codex", "m")
    )
    calls = []
    (tmp_path / "sb").mkdir()
    url = journal.open_pull_request(
        cfg, date(2026, 12, 11), proposal, lambda args, cwd: calls.append(args) or "https://github.com/a/journal/pull/1\n", tmp_path / "sb", "Human", "h@e.org"
    )

    assert url == "https://github.com/a/journal/pull/1"
    args = calls[0]
    assert args[:4] == ["pr", "create", "-R", "a/journal"] and "colette/2026-12-11" in args
    body = args[args.index("--body") + 1]
    assert "editorial" not in body  # a public pull request never points at the private memory
    # the branch reached the remote, with the entry, a human author and the provider's trailer
    show = subprocess.run(["git", "--git-dir", str(origin), "log", "-1", "--format=%an%n%B", "colette/2026-12-11"], capture_output=True, text=True).stdout
    assert show.startswith("Human") and "Co-authored-by: Codex <noreply@openai.com>" in show
    # the checkout was left as found: no new file, still on main, worktree gone
    assert not (checkout / "2026" / "12" / "2026-12-11.md").exists()
    assert run_out(checkout, "branch", "--show-current") == "main"
    assert list((tmp_path / "sb").iterdir()) == []


def run_out(cwd, *args):
    return subprocess.run(["git", *args], cwd=cwd, capture_output=True, text=True, check=True).stdout.strip()


def test_a_question_that_repeats_a_private_answer_is_not_kept():
    for mark in ("internal", "off-record"):
        turns = [
            interview.Turn("colette", "What was hard?"),
            interview.Turn("interviewee", "ACME was late", mark),
            interview.Turn("colette", "ACME was late: how did you cope?"),
            interview.Turn("interviewee", "I went for a walk", "public"),
        ]
        assert interview.public_passages(turns) == [{"answer": "I went for a walk"}]


def test_prompt_contains_only_cleared_passages(tmp_path):
    for name in ("README.md", "principles.md", "methods/chronicle.md"):
        (tmp_path / name).parent.mkdir(parents=True, exist_ok=True)
        (tmp_path / name).write_text(f"# {name}\n")
    persona = Persona(tmp_path, "abc")
    text = journal.prompt(persona, config.load(), date(2026, 12, 11), "CONVENTIONS", "EVIDENCE", [{"question": "Q?", "answer": "cleared words"}], None)
    assert "cleared words" in text and "CONVENTIONS" in text and "EVIDENCE" in text
    assert "does not exist yet" in text
    assert "(none: write no reflection" in journal.prompt(persona, config.load(), date(2026, 12, 11), "C", "E", [], None)


def test_the_default_branch_comes_from_the_remote(tmp_path):
    from colette import git

    origin = tmp_path / "origin.git"
    run(tmp_path, "init", "--bare", "--initial-branch=trunk", str(origin))
    checkout = tmp_path / "c"
    run(tmp_path, "init", "--initial-branch=trunk", str(checkout))
    run(checkout, "remote", "add", "origin", str(origin))
    run(checkout, "commit", "--allow-empty", "-m", "first")
    run(checkout, "push", "origin", "trunk")
    assert git.default_branch(checkout) == "trunk"


def test_a_new_heading_above_the_authors_own_words_is_refused():
    old = "# 10 December 2026\n\n## summary\n\nI think this will pay off.\n\n## xeus-r\n\n*Edited by [R](https://x).*\n"
    kept = old.replace("## xeus-r", "## xeus-r")
    drafted = old.replace("## summary\n\nI think", "## summary\n\nA summary.\n\n## Romain's reflections\n\nI think")
    assert journal.problems(old, kept.replace("*Edited by [R](https://x).*", "*Edited by [R](https://x); since revised by Colette.*")) == []
    found = journal.problems(old, drafted.replace("*Edited by [R](https://x).*", "*Edited by [R](https://x); since revised by Colette.*"))
    assert any("heading was added above the author's own words" in p for p in found)
    # a summary paragraph between the heading and the words is fine, as is a heading the entry already had
    ok = old.replace("## summary\n\nI think", "## summary\n\nA summary.\n\nI think").replace("*Edited by [R](https://x).*", "*Edited by [R](https://x); since revised by Colette.*")
    assert journal.problems(old, ok) == []
