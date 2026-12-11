from datetime import date

from conftest import issue_row

from colette import config, github, investigate


def test_search_range_uses_the_local_day():
    zone = config.load().zone()
    # December: Paris is at UTC+1, so the local day starts an hour before midnight UTC.
    assert github.search_range(date(2026, 12, 10), zone) == "2026-12-10T00:00:00+01:00..2026-12-10T23:59:59+01:00"


def test_summer_offset():
    zone = config.load().zone()
    assert github.search_range(date(2026, 7, 1), zone).startswith("2026-07-01T00:00:00+02:00")


def test_gather_counts_only_sources_and_the_authors_closures(fake_gh):
    gh = fake_gh(
        answers={
            "is:pr created:": [issue_row("example/a", 1, pr=True), issue_row("elsewhere/x", 9, pr=True)],
            "is:pr is:merged": [issue_row("example/a", 1, pr=True, merged_at="2026-12-10T09:00:00Z")],
            "is:issue is:closed": [issue_row("example/a", 5), issue_row("other/kept", 6), issue_row("example/a", 7)],
        },
        closers={"example/a#5": "alice", "other/kept#6": "bob", "example/a#7": "alice"},
    )
    e = investigate.gather(config.load(), date(2026, 12, 10), gh)
    assert [i.ref for i in e.prs_opened] == ["example/a#1"]  # elsewhere/x is outside the sources
    assert [i.ref for i in e.prs_merged] == ["example/a#1"]
    assert [i.ref for i in e.issues_closed] == ["example/a#5", "example/a#7"]
    assert [(i.ref, who) for i, who in e.issues_closed_by_others] == [("other/kept#6", "bob")]


def test_counts_by_repository(fake_gh):
    gh = fake_gh(
        answers={
            "is:pr created:": [issue_row("example/a", 1, pr=True), issue_row("example/b", 2, pr=True)],
            "is:pr is:merged": [issue_row("example/a", 1, pr=True, merged_at="2026-12-10T09:00:00Z")],
        }
    )
    e = investigate.gather(config.load(), date(2026, 12, 10), gh)
    assert investigate.by_repo(e) == [("example/a", [1, 1, 0, 0, 0, 0]), ("example/b", [1, 0, 0, 0, 0, 0])]
    assert "| example/a | 1 | 1 | 0 | 0 | 0 | 0 |" in investigate.render(e)


def test_render_has_counts_and_links(fake_gh):
    gh = fake_gh(answers={"is:pr created:": [issue_row("example/a", 1, title="Add x", pr=True)]})
    text = investigate.render(investigate.gather(config.load(), date(2026, 12, 10), gh))
    assert "# Evidence for 2026-12-10" in text
    assert "| 1 | 0 | 0 | 0 | 0 | 0 |" in text
    assert "[example/a#1](https://github.com/example/a/pull/1) Add x" in text
    assert text.count("(none)") >= 5


def test_private_repositories_are_dropped_even_when_a_wildcard_matches(fake_gh):
    gh = fake_gh(
        answers={"is:pr created:": [issue_row("example/open", 1, pr=True), issue_row("example/secret", 2, pr=True)]},
        private=["example/secret"],
    )
    e = investigate.gather(config.load(), date(2026, 12, 10), gh)
    assert [i.ref for i in e.prs_opened] == ["example/open#1"]


def test_closer_lookups_keep_the_order_of_the_issues(fake_gh):
    rows = [issue_row("example/a", n) for n in range(1, 21)]
    closers = {f"example/a#{n}": ("alice" if n % 2 else "bob") for n in range(1, 21)}
    e = investigate.gather(config.load(), date(2026, 12, 10), fake_gh(answers={"is:issue is:closed": rows}, closers=closers))
    assert [i.number for i in e.issues_closed] == list(range(1, 21, 2))
    assert [(i.number, who) for i, who in e.issues_closed_by_others] == [(n, "bob") for n in range(2, 21, 2)]


def test_gather_reports_what_it_is_doing(fake_gh):
    notes = []
    gh = fake_gh(answers={"is:issue is:closed": [issue_row("example/a", 5)]}, closers={"example/a#5": "alice"})
    investigate.gather(config.load(), date(2026, 12, 10), gh, note=notes.append)
    assert any("searching" in n for n in notes) and "who closed example/a#5" in notes and "searching commits" in notes
    assert "checking that example/a is public" in notes
