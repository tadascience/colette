"""The `colette` command line."""

import argparse
import dataclasses
import sys
import textwrap
from datetime import UTC, date, datetime

from colette import config as config_module
from colette import github, shell
from colette import interview as interview_module
from colette import investigate, journal as journal_module, memory, persona as persona_module, providers, publish
from colette.progress import Progress, with_events
from colette.shell import CommandError


def _day(text: str) -> date:
    try:
        return date.fromisoformat(text)
    except ValueError:
        raise argparse.ArgumentTypeError(f"{text!r} is not a date: use YYYY-MM-DD") from None


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="colette", description="An AI technical editor and chronicler.")
    commands = parser.add_subparsers(dest="command", required=True)

    inv = commands.add_parser("investigate", help="gather the evidence of a day, without a model")
    inv.add_argument("--date", type=_day, help="the day, YYYY-MM-DD (default: today on the author's calendar)")

    iv = commands.add_parser("interview", help="interview the author, then write the record in the editorial memory")
    iv.add_argument("--date", type=_day, help="the day, YYYY-MM-DD (default: today on the author's calendar)")
    iv.add_argument("--kind", choices=interview_module.KINDS, default="daily", help="kind of interview (default: daily)")
    iv.add_argument("--focus", help="what the interview should explore")
    iv.add_argument("--provider", default="codex", help="who runs Colette's turns (default and only one so far: codex)")
    iv.add_argument("--model", help="model to use (default: the provider's)")
    iv.add_argument("--persona-ref", help="branch of the persona repository, to try a change to a method")
    iv.add_argument("--dry-run", action="store_true", help="show the record without saving it in the memory")

    daily = commands.add_parser("daily", help="draft the day's journal entry, and propose it as a pull request if the assignment allows")
    daily.add_argument("--date", type=_day, help="the day, YYYY-MM-DD (default: today on the author's calendar)")
    daily.add_argument("--provider", default="codex", help="who runs Colette (default and only one so far: codex)")
    daily.add_argument("--model", help="model to use (default: the provider's)")
    daily.add_argument("--persona-ref", help="branch of the persona repository")
    daily.add_argument("--dry-run", action="store_true", help="show the draft and its checks; open no pull request")

    commands.add_parser("auth", help="check Colette's GitHub account and token, without publishing")
    return parser


def cmd_investigate(args: argparse.Namespace) -> int:
    config = config_module.load()
    day = args.date or datetime.now(config.zone()).date()
    print(investigate.render(investigate.gather(config, day)))
    return 0


def _ask() -> str | None:
    try:
        return input("\n> ")
    except EOFError:
        return None


def _say(text: str) -> None:
    print()
    for paragraph in text.split("\n"):
        print(textwrap.fill(paragraph, width=88) if paragraph.strip() else "")


def cmd_interview(args: argparse.Namespace) -> int:
    config = config_module.load()
    if args.persona_ref:
        config = dataclasses.replace(config, persona_ref=args.persona_ref)
    day = args.date or datetime.now(config.zone()).date()
    provider = providers.get(args.provider)

    run_dir = config.workspace / "runs" / f"interview-{day.isoformat()}-{datetime.now(UTC):%Y%m%dT%H%M%SZ}"
    run_dir.mkdir(parents=True)
    progress = Progress()
    with progress.step(f"Gathering the evidence of {day.isoformat()} from GitHub"):
        evidence = investigate.render(investigate.gather(config, day, note=progress.detail))
    (run_dir / "evidence.md").write_text(evidence)
    with progress.step("Fetching Colette's persona"):
        persona = persona_module.fetch(config, config.workspace, run_dir / "persona")
    base = interview_module.instructions(persona, config, day, args.kind, args.focus) + "\n" + interview_module.briefing(
        evidence, memory.previous_interviews(config.memory, day), memory.recent_journal(config.journal, day)
    )
    (run_dir / "prompt.md").write_text(base)

    model = with_events(provider, progress)

    def thinking(session):
        with progress.step("Colette is thinking"):
            return model(session)

    turns, results = interview_module.conduct(base, config, run_dir, thinking, _ask, _say, args.model)
    interview_module.save_transcript(run_dir, turns, config.interviewee)
    if not any(t.speaker == "interviewee" for t in turns):
        print("\nNo answers: no record written.", file=sys.stderr)
        return 0
    print(file=sys.stderr)
    text, unverified = interview_module.write_record(base, config, run_dir, thinking, turns, results, day, args.kind, persona, args.model)
    (run_dir / "record.md").write_text(text)
    for quote in unverified:
        print(f"warning: a quotation is not verbatim in the transcript: {quote[:100]!r}", file=sys.stderr)
    if args.dry_run or config.memory is None:
        print(text)
        print(f"Not saved in the memory ({'--dry-run' if args.dry_run else 'no [memory] path'}). Record: {run_dir / 'record.md'}", file=sys.stderr)
        return 0
    path = memory.save_record(config.memory, day, args.kind, text)
    passages = interview_module.public_passages(turns)
    if passages:
        memory.save_public_passages(path, passages)
    print(f"Record saved: {path}\nRead it, correct it, then commit it in the memory repository.", file=sys.stderr)
    return 0


def cmd_daily(args: argparse.Namespace) -> int:
    config = config_module.load()
    if args.persona_ref:
        config = dataclasses.replace(config, persona_ref=args.persona_ref)
    day = args.date or datetime.now(config.zone()).date()
    provider = providers.get(args.provider)
    run_dir = config.workspace / "runs" / f"daily-{day.isoformat()}-{datetime.now(UTC):%Y%m%dT%H%M%SZ}"
    run_dir.mkdir(parents=True)
    progress = Progress()
    with progress.step(f"Gathering the evidence of {day.isoformat()} from GitHub"):
        evidence = investigate.render(investigate.gather(config, day, note=progress.detail))
    with progress.step("Fetching Colette's persona"):
        persona = persona_module.fetch(config, config.workspace, run_dir / "persona")
    passages = memory.latest_public_passages(config.memory, day)
    print(f"{len(passages)} passage(s) marked public.", file=sys.stderr)
    model = with_events(provider, progress)

    def drafting(session):
        with progress.step("Colette is drafting the entry (a long prompt: one to three minutes)"):
            return model(session)

    proposal = journal_module.draft(config, persona, day, evidence, passages, drafting, run_dir, args.model)
    (run_dir / "entry.md").write_text(proposal.text)
    print(proposal.text)
    print(f"Summary: {proposal.summary}", file=sys.stderr)
    for problem in proposal.problems:
        print(f"problem: {problem}", file=sys.stderr)
    if proposal.problems:
        print(f"Not proposed: fix the problems. Draft: {run_dir / 'entry.md'}", file=sys.stderr)
        return 1
    if args.dry_run or not config.journal_pr:
        why = "--dry-run" if args.dry_run else "this assignment does not let Colette open pull requests ([journal] pull_request)"
        print(f"No pull request opened ({why}). Draft: {run_dir / 'entry.md'}", file=sys.stderr)
        return 0
    name = git_config("user.name", config.journal)
    email = git_config("user.email", config.journal)
    sandbox = config.workspace / "worktrees"
    sandbox.mkdir(parents=True, exist_ok=True)
    if config.account:
        token = publish.read_token(config)
        url = publish.open_pull_request(config, day, proposal, publish.GhAs(token, config), token, sandbox, name, email)
    else:
        url = journal_module.open_pull_request(config, day, proposal, github.run_gh, sandbox, name, email)
    print(f"Pull request: {url}", file=sys.stderr)
    return 0


def cmd_auth(args: argparse.Namespace) -> int:
    config = config_module.load()
    if not config.account:
        raise config_module.ConfigError("colette.toml: no [publication] account: pull requests go out under the author's identity")
    gh = publish.GhAs(publish.read_token(config), config)
    found = publish.problems(gh, config)
    for problem in found:
        print(f"problem: {problem}", file=sys.stderr)
    if found:
        return 1
    print(f"ok: {config.account}, scope public_repo only, no push access to {config.journal_repo}")
    return 0


def git_config(key: str, cwd) -> str:
    """The checkout's Git identity: the human stays the commit's author."""
    return shell.run_text(["git", "config", key], cwd=cwd).strip()


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        return {"investigate": cmd_investigate, "interview": cmd_interview, "daily": cmd_daily, "auth": cmd_auth}[args.command](args)
    except (config_module.ConfigError, CommandError, providers.ProviderError, publish.PublishError) as error:
        print(f"colette: {error}", file=sys.stderr)
        return 1
