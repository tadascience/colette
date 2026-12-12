"""The `colette` command line."""

import argparse
import dataclasses
import sys
import textwrap
from pathlib import Path
from datetime import UTC, date, datetime

from colette import config as config_module
from colette import github, shell
from colette import interview as interview_module
from colette import rene as rene_module
from colette import investigate, journal as journal_module, memory, persona as persona_module, providers, publish
from colette.progress import Progress, with_events
from colette.terminal import Style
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
    iv.add_argument("--no-after", action="store_true", help="save the record only: do not commit it or draft the journal entry, whatever the assignment says")

    daily = commands.add_parser("daily", help="draft the day's journal entry, and propose it as a pull request if the assignment allows")
    daily.add_argument("--date", type=_day, help="the day, YYYY-MM-DD (default: today on the author's calendar)")
    daily.add_argument("--provider", default="codex", help="who runs Colette (default and only one so far: codex)")
    daily.add_argument("--model", help="model to use (default: the provider's)")
    daily.add_argument("--persona-ref", help="branch of the persona repository")
    daily.add_argument("--dry-run", action="store_true", help="show the draft and its checks; open no pull request")

    note = commands.add_parser("note", help="write the private note of René's runs of a day into the memory")
    note.add_argument("--date", type=_day, help="the day, YYYY-MM-DD (default: today on the author's calendar)")
    note.add_argument("--dry-run", action="store_true", help="show the note without saving it")

    commands.add_parser("auth", help="check Colette's GitHub account and token, without publishing")
    return parser


def cmd_investigate(args: argparse.Namespace) -> int:
    config = config_module.load()
    day = args.date or datetime.now(config.zone()).date()
    print(investigate.render(investigate.gather(config, day)))
    return 0


def _ask() -> str | None:
    try:
        return input("\n" + Style().prompt("› ", "bold", "pink"))
    except EOFError:
        return None


def _say(text: str) -> None:
    """Colette's message: her name in pink, then the words, wrapped."""
    style = Style()
    print()
    first = True
    for paragraph in text.split("\n"):
        if not paragraph.strip():
            print()
            continue
        lead = "Colette › " if first else " " * len("Colette › ")
        wrapped = textwrap.fill(paragraph, width=88, initial_indent=lead, subsequent_indent=" " * len(lead))
        if first:
            wrapped = style.name() + style(" ›", "pink") + wrapped[len("Colette ›"):]
        print(wrapped)
        first = False


def _retry(error: providers.ProviderError) -> bool:
    """A turn failed: say why, and ask whether to try it again."""
    print(f"\n{Style(sys.stderr)('colette:', 'bold', 'red')} {error}", file=sys.stderr)
    try:
        return input("Try this turn again? [Y/n] ").strip().lower() in ("", "y", "yes")
    except EOFError:
        return False


def banner(what: str, day: date, hint: str = "") -> None:
    """The opening line of a command, on standard error."""
    style = Style(sys.stderr)
    print(f"{style.emoji('✨')}{style('Colette', 'bold', 'pink')} {style(f'· {what} · {day.isoformat()}', 'dim')}", file=sys.stderr)
    if hint:
        print(style(hint, "dim"), file=sys.stderr)


def cmd_interview(args: argparse.Namespace) -> int:
    config = config_module.load()
    if args.persona_ref:
        config = dataclasses.replace(config, persona_ref=args.persona_ref)
    day = args.date or datetime.now(config.zone()).date()
    provider = providers.get(args.provider)

    run_dir = config.workspace / "runs" / f"interview-{day.isoformat()}-{datetime.now(UTC):%Y%m%dT%H%M%SZ}"
    run_dir.mkdir(parents=True)
    banner(
        f"{args.kind} interview", day,
        f"Start an answer with /public, /internal or /off to mark it (unmarked: {config.default_mark}). /end stops.",
    )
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

    try:
        turns, results = interview_module.conduct(base, config, run_dir, thinking, _ask, _say, args.model, _retry)
    except (providers.ProviderError, KeyboardInterrupt) as error:
        if (run_dir / "transcript.md").exists():
            print(f"\nInterview interrupted. The transcript so far: {run_dir / 'transcript.md'}", file=sys.stderr)
        if isinstance(error, KeyboardInterrupt):
            return 130  # the shell's convention for Ctrl-C
        raise
    writing = lambda session: _step(progress, "Colette is writing up the record", model, session)  # noqa: E731
    if not any(t.speaker == "interviewee" for t in turns):
        print(Style(sys.stderr)("\nNo answers: no record written.", "dim"), file=sys.stderr)
        return 0
    print(file=sys.stderr)
    text, unverified = interview_module.write_record(base, config, run_dir, writing, turns, results, day, args.kind, persona, args.model)
    (run_dir / "record.md").write_text(text)
    for quote in unverified:
        print(Style(sys.stderr)(f"warning: a quotation is not verbatim in the transcript: {quote[:100]!r}", "yellow"), file=sys.stderr)
    if args.dry_run or config.memory is None:
        print(text)
        print(Style(sys.stderr)(f"Not saved in the memory ({'--dry-run' if args.dry_run else 'no [memory] path'}). Record: {run_dir / 'record.md'}", "dim"), file=sys.stderr)
        return 0
    path = memory.save_record(config.memory, day, args.kind, text)
    passages = interview_module.public_passages(turns, config.default_mark)
    if passages:
        memory.save_public_passages(path, passages)
    style = Style(sys.stderr)
    print(f"\n{style.emoji('🎉')}{style('Record saved:', 'bold', 'green')} {path}", file=sys.stderr)
    return after_interview(config, args, day, path, results)


def _step(progress, label: str, provider, session):
    with progress.step(label):
        return provider(session)


def write_day_note(config, day: date) -> Path | None:
    """The private day note of René's runs, written into the memory; None when it is not wanted."""
    if not (config.rene_log and config.memory):
        return None
    return memory.save_day_note(config.memory, day, rene_module.render_private_note(config, day, rene_module.private_day(config, day)))


def cmd_note(args: argparse.Namespace) -> int:
    config = config_module.load()
    if not config.rene_log:
        raise config_module.ConfigError("colette.toml: the day note needs [sources] rene_log = true")
    day = args.date or datetime.now(config.zone()).date()
    text = rene_module.render_private_note(config, day, rene_module.private_day(config, day))
    if args.dry_run or config.memory is None:
        print(text)
        return 0
    path = memory.save_day_note(config.memory, day, text)
    style = Style(sys.stderr)
    print(f"{style.emoji('📝')}{style('Day note saved:', 'bold', 'green')} {path}", file=sys.stderr)
    return commit_files(config, [path], f"René's runs of {day.isoformat()}\n", style)


def commit_files(config, files: list[Path], message: str, style: Style) -> int:
    """Commit (and push) files in the memory, as the assignment says."""
    if not config.commit_memory:
        return 0
    try:
        sha = memory.commit_record(config.memory, files, message)
        print(f"{style('✓', 'bold', 'green')} Committed in the memory repository ({sha}).", file=sys.stderr)
        if config.push_memory:
            where = memory.push_record(config.memory)
            print(f"{style('✓', 'bold', 'green')} Pushed to {where} (private).", file=sys.stderr)
    except CommandError as error:
        print(f"{style('✗', 'bold', 'red')} Could not commit or push: {error}", file=sys.stderr)
        return 1
    return 0


def after_interview(config, args, day: date, record, results) -> int:
    """What the assignment wants once a record is saved: commit it, then draft the journal entry."""
    style = Style(sys.stderr)
    if args.no_after:
        print(style("Read it, correct it, then commit it in the memory repository.", "dim"), file=sys.stderr)
        return 0
    files = [record, memory.public_sidecar(record)]
    note = write_day_note(config, day)
    if note:
        files.append(note)
        print(f"{style('✓', 'bold', 'green')} René's runs of the day noted: {note}", file=sys.stderr)
    if config.commit_memory:
        trailer = providers.TRAILERS.get(results[0].provider) if results else None
        message = f"Interview {day.isoformat()}: {args.kind}\n" + (f"\nCo-authored-by: {trailer}\n" if trailer else "")
        if commit_files(config, files, message, style):
            return 1
    else:
        print(style("Read it, correct it, then commit it in the memory repository.", "dim"), file=sys.stderr)
    if config.after_interview == "daily":
        print(file=sys.stderr)
        daily = argparse.Namespace(date=day, provider=args.provider, model=args.model, persona_ref=args.persona_ref, dry_run=False)
        return cmd_daily(daily)
    return 0


def cmd_daily(args: argparse.Namespace) -> int:
    config = config_module.load()
    if args.persona_ref:
        config = dataclasses.replace(config, persona_ref=args.persona_ref)
    day = args.date or datetime.now(config.zone()).date()
    provider = providers.get(args.provider)
    run_dir = config.workspace / "runs" / f"daily-{day.isoformat()}-{datetime.now(UTC):%Y%m%dT%H%M%SZ}"
    run_dir.mkdir(parents=True)
    banner("daily entry", day)
    progress = Progress()
    with progress.step(f"Gathering the evidence of {day.isoformat()} from GitHub"):
        evidence = investigate.render(investigate.gather(config, day, note=progress.detail))
    with progress.step("Fetching Colette's persona"):
        persona = persona_module.fetch(config, config.workspace, run_dir / "persona")
    passages = memory.latest_public_passages(config.memory, day)
    print(Style(sys.stderr)(f"{len(passages)} interview passage(s) cleared for the journal.", "dim"), file=sys.stderr)
    model = with_events(provider, progress)

    def drafting(session):
        with progress.step("Colette is drafting the entry (a long prompt: one to three minutes)"):
            return model(session)

    proposal = journal_module.draft(config, persona, day, evidence, passages, drafting, run_dir, args.model)
    (run_dir / "entry.md").write_text(proposal.text)
    style = Style(sys.stderr)
    print(f"{style('Summary:', 'bold', 'pink')} {proposal.summary}", file=sys.stderr)
    for problem in proposal.problems:
        print(f"{style('✗ problem:', 'bold', 'red')} {problem}", file=sys.stderr)
    if proposal.problems:
        print(proposal.text)
        print(style(f"Not proposed: fix the problems. Draft: {run_dir / 'entry.md'}", "dim"), file=sys.stderr)
        return 1
    if args.dry_run or not config.journal_pr:
        print(proposal.text)  # the draft is shown only when no pull request carries it
        why = "--dry-run" if args.dry_run else "this assignment does not let Colette open pull requests ([journal] pull_request)"
        print(style(f"No pull request opened ({why}). Draft: {run_dir / 'entry.md'}", "dim"), file=sys.stderr)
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
    print(f"\n{style.emoji('🎉')}{style('Pull request:', 'bold', 'green')} {style.link(url)}", file=sys.stderr)
    return 0


def cmd_auth(args: argparse.Namespace) -> int:
    config = config_module.load()
    if not config.account:
        raise config_module.ConfigError("colette.toml: no [publication] account: pull requests go out under the author's identity")
    gh = publish.GhAs(publish.read_token(config), config)
    found = publish.problems(gh, config)
    style = Style(sys.stderr)
    for problem in found:
        print(f"{style('✗ problem:', 'bold', 'red')} {problem}", file=sys.stderr)
    if found:
        return 1
    print(f"{style('✓ ok:', 'bold', 'green')} {config.account}, scope public_repo only, no push access to {config.journal_repo}", file=sys.stderr)
    return 0


def git_config(key: str, cwd) -> str:
    """The checkout's Git identity: the human stays the commit's author."""
    return shell.run_text(["git", "config", key], cwd=cwd).strip()


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        return {"investigate": cmd_investigate, "interview": cmd_interview, "daily": cmd_daily, "auth": cmd_auth, "note": cmd_note}[args.command](args)
    except (config_module.ConfigError, CommandError, providers.ProviderError, publish.PublishError) as error:
        style = Style(sys.stderr)
        print(f"{style('colette:', 'bold', 'red')} {error}", file=sys.stderr)
        return 1
