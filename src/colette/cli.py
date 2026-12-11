"""The `colette` command line."""

import argparse
import sys
from datetime import date, datetime

from colette import config as config_module
from colette import investigate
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
    return parser


def cmd_investigate(args: argparse.Namespace) -> int:
    config = config_module.load()
    day = args.date or datetime.now(config.zone()).date()
    print(investigate.render(investigate.gather(config, day)))
    return 0


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        return {"investigate": cmd_investigate}[args.command](args)
    except (config_module.ConfigError, CommandError) as error:
        print(f"colette: {error}", file=sys.stderr)
        return 1
