"""An AI technical editor and chronicler.

The command line interface lives in `colette.cli`. Each module does one
thing:

- `colette.config`: the assignment, from `colette.toml`.
- `colette.github`: read a person's public activity through the GitHub CLI (`gh`).
- `colette.investigate`: gather and render the evidence of a day.
- `colette.shell`: run external commands.
"""
