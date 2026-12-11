"""An AI technical editor and chronicler.

The command line interface lives in `colette.cli`. Each module does one
thing:

- `colette.config`: the assignment, from `colette.toml`.
- `colette.git`, `colette.persona`: fetch the persona's files at a commit.
- `colette.providers`: run one model session (Codex so far).
- `colette.interview`: the conversation, turn by turn, and the record.
- `colette.journal`: draft a day's entry, check it, propose it as a pull request.
- `colette.publish`: open a pull request from Colette's own GitHub account, through a fork.
- `colette.memory`: read past interviews and the journal; save a record.
- `colette.github`: read a person's public activity through the GitHub CLI (`gh`).
- `colette.investigate`: gather and render the evidence of a day.
- `colette.shell`: run external commands.
"""
