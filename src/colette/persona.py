"""Fetch Colette's persona from its repository, at a recorded commit.

Who Colette is (her principles, methods and formats) is public and lives
in a persona repository (`colette.toml`: `[assignment] persona`). A
session uses a copy of the files at one commit, so that the interview
record can say which revision of the methodology was used.
"""

from dataclasses import dataclass
from pathlib import Path

from colette import git
from colette.config import Config

# What every session reads, relative to the persona directory.
CORE_FILES = ["README.md", "principles.md"]


@dataclass(frozen=True)
class Persona:
    root: Path  # the persona directory, holding README.md, methods/, ...
    sha: str  # the persona repository's commit

    def read(self, relative: str) -> str:
        return (self.root / relative).read_text().strip()


def fetch(config: Config, workspace: Path, dest: Path) -> Persona:
    """Copy the persona's files at `persona_ref` into `dest`."""
    owner, repo = config.persona.split("/")
    mirror = git.ensure_mirror(workspace / "mirrors" / owner / f"{repo}.git")
    sha = git.fetch(mirror, f"https://github.com/{config.persona}.git", config.persona_ref, f"refs/persona/{config.persona_ref}")
    git.extract(mirror, sha, [config.persona_dir], dest)
    return Persona(dest / config.persona_dir, sha)
