import pytest

from colette import config


def test_loads_the_test_configuration():
    c = config.load()
    assert (c.organisation, c.persona, c.author, c.timezone) == ("Example", "example/team", "alice", "Europe/Paris")
    assert c.persona_dir == "colette" and c.memory is None


def test_sources_filter():
    c = config.load()
    assert c.covers("example/anything") and c.covers("Other/Kept")
    assert not c.covers("other/dropped")


def test_sources_are_required():
    # The logged-in gh account may see private repositories: never default to all.
    with pytest.raises(config.ConfigError, match=r"\[sources\] repos"):
        config.parse('[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n')


@pytest.mark.parametrize(
    "text, message",
    [
        ("not toml [", "not valid TOML"),
        ('[assignment]\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n', "organisation"),
        ('[assignment]\norganisation="x"\npersona="ab"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n', "owner/repo"),
        ('[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\ntimezone="Mars/Base"\n[sources]\nrepos=["a/*"]\n', "timezone"),
        ('[assignment]\norganisation="x"\npersona="a/b"\n[author]\ngithub="z"\n[sources]\nrepos=["a/*"]\n[privacy]\nforbidden=["("]\n', "forbidden"),
    ],
)
def test_invalid(text, message):
    with pytest.raises(config.ConfigError, match=message):
        config.parse(text)


def test_missing_file(monkeypatch, tmp_path):
    monkeypatch.setenv("COLETTE_CONFIG", str(tmp_path / "none.toml"))
    with pytest.raises(config.ConfigError, match="No configuration"):
        config.load()
