import pytest

from colette import cli


def test_bad_date_is_a_usage_error(capsys):
    with pytest.raises(SystemExit) as stop:
        cli.main(["investigate", "--date", "yesterday"])
    assert stop.value.code == 2
    assert "YYYY-MM-DD" in capsys.readouterr().err


def test_missing_configuration_is_reported(monkeypatch, tmp_path, capsys):
    monkeypatch.setenv("COLETTE_CONFIG", str(tmp_path / "none.toml"))
    assert cli.main(["investigate"]) == 1
    assert "No configuration" in capsys.readouterr().err
