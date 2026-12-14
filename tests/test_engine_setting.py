import os
import sys

import pytest

import app as app_module
from app import (
    DIRECTION_ENV,
    ENGINE_ENV,
    ENGINES,
    LANDCOVER_ENGINE_ENV,
    _setting,
    selected_engine,
)


@pytest.fixture
def commands(monkeypatch):
    """The command lines the job handlers hand to the job runner."""
    seen = []
    monkeypatch.setattr(app_module.os, "makedirs", lambda *args, **kwargs: None)
    monkeypatch.setattr(app_module.job_runner, "tracked_subprocess", seen.append)
    monkeypatch.delenv(ENGINE_ENV, raising=False)
    monkeypatch.delenv(DIRECTION_ENV, raising=False)
    monkeypatch.delenv(LANDCOVER_ENGINE_ENV, raising=False)
    return seen


def _coverage(**kwargs):
    app_module.run_coverage_analysis(
        "RWA", 180, "w_x", gadm_level=2, capacity_column="beds", **kwargs
    )


def test_default_engine_is_the_r_scripts(commands):
    _coverage()
    app_module.run_accessibility_analysis("RWA", "w_x")
    src = app_module.job_runner.source_path
    assert commands[0][:2] == ["Rscript", os.path.join(src, "geoCoverageAnalysis.R")]
    assert commands[1][:2] == ["Rscript", os.path.join(src, "accessibilityAnalysis.R")]


def test_native_engine_takes_the_same_options(commands, monkeypatch):
    _coverage()
    app_module.run_accessibility_analysis("RWA", "w_x")
    monkeypatch.setenv(ENGINE_ENV, "native")
    _coverage()
    app_module.run_accessibility_analysis("RWA", "w_x")
    launcher = os.path.join(app_module.job_runner.source_path, "run_native.py")
    assert commands[2][:3] == [sys.executable, launcher, "coverage"]
    assert commands[3][:3] == [sys.executable, launcher, "accessibility"]
    assert commands[2][3:] == commands[0][2:]
    assert commands[3][3:] == commands[1][2:]


@pytest.mark.parametrize(
    "options", [{"knights_move": True}, {"anisotropic": False}], ids=str
)
def test_native_engine_leaves_what_it_does_not_do_to_r(commands, monkeypatch, options):
    monkeypatch.setenv(ENGINE_ENV, "native")
    _coverage(**options)
    app_module.run_accessibility_analysis("RWA", **options)
    assert [c[0] for c in commands] == ["Rscript", "Rscript"]
    assert selected_engine(**options) == "grass"


def test_coverage_direction(commands, monkeypatch):
    _coverage()
    monkeypatch.setenv(DIRECTION_ENV, "from")
    _coverage()
    app_module.run_accessibility_analysis("RWA")
    assert commands[0][commands[0].index("--direction") + 1] == "to"
    assert commands[1][commands[1].index("--direction") + 1] == "from"
    assert "--direction" not in commands[2]


def test_setting_reads_case_and_blanks(monkeypatch):
    monkeypatch.setenv(ENGINE_ENV, " Native ")
    assert selected_engine() == "native"
    monkeypatch.setenv(ENGINE_ENV, "")
    assert selected_engine() == "grass"


def test_unknown_setting_is_refused(monkeypatch):
    monkeypatch.setenv(ENGINE_ENV, "fast")
    with pytest.raises(ValueError, match=ENGINE_ENV):
        selected_engine()
    monkeypatch.setenv(DIRECTION_ENV, "toHF")
    with pytest.raises(ValueError, match=DIRECTION_ENV):
        _setting(DIRECTION_ENV, app_module.DIRECTIONS)


def test_land_cover_merge_has_its_own_setting(commands, monkeypatch):
    src = app_module.job_runner.source_path
    launcher = os.path.join(src, "run_native.py")
    app_module.run_merge_landcover("RWA")
    monkeypatch.setenv(ENGINE_ENV, "native")
    app_module.run_merge_landcover("RWA")
    monkeypatch.setenv(LANDCOVER_ENGINE_ENV, "native")
    app_module.run_merge_landcover("RWA", skip_rivers=True, skip_artifacts=True)
    app_module.run_merge_landcover("RWA")
    assert commands[0][:2] == ["Rscript", os.path.join(src, "mergeLandCover.R")]
    assert commands[1] == commands[0]
    assert commands[3][:3] == [sys.executable, launcher, "landcover"]
    assert commands[3][3:] == commands[0][2:]
    assert "--clean-bridges" in commands[3]
    assert "--clean-bridges" not in commands[2]
    assert commands[2][commands[2].index("--b1") + 1] == "null"


def test_unknown_land_cover_setting_is_refused(monkeypatch):
    monkeypatch.setenv(LANDCOVER_ENGINE_ENV, "gdal")
    with pytest.raises(ValueError, match=LANDCOVER_ENGINE_ENV):
        _setting(LANDCOVER_ENGINE_ENV, ENGINES)
