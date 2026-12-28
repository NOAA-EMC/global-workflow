"""Unit tests for dev/ush/compath.py."""

import os
import subprocess
import sys

import pytest

REPO_ROOT = os.path.abspath(
    os.path.join(os.path.dirname(__file__), "..", "..", "..", "..")
)
DEV_USH = os.path.join(REPO_ROOT, "dev", "ush")
COMPATH_SCRIPT = os.path.join(DEV_USH, "compath.py")
if DEV_USH not in sys.path:
    sys.path.insert(0, DEV_USH)

import compath  # noqa: E402


def test_parse_com_spec_standard_and_com_prefix():
    assert compath.parse_com_spec("prod/obsproc/v1.2") == ("prod", "obsproc", "v1.2")
    assert compath.parse_com_spec("prod/com/gfs/v17.0") == ("prod", "gfs", "v17.0")
    with pytest.raises(ValueError):
        compath.parse_com_spec("invalid/spec")


def test_resolve_obsproc_and_rtofs_use_dmpdir():
    env = {"DMPDIR": "/scratch/dmp"}
    assert compath.resolve_compath("prod/obsproc/v1.2", env=env) == "/scratch/dmp"
    assert compath.resolve_compath("prod/rtofs/v2.4", env=env) == "/scratch/dmp"


def test_resolve_obsforge_uses_iodadir_when_enabled():
    env = {"DMPDIR": "/scratch/dmp", "IODADIR": "/scratch/ioda", "USE_IODADIR": "YES"}
    assert compath.resolve_compath("prod/obsforge/v1.0", env=env) == "/scratch/ioda"

    env_disabled = {"DMPDIR": "/scratch/dmp", "IODADIR": "/scratch/ioda", "USE_IODADIR": "NO"}
    assert compath.resolve_compath("prod/obsforge/v1.0", env=env_disabled) == "/scratch/dmp"


def test_resolve_active_net_uses_rotdir():
    env = {"ROTDIR": "/scratch/comroot/pslot", "NET": "gcafs", "DMPDIR": "/scratch/dmp"}
    assert compath.resolve_compath("prod/gcafs/v1.0", env=env) == "/scratch/comroot/pslot"


def test_resolve_model_override_and_comroot_fallback():
    env = {"COM_TCVITAL_ROOT": "/custom/tcvitals", "COMROOT": "/scratch/com"}
    assert compath.resolve_compath("prod/com/gfs/v17.0", env=env) == "/scratch/com/gfs/v17.0"
    assert compath.resolve_compath("prod/tcvital/v1.0", env=env) == "/custom/tcvitals"


def test_cli_execution():
    env = os.environ.copy()
    env["DMPDIR"] = "/tmp/test_dmpdir"
    res = subprocess.run(
        [sys.executable, COMPATH_SCRIPT, "prod/obsproc/v1.2"],
        env=env,
        capture_output=True,
        text=True,
        check=True,
    )
    assert res.stdout.strip() == "/tmp/test_dmpdir"
