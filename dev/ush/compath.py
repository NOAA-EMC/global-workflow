#!/usr/bin/env python3
"""Development replacement for NCO prod_util ``compath.py``.

Resolves NCO-style COM path specifications (``<envir>/[com/]<model>/<ver>``)
to local development directories on non-WCOSS2 / development machines using
standard global-workflow environment variables (``ROTDIR``, ``DMPDIR``,
``IODADIR``, ``COMROOT``, ``NET``) or explicit CLI overrides.

Example
-------
.. code-block:: console

    $ DMPDIR=/scratch/dmp compath.py prod/obsproc/v1.2
    /scratch/dmp
"""

from argparse import ArgumentParser
import os
import sys


def parse_com_spec(com_spec: str) -> tuple[str, str, str]:
    """Parse ``<envir>/[com/]<model>/<ver>`` into ``(envir, model, version)``."""
    parts = [p for p in com_spec.strip().split("/") if p]
    if len(parts) == 4 and parts[1] == "com":
        return parts[0], parts[2], parts[3]
    if len(parts) == 3:
        return parts[0], parts[1], parts[2]
    raise ValueError(
        f"Invalid compath specification '{com_spec}'. "
        "Expected '<envir>/<model>/<ver>' or '<envir>/com/<model>/<ver>'."
    )


def resolve_compath(
    com_spec: str,
    env: dict[str, str] | None = None,
    *,
    rotdir: str | None = None,
    dmpdir: str | None = None,
    iodadir: str | None = None,
    comroot: str | None = None,
    net: str | None = None,
) -> str:
    """Resolve an NCO COM specification string to a development path.

    Parameters
    ----------
    com_spec : str
        Relative COM path specification such as ``prod/obsproc/v1.2`` or
        ``prod/com/gfs/v17.0``.
    env : dict[str, str], optional
        Environment mapping (defaults to ``os.environ``).
    rotdir, dmpdir, iodadir, comroot, net : str, optional
        Explicit overrides taking precedence over environment variables.

    Returns
    -------
    str
        Resolved directory path on the development filesystem.
    """
    environ = os.environ if env is None else env
    _envir, model, version = parse_com_spec(com_spec)
    model_lower = model.lower()
    model_upper = model.upper()

    # 1. Explicit per-model root override (e.g., COM_OBSPROC_ROOT, COM_GFS_ROOT)
    model_override = environ.get(f"COM_{model_upper}_ROOT", "").strip()
    if model_override:
        return model_override

    eff_rotdir = (rotdir if rotdir is not None else environ.get("ROTDIR", "")).strip()
    eff_dmpdir = (dmpdir if dmpdir is not None else environ.get("DMPDIR", "")).strip()
    eff_iodadir = (iodadir if iodadir is not None else environ.get("IODADIR", "")).strip()
    eff_comroot = (comroot if comroot is not None else environ.get("COMROOT", "")).strip()
    eff_net = (net if net is not None else environ.get("NET", "")).strip().lower()
    use_iodadir = environ.get("USE_IODADIR", "YES").strip().upper() == "YES"

    # 2. Active experiment ROTDIR when model matches NET (e.g., JGLOBAL_FSM)
    if eff_rotdir and eff_net and model_lower == eff_net:
        return eff_rotdir

    # 3. Observation / ocean dump directories
    if model_lower in {"obsproc", "rtofs"}:
        if eff_dmpdir:
            return eff_dmpdir
        if eff_comroot:
            return os.path.join(eff_comroot, model, version)

    if model_lower == "obsforge":
        if use_iodadir and eff_iodadir:
            return eff_iodadir
        if eff_dmpdir:
            return eff_dmpdir
        if eff_comroot:
            return os.path.join(eff_comroot, model, version)

    # 4. General COMROOT / COMPATH_ROOT / DMPDIR fallback
    base_root = next(
        (
            root
            for root in (
                eff_comroot,
                environ.get("COMPATH_ROOT", "").strip(),
                eff_dmpdir,
                eff_rotdir,
            )
            if root
        ),
        "",
    )
    if not base_root:
        raise RuntimeError(
            f"Unable to resolve '{com_spec}': set ROTDIR, DMPDIR, IODADIR, "
            "COMROOT, or COMPATH_ROOT in the environment."
        )

    # If base_root is a flat dump/rotdir without a model/version hierarchy,
    # return <base_root>/<model>/<version> under COMROOT/COMPATH_ROOT, or base_root for DMPDIR.
    if eff_comroot or environ.get("COMPATH_ROOT", "").strip():
        return os.path.join(base_root, model, version)
    return base_root


def main(argv: list[str] | None = None) -> int:
    parser = ArgumentParser(
        description="Resolve NCO-style COM paths on development machines."
    )
    parser.add_argument(
        "com_spec",
        help="COM specification formatted as <envir>/[com/]<model>/<ver>",
    )
    parser.add_argument("--rotdir", default=None, help="Override ROTDIR")
    parser.add_argument("--dmpdir", default=None, help="Override DMPDIR")
    parser.add_argument("--iodadir", default=None, help="Override IODADIR")
    parser.add_argument("--comroot", default=None, help="Override COMROOT")
    parser.add_argument("--net", default=None, help="Override NET")
    args = parser.parse_args(argv)

    try:
        resolved = resolve_compath(
            args.com_spec,
            rotdir=args.rotdir,
            dmpdir=args.dmpdir,
            iodadir=args.iodadir,
            comroot=args.comroot,
            net=args.net,
        )
    except (ValueError, RuntimeError) as exc:
        print(f"FATAL ERROR: {exc}", file=sys.stderr)
        return 1

    print(resolved)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
