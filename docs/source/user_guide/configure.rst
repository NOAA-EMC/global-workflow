=============
Configure Run
=============

The GW configs contain switches that change how the system runs. Many defaults are set initially. Users wishing to run with different settings should adjust their $EXPDIR configs and then rerun the ``setup_workflow.py`` script since some configuration settings/switches change the workflow/xml ("Adjusts XML" column value is "YES").

+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| Switch           | What                             | Default       | Adjusts XML | More Details                                      |
+==================+==================================+===============+=============+===================================================+
| APP              | Model application                | ATM           | YES         | See case block in config.base for options         |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DEBUG_POSTSCRIPT | Debug option for PBS scheduler   | NO            | YES         | Sets debug=true for additional logging            |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DOIAU            | Enable 4DIAU for control         | YES           | NO          | Turned off for cold-start first half cycle        |
|                  | with 3 increments                |               |             |                                                   |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DOHYBVAR         | Run EnKF                         | YES           | YES         | Don't recommend turning off                       |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DONST            | Run NSST                         | YES           | NO          | If YES, turns on NSST in anal/fcst steps, and     |
|                  |                                  |               |             | turn off rtgsst                                   |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_AWIPS         | Run jobs to produce AWIPS        | NO            | YES         | downstream processing, ops only                   |
|                  | products                         |               |             |                                                   |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_BUFRSND       | Run job to produce BUFR          | NO            | YES         | downstream processing                             |
|                  | sounding products                |               |             |                                                   |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_GEMPAK        | Run job to produce GEMPAK        | NO            | YES         | downstream processing, ops only                   |
|                  | products                         |               |             |                                                   |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_FIT2OBS       | Run FIT2OBS job                  | YES           | YES         | Whether to run the FIT2OBS job                    |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_TRACKER       | Run tracker job                  | YES           | YES         | Whether to run the tracker job                    |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_GENESIS       | Run genesis job                  | YES           | YES         | Whether to run the genesis job                    |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_GENESIS_FSU   | Run FSU genesis job              | YES           | YES         | Whether to run the FSU genesis job                |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_VERFOZN       | Run GSI monitor ozone job        | YES           | YES         | Whether to run the GSI monitor ozone job          |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_VERFRAD       | Run GSI monitor radiance job     | YES           | YES         | Whether to run the GSI monitor radiance job       |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_VMINMON       | Run GSI monitor minimization job | YES           | YES         | Whether to run the GSI monitor minimization job   |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_ANLSTAT       | Run analysis statistics job      | NO            | YES         | Whether to run the analysis statistics job.       |
|                  |                                  |               |             | Automatically set to YES for JEDI-based           |
|                  |                                  |               |             | experiments (DO_JEDIATMVAR, DO_AERO,              |
|                  |                                  |               |             | DO_JEDIOCNVAR, or DO_JEDISNOWDA).                 |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_GSI_ANLSTAT   | Run GSI analysis statistics job  | NO            | NO          | Whether to include GSI-based atmospheric analysis |
|                  |                                  |               |             | statistics when running the anlstat job. Only     |
|                  |                                  |               |             | relevant when DO_ANLSTAT=YES and using GSI (not   |
|                  |                                  |               |             | JEDI) for atmospheric data assimilation.          |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_METP          | Run METplus jobs                 | YES           | YES         | One cycle spinup                                  |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| EXP_WARM_START   | Is experiment starting warm      | .false.       | NO          | Impacts IAU settings for initial cycle. Can also  |
|                  | (.true.) or cold (.false)?       |               |             | be set when running ``setup_expt.py`` script with |
|                  |                                  |               |             | the ``--start`` flag (e.g. ``--start warm``)      |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| DO_ARCHCOM       | Archive COM                      | YES/NO        | YES         | Whether to archive the COM structure.  Defaults   |
|                  |                                  |               |             | are machine-specific.                             |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| ARCHCOM_TO       | Where to archive COM             | hpss, local,  | YES         | If DO_ARCHCOM is YES, then this variable indicates|
|                  |                                  | or globus_hpss|             | where the COM structure tarballs should be saved. |
|                  |                                  |               |             | Choices are 'hpss', 'local', or 'globus_hpss'.    |
|                  |                                  |               |             | HPSS archiving requires a direct connection.      |
|                  |                                  |               |             | Globus-HPSS archiving uses Mercury as a server to |
|                  |                                  |               |             | archiving to HPSS.  This is currently only        |
|                  |                                  |               |             | supported on Hercules.  Defaults are machine      |
|                  |                                  |               |             | specific.                                         |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| ARCH_1P00        | Archive 1.0 degree GRIB2         | NO            | NO          | If YES, 1.0 degree GFS/GDAS pressure GRIB2        |
|                  | products to the ARCDIR           |               |             | products are created and copied to the ARCDIR     |
|                  |                                  |               |             | instead of the 0.25 degree products. Saves disk   |
|                  |                                  |               |             | space.                                            |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| ARCH_EXPDIR      | Archive the EXPDIR               | NO            | NO          | Whether to create a tarball of the EXPDIR.        |
|                  |                                  |               |             | ARCH_HASHES and ARCH_DIFFS generate text files    |
|                  |                                  |               |             | of git output that are archived with the EXPDIR.  |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| QUILTING         | Use I/O quilting                 | .true.        | NO          | If .true. choose OUTPUT_GRID as cubed_sphere_grid |
|                  |                                  |               |             | in netcdf or gaussian_grid                        |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| CAT_MPMD_LOGS    | Write MPMD logs back to the      | YES           | NO          | If YES, the contents of the MPMD logs will be     |
|                  | parent log.                      |               |             | written to the parent log file.                   |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| WRITE_DOPOST     | Run inline post                  | .true.        | NO          | If .true. produces master post output in forecast |
|                  |                                  |               |             | job                                               |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| USE_BUILD_GSINFO | Build the GSI info files         | YES           | NO          | If YES, the GSI analysis jobs will build the      |
|                  |                                  |               |             | satinfo, cnvinfo, and ozinfo files dynamically.   |
|                  |                                  |               |             | If NO, static versions located in the GSI FIX     |
|                  |                                  |               |             | directory will be used.                           |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+
| FCST_BREAKPOINTS | Intermediate forecast stop hours | "" (GFS/GCAFS,| NO          | Comma-separated list of intermediate forecast     |
|                  | for segmented forecast runs      | "48" SFS/GEFS)|             | hours (e.g., ``120,240``) where the forecast      |
|                  |                                  |               |             | stops and resumes in segments via ``breakpnts``   |
|                  |                                  |               |             | and ``FCST_SEGMENTS`` in ``config.base``.         |
+------------------+----------------------------------+---------------+-------------+---------------------------------------------------+

^^^^^^^^^^^^^^^^^^^^^^^^^^^
Running Forecast Segments
^^^^^^^^^^^^^^^^^^^^^^^^^^^

Long forecasts (such as multi-month SFS runs or high-resolution experiments that exceed a single batch job wallclock limit) can be split into sequential forecast segments using the ``FCST_BREAKPOINTS`` / ``breakpnts`` mechanism in ``config.base``.

In ``config.base`` (rendered from ``dev/parm/config/<net>/config.base.j2``), ``FCST_BREAKPOINTS`` populates ``breakpnts``, which builds the comma-separated ``FCST_SEGMENTS`` list bounded by ``FHMIN_GFS`` and ``FHMAX_GFS``::

  breakpnts="{{ FCST_BREAKPOINTS }}"
  export FCST_SEGMENTS="${FHMIN_GFS},${breakpnts:+${breakpnts},}${FHMAX_GFS}"

When ``FCST_BREAKPOINTS`` is empty (the default for GFS and GCAFS; SFS and GEFS default to ``"48"``), ``FCST_SEGMENTS`` evaluates to ``${FHMIN_GFS},${FHMAX_GFS}`` and the forecast runs in a single segment. When intermediate forecast hours are provided, the forecast stops at each breakpoint, writes restart files, and resumes the next segment from those restarts until reaching ``FHMAX_GFS``.

To configure forecast segments for an experiment:

1. **Via the experiment YAML (recommended):** Set ``FCST_BREAKPOINTS`` under the ``base`` section of the YAML file passed to ``setup_expt.py --yaml`` (or in a custom case YAML)::

     defaults:
       !INC {{ HOMEglobal }}/dev/parm/config/sfs/yaml/defaults.yaml
     base:
       FHMAX_GFS: 720
       FCST_BREAKPOINTS: "240,480"

2. **Via ``$EXPDIR/config.base``:** Set ``breakpnts`` directly in ``$EXPDIR/config.base`` (for example, ``breakpnts="240,480"``), ensuring each breakpoint aligns with a valid restart output interval (``RESTART_INTERVAL`` in ``config.fcst``).

^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Custom MOM6 and CICE6 input template paths
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

During workflow installation ``link_workflow.sh`` stages the MOM6 and CICE6
input templates from ``sorc/ufs_model.fd/tests/parm`` into ``${PARMglobal}/ufs``.
The variables described in this section let an experiment take those templates from
a different directory as an optional override. Note that using these variables
leaves the corresponding templates staged in ``${PARMglobal}/ufs`` intact, but
unused.

Their defaults live in the ``ocn`` and ``ice`` sections of each net's
``yaml/defaults.yaml``, which is also where you can see the stock paths.

``MOM6_INPUT_TEMPLATE`` (``config.ocn``)
  Full path to the ``MOM_input`` template. Note that the default follows the
  ``MOM_input_<OCNRES>.IN`` pattern, e.g. ``MOM_input_025.IN``, but the override
  file may have any name.

``MOM6_DATA_TABLE_TEMPLATE`` (``config.ocn``)
  Full path to the ``data_table`` template.

``CICE_TEMPLATE`` (``config.ice``)
  Full path to the ``ice_in`` template.

Set them in the YAML passed to ``setup_expt.py --yaml``, under the section named
for the config that owns each one (see below example). That YAML must include the
defaults with ``!INC``; keys beside ``defaults`` are merged over them, so a file
without the include would start from nothing and drop every other setting::

  defaults:
    !INC {{ HOMEglobal }}/dev/parm/config/gfs/yaml/defaults.yaml
  ocn:
    MOM6_INPUT_TEMPLATE: /path/to/my_experiment/configs/MOM_input_008.IN
  ice:
    CICE_TEMPLATE: /path/to/my_experiment/configs/ice_in.IN

See ``dev/ci/cases/yamls/gfs_defaults_ci.yaml`` for a working example of that
layout.

Because the paths live in the experiment YAML rather than in an edited ``$EXPDIR``
config, they survive re-running ``setup_expt.py`` and can be version controlled
alongside the templates they point at.

A note on atparse tokens
""""""""""""""""""""""""

These files are templates, not finished input files. They are rendered with
``atparse``, which substitutes every ``@[VARIABLE]`` token from the shell
environment.

We suggest model developers start from a copy of the base template in ``${PARMglobal}/ufs``
and keep its tokens. They are how the workflow injects per-cycle and per-job settings,
and a token deleted from a custom template fails silently: the model simply falls
back to its own compiled default. A particularly consequential case is the tokens whose
values differ by ``RUN``. As an example (though not the only example), ``@[CICE_HIST_AVG]``
sets ``hist_avg`` in CICE's ``&setup_nml``, which decides whether each history stream
is averaged over ``histfreq_n`` or written as an instantaneous snapshot.
``parsing_namelists_cice.sh`` sets it to ``.false.`` for ``gdas`` because data
assimilation uses an instantaneous history, and to ``.true.`` for the long ``gfs``
forecast.
Dropping that token gives a DA cycle time-averaged sea ice history with no error message.

A token whose variable is *undefined* behaves differently: the forecast job runs
under ``set -u``, so ``atparse`` aborts. Misspelling a token name is an error;
replacing a token with a hard-coded value is not, even when it should be.

Additional MOM6 and CICE6 input overrides
"""""""""""""""""""""""""""""""""""""""""

``input.nml`` and ``diag_table`` are rendered into the run directory from
``${PARMglobal}/ufs/global_control.nml.IN`` and ``${PARMglobal}/ufs/fv3/diag_table``
respectively, and each hold both FV3 and MOM6 content, because FMS opens only one
of each. Therefore, no MOM6-specific ``MOM6/input.nml`` exists. MOM6's share of
``input.nml`` is the ``&MOM_input_nml`` group, and its share of ``diag_table`` is
the ``"ocean_model"`` and ``"ocean_model_z"`` lines.

``MOM_layout``, ``MOM_override`` and ``MOM_channels`` are staged from
``${FIXglobal}/mom6/${OCNRES}``. Overriding this default location is possible via the fix file overrides, not by
the variables above. Also note that, by default ``MOM_layout`` is not read by MOM6:
it opens only the files listed in ``parameter_filename`` in ``&MOM_input_nml``, which includes only
``MOM_input`` and ``MOM_override`` by default.

.. _ufs_tracing:

^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
UFS tracing and the ESMF profile
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

Two optional performance diagnostics are available for the forecast (``fcst``) job.
Both are off by default and can be used separately or together.

**UFS tracing** is chosen when the UFS model is built, not when the experiment is
set up. Pass ``-t`` to ``build_all.sh`` to build the UFS model with tracing enabled
(``-DUFS_TRACING=ON``)::

  cd sorc
  ./build_all.sh -t gfs

The flag is only applied to the UFS model build, so every other workflow component is 
built as usual. It can also be passed directly to ``build_ufs.sh``. At runtime the model
then writes one ``ufs_trace_*.trace`` file per rank in the forecast ``$DATA``
directory. At the end of the forecast job these are merged into a single trace
with ``ush/ufs_combine_traces.sh`` (a link created by ``link_workflow.sh`` to the
script of the same purpose in ``ufs-weather-model``) and copied to
``${COMOUT_ATMOS_HISTORY}/ufs.trace``. If the model was built without tracing, no
per-rank files exist and the step is skipped.

The **ESMF profile** is chosen per experiment with the ``esmf_profile`` setting in
``config.fcst``. It defaults to ``".false."``. When it is ``".true."`` the ESMF
runtime performance summary is written as ``ESMF_Profile.summary`` and copied to
``${COMOUT_ATMOS_HISTORY}``, next to the UFS trace.

Set it in the YAML passed to ``setup_expt.py --yaml``, under the ``fcst`` section
(see below example). As with the other overrides in this guide, that YAML must
include the defaults with ``!INC``::

  defaults:
    !INC {{ HOMEglobal }}/dev/parm/config/gfs/yaml/defaults.yaml
  fcst:
    esmf_profile: ".true."

.. note::
   Setting ``esmf_profile`` from the experiment YAML is currently supported for the
   GFS only. The GEFS, SFS and GCAFS ``config.fcst`` files still set it to
   ``".false."``, so for those systems edit ``esmf_profile`` in ``$EXPDIR/config.fcst``
   instead.

The ESMF profile does not need a special build, so it can be combined with a build
made with or without ``-t``.
