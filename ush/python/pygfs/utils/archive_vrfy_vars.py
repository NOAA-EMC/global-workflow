#!/usr/bin/env python3
"""
Archive Variables Utility Module

Overview
--------
This module provides utility functions to collect variables needed by YAML templates
for archiving verification (vrfy) data for GFS, GEFS, and GCAFS systems. File set
generation logic (loops, conditionals, path construction) is handled by the YAML
templates themselves.

Architecture
------------
Python provides VARIABLES -> YAML templates build FILE SETS

Python Code Responsibilities:
  - Compute cycle-specific variables (cycle_HH, cycle_YMDH, cycle_YMD, head)
  - Calculate COM directory paths with grid loops (0p25, 0p50, 1p00)
  - Extract configuration keys (RUN, DO_* flags, FHMAX*, etc.)

YAML Template Responsibilities (parm/archive/*_arcdir.yaml.j2):
  - Build file sets with source to destination mappings
  - Handle loops (forecast hours, grids, basins)
  - Apply conditionals (DO_* flags, MODE, RUN type)
  - Create mkdir lists for directory creation

Key Functions
-------------
get_all_yaml_vars(config_dict):
  Main entry point - collects all variables for YAML templates

add_config_vars(config_dict):
  Extracts configuration keys and COM* variables (created in job scripts)

_get_cycle_vars(config_dict):
  Computes cycle-specific variables (cycle_HH, cycle_YMDH, cycle_YMD, head)

Logging
-------
All public operational functions are decorated with @logit (TODO) to log entry, exit, and return values.
"""
import os
from logging import getLogger
from wxflow import AttrDict, logit, to_YMD, to_YMDH

logger = getLogger(__name__.split('.')[-1])


class ArchiveVrfyVars:
    """
    Utility class for collecting archive verification variables.

    This class provides variables for YAML templates that handle archiving
    for three systems:
    - GFS: Global Forecast System
    - GEFS: Global Ensemble Forecast System
    - GCAFS: Global Climate Analysis Forecast System

    The YAML templates (parm/archive/*_arcdir.yaml.j2) contain all file set
    generation logic. This class only provides the variables they need.
    """

    def __init__(self, config_dict: AttrDict) -> None:
        """Initialize ArchiveVrfyVars with a task configuration dictionary.

        Parameters
        ----------
        config_dict : AttrDict
            Configuration dictionary from Archive.task_config
        """
        self.config_dict = config_dict

    @logit(logger)
    def get_all_yaml_vars(self) -> AttrDict:
        """Collect all variables needed for YAML templates.

        This method provides only the VARIABLES needed by the YAML templates
        (cycle vars, COM paths, config keys).

        Parameters
        ----------
        config_dict : AttrDict
            Configuration dictionary from Archive.task_config

        Returns
        -------
        AttrDict
            Dictionary containing variables for Jinja2 templates:
            - cycle_HH, cycle_YMDH, cycle_YMD, head: Cycle-specific variables
            - COMIN_*, COMOUT_*, COM_*: All COM directory paths (from job scripts)
            - Config keys: RUN, PSLOT, ROTDIR, DO_* flags, FHMAX*, etc.
        """
        # Build arch_dict with variables for Jinja2 templates
        arch_dict = AttrDict()

        # Add config variables (config keys, COM* variables from job scripts)
        arch_dict.update(self.add_config_vars())

        # Add cycle-specific variables
        arch_dict.update(self._get_cycle_vars())

        logger.info(f"Collected {len(arch_dict)} variables for YAML templates")

        return arch_dict

    @logit(logger)
    def add_config_vars(self) -> AttrDict:
        """Collect configuration keys and COM* variables for archive operations.

        Formats resolution variables (OCNRES, ICERES) to 3 digits and extracts
        all configuration keys and COM* directory paths needed for archiving.

        Parameters
        ----------
        config_dict : AttrDict
            Configuration dictionary from Archive.task_config

        Returns
        -------
        AttrDict
            Dictionary with config keys and all COM_*, COMIN_*, COMOUT_* variables
        """
        general_dict = {}

        # Update resolution keys to be 3 digits if they are part of self.config_dict
        for key in ['OCNRES', 'ICERES']:
            if key in self.config_dict:
                self.config_dict[key] = f"{self.config_dict[key]:03d}"

        # Configuration keys to extract (if present)
        config_keys = ['current_cycle', 'RUN', 'PSLOT', 'ROTDIR', 'PARMglobal',
                       'ARCDIR', 'MODE', 'DO_JEDIATMENS', 'DO_FIT2OBS', 'DO_JEDIATMVAR', 'DO_JEDICOUPLEDVAR',
                       'DO_JEDISNOWDA', 'DO_AERO_ANL', 'DO_PREP_OBS_AERO', 'NET',
                       'FHOUT_GFS', 'FHMAX_HF_GFS', 'FHMAX_FITS', 'FHMAX', 'FHOUT',
                       'FHMAX_GFS', 'DO_GSISOILDA', 'DO_LAND_IAU', 'ARCH_1P00']

        # Add FHMIN_GFS only if RUN does not contain 'enkf'
        if 'enkf' not in self.config_dict.get('RUN', ''):
            config_keys.append('FHMIN_GFS')

        # Extract keys if they exist in self.config_dict
        for key in config_keys:
            if key in self.config_dict:
                general_dict[key] = self.config_dict[key]
            else:
                logger.warning(f"Config key '{key}' not found in self.config_dict; skipping.")

        # Import COM* directory and template variables created by job scripts
        for key in self.config_dict.keys():
            if key.startswith(("COM_", "COMIN_", "COMOUT_")):
                general_dict[key] = self.config_dict.get(key)

        logger.info(f"Collected {len(general_dict)} general archive variables")

        return general_dict

    @logit(logger)
    def _get_cycle_vars(self) -> AttrDict:
        """Calculate cycle-specific variables.

        Parameters
        ----------
        config_dict : AttrDict
            Configuration dictionary from Archive.task_config

        Returns
        -------
        AttrDict
            Dictionary containing:
            - cycle_HH: Cycle hour (e.g., '00', '06')
            - cycle_YMDH: Full cycle timestamp (YYYYMMDDHH)
            - cycle_YMD: Cycle date (YYYYMMDD)
            - head: System head designation (e.g., 'gfs.t00z.')
            - VFYARC: Verification archive directory (ROTDIR/vrfyarch)
        """
        current_cycle = self.config_dict.current_cycle
        cycle_HH = current_cycle.strftime("%H")
        cycle_YMDH = to_YMDH(current_cycle)
        cycle_YMD = to_YMD(current_cycle)

        # Archive directory (used by all systems)
        VFYARC = os.path.join(self.config_dict.ROTDIR, "vrfyarch")

        cycle_vars = {
            'cycle_HH': cycle_HH,
            'cycle_YMDH': cycle_YMDH,
            'cycle_YMD': cycle_YMD,
            'VFYARC': VFYARC
        }

        return cycle_vars
