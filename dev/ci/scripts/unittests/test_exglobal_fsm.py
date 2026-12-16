#!/usr/bin/env python3
"""Functional unit tests for dev/scripts/exglobal_fsm.sh mocking ecflow_client."""

import os
import shutil
import subprocess
import tempfile
import unittest


REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "../../../.."))
FSM_SCRIPT = os.path.join(REPO_ROOT, "dev", "scripts", "exglobal_fsm.sh")


class TestExglobalFsm(unittest.TestCase):
    """Test forecast and prep polling and ecFlow event triggers in exglobal_fsm.sh."""

    def setUp(self):
        self.tmp_dir = tempfile.mkdtemp(prefix="test_fsm_")
        self.bin_dir = os.path.join(self.tmp_dir, "bin")
        os.makedirs(self.bin_dir)
        self.events_log = os.path.join(self.tmp_dir, "ecflow_events.log")
        self.sleep_calls = os.path.join(self.tmp_dir, "sleep_calls.log")

        self._write_exec(
            os.path.join(self.bin_dir, "ecflow_client"),
            f"#!/usr/bin/env bash\necho \"$*\" >> \"{self.events_log}\"\n",
        )
        self._write_exec(
            os.path.join(self.bin_dir, "NDATE"),
            "#!/usr/bin/env bash\necho \"2021032306\"\n",
        )
        self._write_exec(
            os.path.join(self.bin_dir, "sleep"),
            "#!/usr/bin/env bash\n"
            f"echo \"$1\" >> \"{self.sleep_calls}\"\n"
            f"count=$(wc -l < \"{self.sleep_calls}\")\n"
            "if [[ -n \"${MOCK_ON_SLEEP_SCRIPT:-}\" && \"${count}\" -eq 1 ]]; then\n"
            "    bash \"${MOCK_ON_SLEEP_SCRIPT}\"\n"
            "fi\n"
            "if [[ \"${count}\" -ge 3 ]]; then\n"
            "    exit 99\n"
            "fi\n",
        )
        self._write_exec(
            os.path.join(self.bin_dir, "err_chk"),
            "#!/usr/bin/env bash\nexit \"${err:-1}\"\n",
        )

        self.com_root = os.path.join(self.tmp_dir, "com")
        self.dmp_root = os.path.join(self.tmp_dir, "dmp")
        for sub in ("atmos", "wave", "ocean", "ice"):
            os.makedirs(os.path.join(self.com_root, sub))

        self.env = os.environ.copy()
        self.env.update(
            {
                "PATH": f"{self.bin_dir}:{os.environ.get('PATH', '')}",
                "NDATE": os.path.join(self.bin_dir, "NDATE"),
                "PDY": "20210323",
                "cyc": "12",
                "DMPDIR": self.dmp_root,
                "DMPDIR_ocean": self.dmp_root,
                "COMIN_ATMOS_MASTER": os.path.join(self.com_root, "atmos"),
                "COMIN_WAVE_HISTORY": os.path.join(self.com_root, "wave"),
                "COMIN_OCEAN_HISTORY": os.path.join(self.com_root, "ocean"),
                "COMIN_ICE_HISTORY": os.path.join(self.com_root, "ice"),
                "COMIN_ATMOS_HISTORY": os.path.join(self.com_root, "atmos"),
            }
        )

    def tearDown(self):
        shutil.rmtree(self.tmp_dir, ignore_errors=True)

    @staticmethod
    def _write_exec(path, content):
        with open(path, "w") as f:
            f.write(content)
        os.chmod(path, 0o755)

    @staticmethod
    def _touch_with_size(path, size=1024):
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "wb") as f:
            f.write(b"x" * size)

    def test_gfs_forecast_sparse_3hr_parity_with_develop(self):
        """Sparse 3-hourly files (f000/f003/f006) release without waiting on f001/f002."""
        for fhr in (0, 3, 6):
            self._touch_with_size(
                os.path.join(self.com_root, "atmos", f"gfs.t12z.master.f{fhr:03d}.grib2")
            )
            self._touch_with_size(
                os.path.join(self.com_root, "wave", f"gfs.t12z.uglo_15km.f{fhr:03d}.bin")
            )
            self._touch_with_size(
                os.path.join(self.com_root, "atmos", f"gfs.t12z.log.f{fhr:03d}.txt")
            )

        on_sleep = os.path.join(self.tmp_dir, "arrive_gfs.sh")
        lines = ["#!/usr/bin/env bash"]
        for fhr in range(9, 385, 3):
            lines.append(
                f"printf \"x\" > \"{self.com_root}/atmos/gfs.t12z.master.f{fhr:03d}.grib2\""
            )
            lines.append(
                f"printf \"x\" > \"{self.com_root}/wave/gfs.t12z.uglo_15km.f{fhr:03d}.bin\""
            )
            lines.append(
                f"printf \"x\" > \"{self.com_root}/atmos/gfs.t12z.log.f{fhr:03d}.txt\""
            )
        for fhr in range(6, 385, 6):
            lines.append(
                f"truncate -s 957349888 \"{self.com_root}/ocean/gfs.t12z.6hr_avg.f{fhr:03d}.nc\""
            )
            lines.append(
                f"printf \"x\" > \"{self.com_root}/ice/gfs.t12z.6hr_avg.f{fhr:03d}.nc\""
            )
        self._write_exec(on_sleep, "\n".join(lines) + "\n")

        env = self.env.copy()
        env["RUN"] = "gfs"
        env["RJN"] = "forecast"
        env["MOCK_ON_SLEEP_SCRIPT"] = on_sleep

        res = subprocess.run(
            ["bash", FSM_SCRIPT],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            universal_newlines=True,
            check=False,
        )
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertIn("gfs.t12z.master.f009.grib2", res.stdout)
        self.assertNotIn("gfs.t12z.master.f001.grib2", res.stdout)

        with open(self.events_log) as f:
            events = f.read().splitlines()
        self.assertIn("--event release_gfs_atmos_product_f000", events)
        self.assertIn("--event release_gfs_atmos_product_f003", events)
        self.assertIn("--event release_gfs_atmos_product_f006", events)
        self.assertIn("--event release_gfs_atmos_product_f009", events)
        self.assertIn("--event release_gfs_atmos_product_f384", events)
        self.assertIn("--event release_gfs_ocean_product_f006", events)
        self.assertIn("--event release_gfs_ice_product_f384", events)

    def test_gdas_forecast_releases_f000_through_f009(self):
        """GDAS forecast scans f000..f009 sequentially and releases all events."""
        for fhr in range(0, 10):
            self._touch_with_size(
                os.path.join(self.com_root, "atmos", f"gdas.t12z.master.f{fhr:03d}.grib2")
            )
            self._touch_with_size(
                os.path.join(self.com_root, "wave", f"gdas.t12z.uglo_15km.f{fhr:03d}.bin")
            )

        env = self.env.copy()
        env["RUN"] = "gdas"
        env["RJN"] = "forecast"

        res = subprocess.run(
            ["bash", FSM_SCRIPT],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            universal_newlines=True,
            check=False,
        )
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertFalse(os.path.exists(self.sleep_calls))

        with open(self.events_log) as f:
            events = f.read().splitlines()
        for fhr in range(0, 10):
            self.assertIn(f"--event release_gdas_atmos_product_f{fhr:03d}", events)
            self.assertIn(f"--event release_gdas_wave_post_gridded_f{fhr:03d}", events)

    def test_gfs_and_gdas_prep_atmos(self):
        """GFS and GDAS atmos prep release when required BUFR files are present."""
        gdas_prev = os.path.join(self.dmp_root, "gdas.20210323", "06", "atmos")
        self._touch_with_size(
            os.path.join(gdas_prev, "gdas.t06z.updated.status.tm00.bufr_d")
        )

        # GFS atmos prep
        gfs_obs = os.path.join(self.dmp_root, "gfs.20210323", "12", "atmos")
        self._touch_with_size(os.path.join(gfs_obs, "gfs.t12z.prepbufr"))
        for idx in range(60):
            self._touch_with_size(os.path.join(gfs_obs, f"gfs.t12z.obs{idx:02d}.bufr_d"))

        env_gfs = self.env.copy()
        env_gfs.update({"RUN": "gfs", "RJN": "prep", "WGF": "atmos"})
        res_gfs = subprocess.run(
            ["bash", FSM_SCRIPT],
            env=env_gfs,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            universal_newlines=True,
            check=False,
        )
        self.assertEqual(res_gfs.returncode, 0, res_gfs.stderr[-2000:])

        # GDAS atmos prep
        gdas_obs = os.path.join(self.dmp_root, "gdas.20210323", "12", "atmos")
        self._touch_with_size(os.path.join(gdas_obs, "gdas.t12z.prepbufr"))
        self._touch_with_size(
            os.path.join(gdas_obs, "gdas.t12z.updated.status.tm00.bufr_d")
        )

        env_gdas = self.env.copy()
        env_gdas.update({"RUN": "gdas", "RJN": "prep", "WGF": "atmos"})
        res_gdas = subprocess.run(
            ["bash", FSM_SCRIPT],
            env=env_gdas,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            universal_newlines=True,
            check=False,
        )
        self.assertEqual(res_gdas.returncode, 0, res_gdas.stderr[-2000:])

        with open(self.events_log) as f:
            events = f.read().splitlines()
        self.assertIn("--event release_gfs_atmos_prep", events)
        self.assertIn("--event release_gdas_atmos_prep", events)


if __name__ == "__main__":
    unittest.main()
