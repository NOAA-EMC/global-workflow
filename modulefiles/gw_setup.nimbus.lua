help([[
Load environment to run GFS workflow setup scripts on Nimbus
]])

-- Versions and module paths are set in versions/run.nimbus.ver;
-- the defaults below allow loading this module before sourcing it
local intel_modulepath=os.getenv("intel_modulepath") or "/opt/intel/oneapi/modulefiles"
local stack_core_path=os.getenv("stack_core_path") or "/lfs/work/alexander_richert/stack/spack-stack/envs/nco-sci-oneapi-2026.1.0/modules_flat/Core"
prepend_path("MODULEPATH", intel_modulepath)
prepend_path("MODULEPATH", stack_core_path)

local stack_python_ver=os.getenv("stack_python_ver") or "3.11.15"
local py_pyyaml_ver=os.getenv("py_pyyaml_ver") or "6.0.3"
local py_jinja2_ver=os.getenv("py_jinja2_ver") or "3.1.6"
local py_markupsafe_ver=os.getenv("py_markupsafe_ver") or "3.0.2"
local py_numpy_ver=os.getenv("py_numpy_ver") or "1.26.4"
local py_setuptools_ver=os.getenv("py_setuptools_ver") or "73.0.1"
local py_packaging_ver=os.getenv("py_packaging_ver") or "26.2"
local py_six_ver=os.getenv("py_six_ver") or "1.17.0"
local py_python_dateutil_ver=os.getenv("py_python_dateutil_ver") or "2.9.0.post0"
local py_pandas_ver=os.getenv("py_pandas_ver") or "3.0.3"
local py_xarray_ver=os.getenv("py_xarray_ver") or "2022.3.0"
local py_f90nml_ver=os.getenv("py_f90nml_ver") or "1.4.3"
local py_certifi_ver=os.getenv("py_certifi_ver") or "2026.2.25"
local py_cftime_ver=os.getenv("py_cftime_ver") or "1.6.4"
local py_netcdf4_ver=os.getenv("py_netcdf4_ver") or "1.7.2"
local cmake_ver=os.getenv("cmake_ver") or "3.31.11"

-- Temporary Nimbus configuration until prod_util is provided by the platform stack.
local prod_util_root="/lfs-c1b/work/russell_manser/software/prod_util.v2.0.14"
prepend_path("PATH", pathJoin(prod_util_root, "ush"))
prepend_path("PATH", pathJoin(prod_util_root, "exec"))
prepend_path("PYTHONPATH", pathJoin(prod_util_root, "ush"))
setenv("UTILROOT", prod_util_root)
setenv("prod_util_ROOT", prod_util_root)
setenv("FSYNC", pathJoin(prod_util_root, "exec/fsync_file"))

-- Temporary Nimbus configuration until Rocoto is provided by the platform stack.
local rocoto_root="/lfs/work/alexander_richert/stack/rocoto-80f8ccc"
prepend_path("PATH", pathJoin(rocoto_root, "bin"))

load(pathJoin("python", stack_python_ver))
load("python-venv")
load(pathJoin("py-pyyaml", py_pyyaml_ver))
load(pathJoin("py-markupsafe", py_markupsafe_ver))
load(pathJoin("py-jinja2", py_jinja2_ver))
load(pathJoin("py-setuptools", py_setuptools_ver))
load(pathJoin("py-numpy", py_numpy_ver))
-- pygfs imports every task module, so these are needed even by the stage_ic task
load(pathJoin("py-packaging", py_packaging_ver))
load(pathJoin("py-six", py_six_ver))
load(pathJoin("py-python-dateutil", py_python_dateutil_ver))
load(pathJoin("py-pandas", py_pandas_ver))
load(pathJoin("py-xarray", py_xarray_ver))
load(pathJoin("py-f90nml", py_f90nml_ver))
load(pathJoin("py-certifi", py_certifi_ver))
load(pathJoin("py-cftime", py_cftime_ver))
load(pathJoin("py-netcdf4", py_netcdf4_ver))
load(pathJoin("cmake", cmake_ver))

-- TODO: rocoto is not yet installed on Nimbus; load unconditionally once available
if isAvail("rocoto") then
    load("rocoto")
end

whatis("Description: GFS run setup environment")
