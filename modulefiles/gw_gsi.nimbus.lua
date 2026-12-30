help([[
Load environment to run GSI jobs on Nimbus
]])

local homegfssdir=os.getenv("HOMEglobal") or "None"
if (homegfssdir == "None" and mode() == "load") then
    LmodError("FATAL ERROR HOMEglobal variable is unset.\n" ..
              "Please \"source dev/ush/load_modules.sh\" rather than loading this module directly.\n")
end

load("gw_setup.nimbus")

if isAvail("tbb/2023.1") then
    load("tbb/2023.1")
end
if isAvail("umf/1.1.0") then
    load("umf/1.1.0")
end
if isAvail("tcm/1.5") then
    load("tcm/1.5")
end
if isAvail("compiler-rt/2026.1.1") then
    load("compiler-rt/2026.1.1")
end
if isAvail("compiler-intel-llvm/2026.1.1") then
    load("compiler-intel-llvm/2026.1.1")
end

prepend_path("MODULEPATH", pathJoin(homegfssdir, "sorc/gsi_enkf.fd/modulefiles"))
if isAvail("gsi_nimbus.oneapi") then
    load("gsi_nimbus.oneapi")
else
    LmodError("FATAL ERROR gsi_nimbus.oneapi module is not available")
end

load("parallelio/2.6.2")

local runtime_lib_dirs = {
    {root = "openblas_ROOT", libdir = "lib"},
    {root = "netcdf_fortran_ROOT", libdir = "lib"},
    {root = "netcdf_c_ROOT", libdir = "lib64"},
    {root = "bufr_ROOT", libdir = "lib64"},
    {root = "parallelio_ROOT", libdir = "lib"},
}
for _, library in ipairs(runtime_lib_dirs) do
    local root = os.getenv(library.root)
    if not root or root == "" then
        LmodError("FATAL ERROR " .. library.root .. " is unset")
    end
    prepend_path("LD_LIBRARY_PATH", pathJoin(root, library.libdir))
end

-- Intel MPI needs libpmix.so (srun --mpi=pmix) or every rank starts as a singleton
load("pmix/5.0.11")
load("libfabric/2.6.0")

local grib_util_ver=os.getenv("grib_util_ver") or "1.4.0"
if isAvail(pathJoin("grib-util", grib_util_ver)) then
    load(pathJoin("grib-util", grib_util_ver))
end

setenv("WGRIB", "wgrib")
setenv("WGRIB2", "wgrib2")

-- Big-endian CRTM coefficients on /lfs-c1b (visible from compute nodes)
setenv("CRTM_FIX", "/lfs-c1b/work/global-workflow-data/global_workflow_ics/fix/crtm/v2.4.0.2")
prepend_path("PERL5LIB", "/opt/intel/oneapi/compiler/2023.2.1/linux/lib/oclfpga/host/linux64/bin/perl/lib/site_perl/5.30.3")

whatis("Description: GSI run environment on Nimbus")
