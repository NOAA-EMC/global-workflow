help([[
Load environment to run GFS workflow jobs on Nimbus
]])

local homegfssdir=os.getenv("HOMEglobal") or "None"
if (homegfssdir == "None" and mode() == "load") then
    LmodError("FATAL ERROR HOMEglobal variable is unset.\n" ..
              "Please \"source dev/ush/load_modules.sh\" rather than loading this module directly.\n")
end

load("gw_setup.nimbus")

prepend_path("MODULEPATH", pathJoin(homegfssdir, "sorc/ufs_model.fd/modulefiles"))
if isAvail("ufs_nimbus.oneapi") then
    load("ufs_nimbus.oneapi")
end

local wgrib2_ver=os.getenv("wgrib2_ver") or "3.8.0"
if isAvail(pathJoin("wgrib2", wgrib2_ver)) then
    load(pathJoin("wgrib2", wgrib2_ver))
end

local grib_util_ver=os.getenv("grib_util_ver") or "1.4.0"
if isAvail(pathJoin("grib-util", grib_util_ver)) then
    load(pathJoin("grib-util", grib_util_ver))
end

setenv("WGRIB2", "wgrib2")
setenv("WGRIB", "wgrib")
setenv("CNVGRIB", "cnvgrib")
setenv("GRBINDEX", "grbindex")
setenv("CRTM_FIX", "/home/russ_treadon_hpc_noaa_gov/GDASApp/fix/crtm/2.4.0")
prepend_path("PERL5LIB", "/opt/intel/oneapi/compiler/2023.2.1/linux/lib/oclfpga/host/linux64/bin/perl/lib/site_perl/5.30.3")

-- util_shared/1.5.1 (provides formbul.pl etc.); mirrors the WCOSS2 util_shared module.
-- TODO: Replace with the official Nimbus util_shared module when available.
local util_shared_root="/lfs-c1b/work/russ_treadon/prod/util_shared.v1.5.1_nimbus"
local util_shared_bin=pathJoin(util_shared_root, "bin")
setenv("UTILSHAREDROOT", util_shared_root)
setenv("USHshared", pathJoin(util_shared_root, "ush"))
setenv("FIXshared", pathJoin(util_shared_root, "fix"))
setenv("PARMshared", pathJoin(util_shared_root, "parm"))
setenv("ANOMGB", pathJoin(util_shared_bin, "anomgb"))
setenv("BULL2SEQ", pathJoin(util_shared_bin, "bull2seq"))
setenv("BULLPROI", pathJoin(util_shared_bin, "bullproi"))
setenv("SUPVIT", pathJoin(util_shared_bin, "supvit"))
setenv("MKGRB25", pathJoin(util_shared_bin, "mkgrb25"))
setenv("ASCII2SHP", pathJoin(util_shared_bin, "ascii2shp"))
setenv("OVERGRIDID", pathJoin(util_shared_bin, "overgridid"))
setenv("OVERDATEGRIB", pathJoin(util_shared_bin, "overdate.grib"))
setenv("DEBUFR", pathJoin(util_shared_bin, "debufr"))
setenv("CWORDSH", pathJoin(util_shared_bin, "cwordsh"))
setenv("UKAUXFLD", pathJoin(util_shared_bin, "ukauxfld"))
setenv("UNPMGRB1", pathJoin(util_shared_bin, "unpmgrb1"))
setenv("MK125FLS", pathJoin(util_shared_bin, "mk125fls"))
setenv("MK125FLW", pathJoin(util_shared_bin, "mk125flw"))
setenv("WEBTITLE", pathJoin(util_shared_bin, "webtitle"))
append_path("PATH", pathJoin(util_shared_root, "ush"))

whatis("Description: GFS run environment on Nimbus")
