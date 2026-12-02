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

whatis("Description: GFS run environment on Nimbus")
