# Running ecFlow and ecflow_ui on Nimbus

This guide starts an ecFlow server on a Nimbus compute node and shows
`ecflow_ui` on your own desktop through SSH X11 forwarding.

```text
Your computer                   Nimbus login node            Nimbus compute node
X server           <-- X11 --   ecflow_ui        -- 30xxx -> ecflow_server
gcloud IAP tunnel  -- SSH -->   (no server here)             (Slurm allocation)
```

The main method uses **PuTTY** on Windows. There are two alternatives for the
connection step only. Everything after you log in is the same.

| Your computer | How to connect | Status |
|---|---|---|
| Windows | [PuTTY](#step-2-connect-with-putty) (main method) | Confirmed |
| Windows, without PuTTY | [PowerShell](#alternative-a-windows-powershell) | Confirmed |
| macOS or Linux | [Terminal](#alternative-b-macos-or-linux) | Not tested yet |

Three rules avoid most problems:

1. Run `ecflow_server` on a **compute node**, never on a login node.
2. Run `ecflow_ui` on the **login node**, in the window that has X11.
3. Use an ecFlow port of **30000 or higher**.

## Quick start

After the [one-time setup](#one-time-setup), each session needs these steps:

1. Start VcXsrv.
2. PowerShell: [start the tunnel](#step-1-open-the-iap-tunnel) and leave it open.
3. PuTTY: [open the saved `nimbus` session](#step-2-connect-with-putty).
4. PuTTY window: [start the server](#step-3-start-the-ecflow-server) in `tmux`,
   then detach.
5. Same PuTTY window: [start the UI](#step-4-start-ecflow_ui).

## Values to replace

Replace the placeholders in angle brackets with your own values, and do not type
the `<` and `>`. The examples are for the user Anton Fernando.

| Placeholder | How to find your value | Example |
|---|---|---|
| `<nimbus-user>` | `whoami` on Nimbus, or the command below | `anton_fernando_hpc_noaa_gov` |
| `<windows-user>` | `$env:USERNAME` in PowerShell | `Anton.Fernando` |
| `<account>` | On Nimbus: `sacctmgr -nP show assoc user=${USER} format=account` | `eae-users` |
| `<compute-host>` | `hostname` in the allocation shell, or the `NODELIST` column of `squeue -u ${USER}` | `wcoss3-compute-h4d-c1b-184` |
| `<login-host>` | `hostname` on the login node | `wcoss3-login-02` |

To find `<nimbus-user>` before you can log in, install the Google Cloud CLI (see
below), run this on your computer and use the `username:` value:

```powershell
gcloud compute os-login describe-profile
```

It is normally the Google account you use for Nimbus with `.` and `@` changed to
`_`. It is not your Windows user name.

`$env:USERPROFILE` (PowerShell), `${USER}` and `${HOME}` (Nimbus) are not
placeholders. They are filled in automatically, so type them exactly as shown.

The commands use login node `wcoss3-login-02`, project `wcoss-eae-project-1` and
zone `us-central1-a`. Change them if you use another login node.

## One-time setup

These steps are for Windows. For macOS or Linux, see
[Alternative B](#alternative-b-macos-or-linux).

### 1. Install the programs

- **PuTTY**, version 0.75 or newer, including PuTTYgen. Older versions cannot use
  an RSA key with Nimbus. PuTTY-CAC 0.83 was used to confirm this guide. To see
  your version, open PuTTY and click **About**.
- **VcXsrv**, an X server that displays Linux windows on the PC.
- **Google Cloud CLI**. After installing it, open a new PowerShell window and run:

  ```powershell
  gcloud auth login
  ```

### 2. Get your Google SSH key

Check whether the key already exists:

```powershell
dir $env:USERPROFILE\.ssh\google_compute_engine*
```

If it is missing, connect once with gcloud, which creates and registers it:

```powershell
gcloud compute ssh wcoss3-login-02 --project=wcoss-eae-project-1 --zone=us-central1-a --tunnel-through-iap
```

### 3. Convert the key for PuTTY

PuTTY needs the key in `.ppk` format:

1. Open **PuTTYgen**.
2. Choose **Conversions > Import key**.
3. Select `google_compute_engine` in `C:\Users\<windows-user>\.ssh`. Use the file
   with **no extension**, not `.pub` or `.ppk`.
4. Click **Save private key** and save it in the same folder as `nimbus.ppk`.
   Example: `C:\Users\Anton.Fernando\.ssh\nimbus.ppk`

Never share `google_compute_engine`, `nimbus.ppk` or any other `.ppk` file. They
are private keys.

### 4. Create the PuTTY session

Open PuTTY and set:

| Where in PuTTY | Setting | Value |
|---|---|---|
| Session | Host Name | `localhost` |
| Session | Port | `2222` |
| Session | Connection type | SSH |
| Connection > Data | Auto-login username | `<nimbus-user>`, for example `anton_fernando_hpc_noaa_gov` |
| Connection > SSH > Auth > Credentials | Private key file for authentication | `C:\Users\<windows-user>\.ssh\nimbus.ppk`, for example `C:\Users\Anton.Fernando\.ssh\nimbus.ppk` |
| Connection > SSH > X11 | Enable X11 forwarding | ticked |
| Connection > SSH > X11 | X display location | `localhost:0` |

Go back to **Session**, type `nimbus` under **Saved Sessions** and click **Save**.

The host is `localhost`, not the Nimbus name, because PuTTY connects through the
tunnel on your PC. With PuTTY-CAC, do not select a CAC certificate for this
session, because Nimbus uses the Google key.

## Step 1. Open the IAP tunnel

Nimbus logins go through the Google Identity-Aware Proxy (IAP). In PowerShell:

```powershell
gcloud compute start-iap-tunnel wcoss3-login-02 22 --local-host-port=localhost:2222 --project=wcoss-eae-project-1 --zone=us-central1-a
```

Wait for `Listening on port [2222].` The prompt does not come back. Leave this
window open, because closing it ends the connection. The message about NumPy is
only a speed tip.

## Step 2. Connect with PuTTY

1. Start VcXsrv. In XLaunch choose "Multiple windows" and keep the defaults.
   Leave **"Disable access control" unticked**. Otherwise, other users on the
   login node may be able to reach your display through the forwarded port.
2. Open PuTTY, select `nimbus` under **Saved Sessions** and click **Open**.
3. On the first connection, PuTTY shows the host key fingerprint. Compare it with
   the real one as described [below](#check-the-host-key), then click **Accept**.

You can also start PuTTY from PowerShell without a saved session:

```powershell
& "C:\Program Files\PuTTY\putty.exe" -ssh -X -P 2222 -i "$env:USERPROFILE\.ssh\nimbus.ppk" <nimbus-user>@localhost
```

Example:

```powershell
& "C:\Program Files\PuTTY\putty.exe" -ssh -X -P 2222 -i "$env:USERPROFILE\.ssh\nimbus.ppk" anton_fernando_hpc_noaa_gov@localhost
```

Keep `@localhost` as it is. It is your end of the tunnel from Step 1.

### Test the display

In the PuTTY window:

```bash
echo "${DISPLAY}"    # for example localhost:17.0; must not be blank
xclock               # a clock opens on your desktop; close it to continue
```

SSH sets `DISPLAY` on the login node. Do not set it there yourself. The message
`.Xauthority does not exist` on the first login is harmless.

Go to [Step 3](#step-3-start-the-ecflow-server).

### Check the host key

In a Nimbus session you already trust, such as VS Code, run this on the same
login node and compare the result with what your SSH program shows:

```bash
ssh-keygen -lf /etc/ssh/ssh_host_ed25519_key.pub
```

If you have no trusted session, ask the Nimbus administrators for the
fingerprint.

### Alternative A: Windows PowerShell

This uses the SSH client built into Windows, so PuTTY and the `.ppk` file are not
needed. Start VcXsrv and the tunnel from Step 1, then open a second PowerShell
window:

```powershell
$env:DISPLAY = "localhost:0.0"
ssh -Y -o HostKeyAlias=wcoss3-login-02 -i $env:USERPROFILE\.ssh\google_compute_engine -p 2222 <nimbus-user>@localhost
```

Example:

```powershell
$env:DISPLAY = "localhost:0.0"
ssh -Y -o HostKeyAlias=wcoss3-login-02 -i $env:USERPROFILE\.ssh\google_compute_engine -p 2222 anton_fernando_hpc_noaa_gov@localhost
```

`HostKeyAlias` stores the host key under the node name. Without it, tunnels to
different machines on `localhost:2222` cause host key warnings. The warning
`No xauth data; using fake authentication data` is harmless.

[Test the display](#test-the-display), then use this window wherever the steps
below say "PuTTY window".

### Alternative B: macOS or Linux

This route has not been tested yet. It uses the same tunnel and the SSH client
that comes with the system.

1. Install the Google Cloud CLI and run `gcloud auth login`.
2. On macOS, install **XQuartz**, then log out of macOS and back in. A Linux
   desktop normally needs no extra X server.
3. If `~/.ssh/google_compute_engine` does not exist, create it by connecting once:

   ```bash
   gcloud compute ssh wcoss3-login-02 --project=wcoss-eae-project-1 --zone=us-central1-a --tunnel-through-iap
   ```

4. In one terminal, start the tunnel with the command from
   [Step 1](#step-1-open-the-iap-tunnel) and leave it open.
5. In a second terminal, connect:

   ```bash
   ssh -Y -o HostKeyAlias=wcoss3-login-02 -i ~/.ssh/google_compute_engine -p 2222 <nimbus-user>@localhost
   ```

   Example:

   ```bash
   ssh -Y -o HostKeyAlias=wcoss3-login-02 -i ~/.ssh/google_compute_engine -p 2222 anton_fernando_hpc_noaa_gov@localhost
   ```

Do not set `DISPLAY` yourself. [Test the display](#test-the-display), then use this
window wherever the steps below say "PuTTY window".

## Step 3. Start the ecFlow server

In the PuTTY window, start `tmux`. It keeps the allocation alive if PuTTY
disconnects. Any other terminal on the same login node also works.

```bash
tmux new -s ecflow
```

Run `salloc` **on its own**, and wait until the prompt shows a compute node:

```bash
salloc -A <account> -p compute-c1b -N 1 -n 1 --time=08:00:00
```

Example:

```bash
salloc -A eae-users -p compute-c1b -N 1 -n 1 --time=08:00:00
```

The host name in the prompt changes when the allocation starts:

```text
before:  anton_fernando_hpc_noaa_gov@wcoss3-login-02:~$
after:   anton_fernando_hpc_noaa_gov@wcoss3-compute-h4d-c1b-184:~$
```

Then start the server. The check stops it from starting on a login node:

```bash
module use /lfs-c1b/work/alexander_richert/stack/spack-stack/envs/nco-core-gcc-11.5.0/modules_flat/Core
module load python/3.11.15 python-venv/1.0 ecflow/5.11.4

export ECF_HOST="$(hostname)"
export ECF_PORT="$((30000 + $(id -u) % 2700))"
export ECF_HOME="${HOME}/ecflow_server"

if [[ "${ECF_HOST}" == *compute* ]]; then
  ecflow_start.sh -p "${ECF_PORT}" -d "${ECF_HOME}"
  ecflow_client --ping && echo "${ECF_HOST}" > "${ECF_HOME}/current_host"
else
  echo "STOP: still on ${ECF_HOST}, run salloc first"
fi
echo "Host: ${ECF_HOST}  Port: ${ECF_PORT}"
```

The last lines should look like this, with your own host and port:

```text
ping server(wcoss3-compute-h4d-c1b-184:30360) succeeded in 00:00:00.011280  ~11 milliseconds
Host: wcoss3-compute-h4d-c1b-184  Port: 30360
```

`ping server(...) succeeded` means the server is up. "Failed to connect" lines
before that are normal, because `ecflow_start.sh` first checks for a running
server.

Now detach from `tmux`: press `Ctrl-b`, let go, then press `d`. You are back on
the login node and the server keeps running. Do not type `exit` inside `tmux`,
because that ends the allocation and stops the server.

To return later, run this on the same login node:

```bash
tmux attach -t ecflow
```

You need only one allocation. If `tmux attach` works and the server answers, do
not run `salloc` again.

### Why the port must be 30000 or higher

Login nodes cannot reach most low ports on the compute nodes. In a check of five
`compute-c1b` nodes on 2026-12-28, ports 25000 and 29999 were blocked, while
30000, 30360 and 32700 were reachable. The formula `1500 + UID % 30000` can give
a blocked port: the server then answers on its own node, but `ecflow_ui` on the
login node cannot connect.

`30000 + UID % 2700` gives each user a fairly distinct port and stays below
32768, where Linux starts assigning temporary ports. Two users can still get the
same number, which only matters if they share a node.

## Step 4. Start ecflow_ui

In the PuTTY window, after detaching from `tmux`, check that the prompt shows the
login node. Do not run this in a VS Code terminal, in `tmux` or on the compute
node, because they do not have this display.

```bash
echo "${DISPLAY}"    # must not be blank

module use /lfs-c1b/work/alexander_richert/stack/spack-stack/envs/nco-core-gcc-11.5.0/modules_flat/Core
module load python/3.11.15 python-venv/1.0 ecflow/5.11.4

SERVER="$(cat "${HOME}/ecflow_server/current_host")"
ECF_PORT="$((30000 + $(id -u) % 2700))"
echo "Host: ${SERVER}  Port: ${ECF_PORT}"

ecflow_client --ping --host="${SERVER}" --port="${ECF_PORT}"
ecflow_ui &
```

In the UI:

1. Open **Servers > Manage servers > Add server**.
2. Enter any name, plus the host and port printed above. For example:

   | Field | Example |
   |---|---|
   | Name | `nimbus` |
   | Host | `wcoss3-compute-h4d-c1b-184` |
   | Port | `30360` |

3. Tick the server in the **Servers** menu.

The server looks empty until a suite is loaded.

## Later sessions

- The compute node usually changes with each allocation. Update the host in
  **Servers > Manage servers**.
- To keep the same node, add `-w <compute-host>` to `salloc`. ecFlow names its
  checkpoint file after the host and port, so a server on the same node and port
  also reloads its saved state. Example:

  ```bash
  salloc -A eae-users -p compute-c1b -N 1 -n 1 --time=08:00:00 -w wcoss3-compute-h4d-c1b-184
  ```

- The server stops when the allocation ends.

## Stopping the server

Return to the allocation shell with `tmux attach -t ecflow`, then:

```bash
ecflow_stop.sh -p "${ECF_PORT}"    # halt, save a checkpoint and terminate
exit                               # release the Slurm allocation
```

Then close `ecflow_ui`, log out, and stop the tunnel with `Ctrl-C`. To check that
nothing is left running, use `squeue -u ${USER}`. Release an extra job with
`scancel <job-id>`, for example `scancel 46500`.

## Troubleshooting

| Symptom | Cause and fix |
|---|---|
| PuTTY: `No supported authentication methods available` | PuTTY did not send a key that Nimbus accepts. Make `nimbus.ppk` again from `google_compute_engine`, select it under **Auth > Credentials**, check the username, and use PuTTY 0.75 or newer. See the `plink` test below. |
| Tunnel window: `WinError 10054 ... forcibly closed` | The program using the tunnel closed its connection, for example PuTTY after a failed login. The tunnel itself is fine. Look at the message in the PuTTY window. |
| `Connection refused` on `localhost` port 2222 | The IAP tunnel is not running. Start it (Step 1) and leave it open. |
| `gcloud` is not recognized | Install the Google Cloud CLI, then open a new PowerShell window. |
| `REMOTE HOST IDENTIFICATION HAS CHANGED` for `[localhost]:2222` | Often an old key from a tunnel to another machine. Compare the fingerprint first (Step 2). Only if it matches, run `ssh-keygen -R "[localhost]:2222"` and reconnect with `HostKeyAlias`. If it does not match, stop and contact the Nimbus administrators. |
| `DISPLAY` is blank after login | PuTTY: tick **Enable X11 forwarding**, save the session and reconnect. PowerShell: set `$env:DISPLAY` before `ssh -Y`. If it is still blank, ask the administrators whether `X11Forwarding` is enabled. |
| `Can't open display` | The X server (VcXsrv or XQuartz) is not running on your computer. Start it and reconnect. |
| `qt.qpa.xcb: could not connect to display` and `Could not load the Qt platform plugin "xcb"` | `ecflow_ui` was started in a terminal without X11, such as VS Code. Use the PuTTY window. Nothing needs reinstalling. |
| The ping works on the compute node but hangs from the login node | The port is below 30000, or `current_host` is from an old allocation. |
| The server host is `wcoss3-login-*` | `salloc` was skipped or had not started. Stop that server with the command below and repeat Step 3. |

To see why a PuTTY login fails, run `plink`, the command-line version of PuTTY.
It shows whether the key was loaded, offered or refused:

```powershell
& "C:\Program Files\PuTTY\plink.exe" -v -ssh -noagent -P 2222 -i "$env:USERPROFILE\.ssh\nimbus.ppk" <nimbus-user>@localhost hostname
```

Example:

```powershell
& "C:\Program Files\PuTTY\plink.exe" -v -ssh -noagent -P 2222 -i "$env:USERPROFILE\.ssh\nimbus.ppk" anton_fernando_hpc_noaa_gov@localhost hostname
```

If the login works, the output includes `wcoss3-login-02`.

To stop a server that was started on a login node by mistake:

```bash
ecflow_client --host=<login-host> --port="$((30000 + $(id -u) % 2700))" --terminate=yes
```

Example:

```bash
ecflow_client --host=wcoss3-login-02 --port=30360 --terminate=yes
```

Useful checks on Nimbus:

```bash
squeue -u "${USER}"                          # is the allocation running, and where?
cat "${HOME}/ecflow_server/current_host"     # host saved in Step 3
ls -t "${HOME}"/ecflow_server/*.ecf.log      # server logs, newest first
```
