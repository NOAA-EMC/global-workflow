# Running ecFlow and ecflow_ui on Nimbus from a Windows PC

This guide starts an ecFlow server on a Nimbus compute node and shows
`ecflow_ui` on a Windows desktop through SSH X11 forwarding.

```text
Windows PC                      Nimbus login node            Nimbus compute node
VcXsrv (X server)  <-- X11 --   ecflow_ui        -- 30xxx -> ecflow_server
gcloud IAP tunnel  -- SSH -->   (no server here)             (Slurm allocation)
```

Three rules avoid most problems:

1. Run `ecflow_server` on a **compute node**, never on a login node.
2. Run `ecflow_ui` on the **login node**, in the SSH window that has X11.
3. Use an ecFlow port of **30000 or higher**.

Replace the placeholders in angle brackets:

| Placeholder | Meaning | Example |
|---|---|---|
| `<nimbus-user>` | Output of `whoami` on Nimbus | `first_last_hpc_noaa_gov` |
| `<account>` | Slurm account | `eae-users` |
| `<compute-host>` | Node running the server | `wcoss3-compute-h4d-c1b-184` |

The commands use login node `wcoss3-login-02`, project `wcoss-eae-project-1` and
zone `us-central1-a`. Change them if you use another login node.

## Quick start

After the one-time setup, each session needs these steps:

1. Start VcXsrv on the PC.
2. PowerShell window 1: start the [IAP tunnel](#step-1-open-the-iap-tunnel).
3. PowerShell window 2: [connect with X11](#step-2-connect-with-x11-forwarding).
4. Any Nimbus terminal: [start the server](#step-3-start-the-ecflow-server) in a
   Slurm allocation.
5. PowerShell window 2: [start the UI](#step-4-start-ecflow_ui).

## One-time setup on the PC

1. Install an X server such as **VcXsrv**. In XLaunch choose "Multiple windows"
   and keep the defaults. Leave **"Disable access control" unticked**.
   Otherwise, other users on the login node may be able to reach your display
   through the forwarded port.
2. Install the **Google Cloud CLI**, open a new PowerShell window and log in:

   ```powershell
   gcloud auth login
   ```

3. Check that the Google SSH key exists:

   ```powershell
   dir $env:USERPROFILE\.ssh\google_compute_engine*
   ```

   If it is missing, connect once with gcloud, which creates and registers it:

   ```powershell
   gcloud compute ssh wcoss3-login-02 --project=wcoss-eae-project-1 --zone=us-central1-a --tunnel-through-iap
   ```

Never share `google_compute_engine` or `google_compute_engine.ppk`. They are
private keys.

## Step 1. Open the IAP tunnel

Nimbus logins go through the Google Identity-Aware Proxy (IAP). In PowerShell
window 1:

```powershell
gcloud compute start-iap-tunnel wcoss3-login-02 22 --local-host-port=localhost:2222 --project=wcoss-eae-project-1 --zone=us-central1-a
```

Wait for `Listening on port [2222].` The prompt does not come back. Leave this
window open, because closing it ends the connection.

## Step 2. Connect with X11 forwarding

With VcXsrv running, open PowerShell window 2:

```powershell
$env:DISPLAY = "localhost:0.0"
ssh -Y -o HostKeyAlias=wcoss3-login-02 -i $env:USERPROFILE\.ssh\google_compute_engine -p 2222 <nimbus-user>@localhost
```

`HostKeyAlias` stores the host key under the node name. Without it, tunnels to
different machines on `localhost:2222` cause host key warnings.

On the first connection, compare the fingerprint with the real one before you
type `yes`. In a Nimbus session you already trust, such as VS Code, run this on
the same login node:

```bash
ssh-keygen -lf /etc/ssh/ssh_host_ed25519_key.pub
```

These messages are harmless:

- `No xauth data; using fake authentication data for X11 forwarding`
- `.Xauthority does not exist` (first login only)

Test the display:

```bash
echo "${DISPLAY}"    # for example localhost:16.0; must not be blank
xclock               # a clock opens on the PC; close it to continue
```

SSH sets `DISPLAY` on the login node. Do not set it there yourself.

### Alternative: PuTTY

The setup was confirmed with the Windows SSH client above. PuTTY should work
through the same tunnel with these settings, but this was not confirmed:

| PuTTY setting | Value |
|---|---|
| Session | Host `localhost`, port `2222` |
| Connection > Data | Auto-login username `<nimbus-user>` |
| Connection > SSH > Auth > Credentials | `%USERPROFILE%\.ssh\google_compute_engine.ppk` |
| Connection > SSH > X11 | Enable X11 forwarding, display `localhost:0` |

If the `.ppk` file is missing, open PuTTYgen, use **Conversions > Import key** on
`google_compute_engine`, then **Save private key**.

## Step 3. Start the ecFlow server

This can be done in any Nimbus terminal, including VS Code. `tmux` keeps the
allocation alive if the terminal disconnects.

```bash
tmux new -s ecflow
```

Run `salloc` **on its own**, and wait until the prompt shows a compute node:

```bash
salloc -A <account> -p compute-c1b -N 1 -n 1 --time=08:00:00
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

`ping server(...) succeeded` means the server is up. "Failed to connect" lines
before that are normal, because `ecflow_start.sh` first checks for a running
server.

Detach from `tmux` with `Ctrl-b d`. Return with `tmux attach -t ecflow`.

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

Use PowerShell window 2, the one opened with `ssh -Y`. Do not use a VS Code
terminal, `tmux` or the compute node, because they do not have this display.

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
2. Enter any name, plus the host and port printed above.
3. Tick the server in the **Servers** menu.

The server looks empty until a suite is loaded.

## Later sessions

- The compute node usually changes with each allocation. Update the host in
  **Servers > Manage servers**.
- To keep the same node, add `-w <compute-host>` to `salloc`. ecFlow names its
  checkpoint file after the host and port, so a server on the same node and port
  also reloads its saved state.
- The server stops when the allocation ends.

## Stopping the server

In the allocation shell from Step 3:

```bash
ecflow_stop.sh -p "${ECF_PORT}"    # halt, save a checkpoint and terminate
exit                               # release the Slurm allocation
```

Then close `ecflow_ui`, log out, and stop the tunnel with `Ctrl-C`.

## Troubleshooting

| Symptom | Cause and fix |
|---|---|
| `No supported authentication methods available` | PuTTY did not send an accepted key. Set the `.ppk` file under **Auth > Credentials** and check the username. |
| `connect to host localhost port 2222: Connection refused` | The IAP tunnel is not running. Start it (Step 1) and leave it open. |
| `gcloud` is not recognized | Install the Google Cloud CLI, then open a new PowerShell window. |
| `REMOTE HOST IDENTIFICATION HAS CHANGED` for `[localhost]:2222` | Often an old key from a tunnel to another machine. Compare the fingerprint first (Step 2). Only if it matches, run `ssh-keygen -R "[localhost]:2222"` and reconnect with `HostKeyAlias`. If it does not match, stop and contact the Nimbus administrators. |
| `DISPLAY` is blank after `ssh -Y` | Set `$env:DISPLAY` in PowerShell before `ssh`, and use `-Y`. If it is still blank, ask the administrators whether `X11Forwarding` is enabled. |
| `Can't open display` | VcXsrv is not running on the PC. Start it and reconnect. |
| `qt.qpa.xcb: could not connect to display` and `Could not load the Qt platform plugin "xcb"` | `ecflow_ui` was started in a terminal without X11, such as VS Code. Use the `ssh -Y` window. Nothing needs reinstalling. |
| The ping works on the compute node but hangs from the login node | The port is below 30000, or `current_host` is from an old allocation. |
| The server host is `wcoss3-login-*` | `salloc` was skipped or had not started. Stop that server with the command below and repeat Step 3. |

To stop a server that was started on a login node by mistake:

```bash
ecflow_client --host=<login-host> --port="$((30000 + $(id -u) % 2700))" --terminate=yes
```

Useful checks on Nimbus:

```bash
squeue -u "${USER}"                          # is the allocation running, and where?
cat "${HOME}/ecflow_server/current_host"     # host saved in Step 3
ls -t "${HOME}"/ecflow_server/*.ecf.log      # server logs, newest first
```
