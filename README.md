# midea-ac

Control **Midea** air conditioners (and other brands that use the same Wi‑Fi
modules) from the command line, directly over your home network. No cloud
account is needed for everyday use.

## Quick start

**Before you begin:**

- The air conditioner must already be connected to your Wi‑Fi, set up once
  through the official app (MSmartHome / NetHome Plus).
- Your computer must be on the same network.
- You need Perl 5.10 or newer. It is usually already installed on Linux and
  macOS; check with `perl -v`. The scripts have not been tested on Windows.

**1. Get the scripts**

```sh
git clone https://github.com/ashevchuk/midea-ac.git
cd midea-ac
```

(or download the ZIP and unpack it).

**2. Find your air conditioner on the network**

```sh
perl ac.pl --ip 255.255.255.255 --discover
```

This prints every unit that answers: its IP address (`address`), and also
its `id` and serial number (`sn`), which come in handy later. If nothing
shows up, see [Troubleshooting](#troubleshooting).

**3. Read its current state**

```sh
perl ac.pl --ip 192.168.1.2 --get
```

Replace `192.168.1.2` with the address from step 2.

**4. Control it**

```sh
perl ac.pl --ip 192.168.1.2 --set --power on --mode cool --temp 24
perl ac.pl --ip 192.168.1.2 --set --power off
```

If steps 3 and 4 work, you are done: `ac.pl` is all you need. The rest of
this file is reference material.

## Which script do I need?

| Script | What it is for | Needs cloud account |
|--------|----------------|---------------------|
| **`ac.pl`** | Everyday control over the local network. Start here. | No |
| **`ac-ng.pl`** + `lua/download_and_bundle.pl` | Same local control, but using the exact protocol script Midea issues for *your* model: more fields, model-accurate behavior. See [Your own AC model](#your-own-ac-model). | Only once, to download the script |
| **`ac-check.pl`** | Cloud diagnostics (iCheck), appliance list, protocol script download. | Yes |
| **`ac-cloud.pl`** | **Experimental, not confirmed working.** Gets the cloud-issued keys that newer modules (LAN V3) require; `ac-ng.pl` and the bundled scripts then use them for local control. | Yes |

`ac.pl` and `ac-ng.pl` both talk to the unit the same way (LAN V2 with the
default key). If a unit does not answer `ac.pl` at all, it may be a LAN V3
module; see [Troubleshooting](#troubleshooting).

Other brands built on the same Midea Wi‑Fi modules may work too (Idea, Bek,
Electrolux, Carrier, Toshiba, Neoclima, etc.). If the unit is controlled by
the "NetHome Plus" app, it is a good candidate.

## Everyday use (`ac.pl`)

```
ac.pl --ip <address> [--get | --set | --caps] [options]
```

The examples below write `ac.pl ...` for short. Run it as `perl ac.pl ...`,
or make it executable once with `chmod +x ac.pl` and run `./ac.pl ...`. The
same applies to every other script in this repository.

### Read state

```sh
# All parameters
ac.pl --ip 192.168.1.2 --get

# Specific parameters
ac.pl --ip 192.168.1.2 --get --temp --mode --power

# Value only
ac.pl --ip 192.168.1.2 --get --power --value
```

### Change settings

```sh
# Turn on and configure
ac.pl --ip 192.168.1.2 --set --power on --mode cool --temp 20

# Single parameter
ac.pl --ip 192.168.1.2 --set --temp 17
```

### Parameters

| Option | Values | Description |
|--------|--------|-------------|
| `--power` | `on` / `off` | Power state |
| `--temp` | `16..30` (step 0.5) | Target temperature, °C |
| `--mode` | `auto` `cool` `dry` `heat` `fan` | Operation mode |
| `--fan` | `auto` `high` `medium` `low` `silent` (`mute` = alias) | Fan speed; output always `silent` |
| `--swing` | `off` `vertical` `horizontal` `both` | Louver swing mode |
| `--swing_h` | `off` `left` `left_mid` `middle` `right_mid` `right` | Fixed horizontal angle; on this model `off` is ignored |
| `--swing_v` | `off` `up` `up_mid` `middle` `down_mid` `down` | Fixed vertical angle; on this model `off` is ignored |
| `--breezeless` | `on` / `off` | Breezeless / no-wind-feel |
| `--display` | `on` / `off` | Panel screen display |
| `--humidity` | (get only) | Indoor humidity % |
| `--turbo` | `on` / `off` | Turbo mode |
| `--eco` | `on` / `off` | Eco mode |
| `--sleep` | `on` / `off` | Sleep mode |
| `--buzzer` | `on` / `off` | Audible feedback (prompt tone) |
| `--led` | `on` / `off` | Display LED |
| `--unit` | `C` / `F` | Temperature unit |
| `--power_saving` | `on` / `off` | Power saving |
| `--smart_eye` | `on` / `off` | Smart eye |
| `--dry_clean` | `on` / `off` | Dry clean |
| `--aux_heat` | `on` / `off` | Auxiliary PTC heat |
| `--anion` | `on` / `off` | Anion / ionizer |
| `--natural_wind` | `on` / `off` | Natural wind |
| `--frost_protect` | `on` / `off` | Frost protect |
| `--comfort` | `on` / `off` | Comfort mode |

`--display` and `--led` are separate controls: `--display` uses the B0/B1
property command, `--led` a C0 settings bit. Likewise `--swing` is a C0
setting, while `--swing_h`, `--swing_v` and `--breezeless` are B0/B1
properties. `--humidity` is read from B1.

### What can my unit do?

```sh
ac.pl --ip 192.168.1.2 --caps
```

Prints the current state plus `cap_*` lines describing supported modes,
temperature range, swing directions, turbo, eco and so on:

```
cap_modes:cool+heat+dry+auto
cap_swing:up_down+left_right
cap_turbo:heat
cap_eco:yes
cap_cool_min:16
cap_cool_max:30
...
```

(Internally: B5 capabilities, including a second frame when needed, plus B1
properties and group_data power/runtime.)

Some Wi‑Fi modules do not answer the capability query at all. Then there
are no `cap_*` lines and `cap_query:unsupported` is printed instead; the
current state is still shown and `--get` / `--set` work as usual.

### Finding units

```sh
# UDP broadcast (fast)
ac.pl --ip 255.255.255.255 --discover

# Network scan
ac.pl --ip 192.168.1.0/24 --discover

# IP range
ac.pl --ip 192.168.1.1-192.168.1.8 --discover
```

## Troubleshooting

**`Permission denied` or `command not found`.** The script is not marked
executable (common after a ZIP download or copying files). Either run
`chmod +x ac.pl` once, or always run it as `perl ac.pl ...`.

**`--discover` finds nothing.**
- Check that the unit works in the official app, so it is really on Wi‑Fi.
- Make sure the computer is on the same network (not a guest Wi‑Fi, not a
  VPN). Some routers block broadcasts between Wi‑Fi clients.
- Try a scan of your subnet instead of the broadcast:
  `ac.pl --ip 192.168.1.0/24 --discover`.
- Or look the unit's IP up in your router's list of connected devices.

**`--get` says `timeout` or `no response`.** First rule out the usual
causes:
- The unit is powered (at the wall, not just switched off) and works in the
  official app.
- The IP is current: run `--discover` again, the router may have given the
  unit a new address.
- The computer is on the same network, not a guest Wi‑Fi or a VPN, and no
  firewall blocks TCP port 6444.

If all of that is fine and `--get` still times out, the unit's Wi‑Fi module
most likely uses the newer **LAN V3** protocol, which only accepts
connections with keys issued by Midea's cloud. `ac.pl` does not support
that; `ac-cloud.pl` together with `ac-ng.pl` or a bundled script is an
experimental attempt; see
[Cloud + LAN V3](#cloud--lan-v3-ac-cloudpl--experimental).

**I want to see what is going on.** Add `--debug`: raw protocol packets (hex)
and decoded field values are printed to stderr.

```sh
ac.pl --ip 192.168.1.2 --get --debug
```

**Is it safe to give the scripts my Midea password?** Only `ac-check.pl`,
`ac-cloud.pl` and `lua/download_and_bundle.pl` need it, and they send it only
to the cloud servers the official app uses (`*.appsmb.com`). `ac.pl` and the bundled `ac-*.pl` scripts never need
it. Pass credentials through `MIDEA_EMAIL` / `MIDEA_PASSWORD` or flags; never
write them into the scripts.

## Your own AC model

`ac.pl` drives every unit through one shared, hand-ported table. `ac-ng.pl`
instead runs the exact protocol script that Midea's cloud issues for *your*
specific model, through a pure-Perl Lua 5.1 interpreter bundled with this
project (`lua/PureLua/`). Set/get behavior then matches what the official app
does for that unit, and more fields are available.

You need your Midea account once, to download the script. After that,
control is local and needs no account.

**`ac-00000Q1B.pl`** in this repo is one such script, already built, for the
**00000Q1B** model only. To see whether that is your model, look at the `sn`
that `ac.pl --discover` prints: if it contains `Q1B` (for example
`P0000000Q1B…`), this script fits. Otherwise build your own as below. The
ready-made script carries no serial number (see below); for 00000Q1B units
that makes no difference.

### Build it: one command

```sh
export MIDEA_EMAIL='you@example.com'
export MIDEA_PASSWORD='...'

# Every 0xAC appliance on the account, one bundled script each
lua/download_and_bundle.pl --out ./bundled

# Just one appliance (id from: ac-check.pl --list)
lua/download_and_bundle.pl --out ./bundled --device-id <APPLIANCE_ID>

# Or pass credentials as flags instead of env vars
lua/download_and_bundle.pl --out ./bundled --user you@example.com --pass '...'
```

This logs in, downloads each appliance's protocol script, and writes a
self-contained `ac-<script-name>.pl` into `./bundled/` for each, named after
the protocol script, e.g. `ac-T_0000_AC_00000Q1B_2024013001.pl`. It needs no
other files: copy it anywhere with Perl (a router, a NAS, …).

Each bundle also carries that appliance's serial number. Protocol scripts
read the model code from it and encode or decode some fields differently
for particular models, so a bundle built for one unit is meant for that
unit. The serial appears to include the Wi‑Fi module's MAC address: keep
the bundle to yourself rather than publishing it.

### Use it

Same `--get` / `--set` shape as `ac.pl`, but flag names come from the device
script's own field names:

```sh
./bundled/ac-<script-name>.pl --ip 192.168.1.2 --get
./bundled/ac-<script-name>.pl --ip 192.168.1.2 --set --power on --mode cool --temperature 24 --eco on
```

The `--set` flags are the fields your model's protocol script reads, so
they differ between models. `--help` lists them, read from the script
itself, with the values or bounds the script checks:

```sh
./bundled/ac-<script-name>.pl --help
ac-ng.pl --lua lua/<model>.lua --help
```

Typical ones:

| Option | Values |
|--------|--------|
| `--power` | `on` / `off` |
| `--mode` | `auto` `cool` `dry` `heat` `fan` (some models add more) |
| `--temperature` | the model's range, e.g. `16..30` (step 0.5) |
| `--wind_speed` | `auto` `high` `medium` `low` `silent`, or a raw number |
| `--eco` `--dry` `--ptc` `--tubro` (turbo) `--purifier` `--prevent_cold` `--power_saving` `--comfort_sleep` `--wind_swing_lr` `--wind_swing_ud` … | `on` / `off` |

A flag the script does not read is refused. `--get` with no flags decodes
every field the device reports, including extended properties
(`self_clean`, `prevent_straight_wind`, …) that `ac.pl --caps` can't see.
Extended properties the unit does not have are left out rather than shown
with a value: the unit answers them with an empty entry.

`--token`, `--key` and `--device-id` are not model fields: they switch the
same `--get`/`--set` to LAN V3 and combine with any of the flags above; see
[Cloud + LAN V3](#cloud--lan-v3-ac-cloudpl--experimental).

### Doing it by hand

`download_and_bundle.pl` is these two steps glued together, for every
appliance on the account if `--device-id` is omitted:

1. `ac-check.pl --device-id <ID> --lua` downloads that appliance's protocol
   script (a `.lua` file) to the current directory. It needs credentials,
   same as above: either
   `ac-check.pl --user you@example.com --pass '...' --device-id <ID> --lua`
   or `export MIDEA_EMAIL=... MIDEA_PASSWORD=...` first and drop
   `--user`/`--pass`.
2. `lua/bundle.pl <that .lua file> <output.pl> [serial]` packs the engine,
   `ac-ng.pl`, and that script into one standalone file (no credentials
   needed, it only touches local files). The optional serial is the one
   `ac-check.pl --list` shows; without it the bundle uses a placeholder,
   and `--sn <serial>` can supply it at run time.

`ac-ng.pl` can also run straight off the downloaded `.lua` file without
bundling, e.g. while developing:

```sh
ac-ng.pl --ip 192.168.1.2 --lua T_..._2024013001.lua --sn <SERIAL> --get
```

## Advanced

### Requirements in detail

**`ac.pl`, `ac-ng.pl`, bundled `ac-*.pl` (LAN):**
- Perl 5.10+
- Standard core modules only: `IO::Socket`, `Socket`, `POSIX`, `List::Util`

**`ac-check.pl` / `ac-cloud.pl` / `lua/download_and_bundle.pl` (cloud):**
- Perl 5.10+, `openssl`, `curl`
- `MIME::Base64`, `File::Temp`, `Getopt::Long` (core)
- `ac-cloud.pl` also needs `IO::Socket` / `Socket` for LAN V3

### Exit code for scripting

Exit `0` if the parameter is ON, `1` otherwise:

```sh
ac.pl --ip 192.168.1.2 --exit power && echo "AC is on"
ac.pl --ip 192.168.1.2 --exit power || echo "AC is off"
```

`--exit` accepts any boolean field from the parameter table (plus `error`).

### Output formatting

Output format is fully configurable for integration with home automation
systems:

```sh
# Formatted JSON
ac.pl --ip 192.168.1.2 --get \
  --begin '{\n\t' --end '\n}\n' --delimiter ',\n\t' --quote '"' --unquote_num

# Compact JSON
ac.pl --ip 192.168.1.2 --get \
  --begin '{' --end '}' --delimiter ',' --quote '"' --unquote_num

# JSON array of values
ac.pl --ip 192.168.1.2 --get --value \
  --begin '[' --end ']' --delimiter ',' --quote '"' --unquote_num
```

| Option | Default | Description |
|--------|---------|-------------|
| `--value` | — | Print values only, without field names |
| `--begin` | — | String prepended to output |
| `--end` | `\n` | String appended to output |
| `--separator` | `:` | Between field name and value |
| `--delimiter` | `\n` | Between fields |
| `--quote` | — | Wrap names and values in this string |
| `--unquote_num` | — | Skip quoting for numeric values |

### Protocol

`ac.pl` and `ac-ng.pl` communicate with the device over **TCP 6444**
(discovery on **UDP 6445**) using the Midea LAN V2 binary protocol
(`0x5A5A` frames) with AES-128-ECB and the default key. The AES
implementation is self-contained pure Perl; no compiled modules are required.

### Cloud iCheck (`ac-check.pl`)

Cloud diagnostics for MSmartLife / SmartHome overseas (appId `1010`). Needs
**Perl + openssl + curl**. Credentials via env or flags (never hardcode in
the file).

iCheck is **not** a direct MAS alias: the app wraps calls as
`/v1/app2base/data/transmit` with `param.serviceUrl=/orac-check/icheck/...`
and AES-128-CBC session keys derived after login.

```sh
# Credentials via flags
ac-check.pl --user EMAIL --pass PASS --list
ac-check.pl --user EMAIL --pass PASS --device-id <APPLIANCE_ID> --start --more
ac-check.pl --user EMAIL --pass PASS --device-id <APPLIANCE_ID> --history
ac-check.pl --user EMAIL --pass PASS --device-id <APPLIANCE_ID> \
  --history-id <HISTORY_ID> --details
ac-check.pl --user EMAIL --pass PASS --device-id <APPLIANCE_ID> --lua

# Or via environment (same commands without --user/--pass)
export MIDEA_EMAIL='you@example.com'
export MIDEA_PASSWORD='...'
ac-check.pl --list
ac-check.pl --device-id <APPLIANCE_ID> --start --more
```

| Option | Description |
|--------|-------------|
| `--user EMAIL` | MSmartLife / SmartHome account email |
| `--pass PASS` | Account password |
| `--list` | List appliances |
| `--device-id ID` | Cloud appliance id (from `--list`) |
| `--lua` | Download this appliance's device-specific protocol lua script to `./` |
| `--start` | Start iCheck, wait for `historyId`, then `--details` |
| `--details` | Fault details (`history/detail` when `--history-id` is set) |
| `--more` | Full checkMore catalog (needs `historyId` from start or flag) |
| `--history` | History list |
| `--history-id ID` | Specific past run |
| `--region R` | `us` / `eu` / … (optional; omit to auto-probe) |
| `--poll SEC` | Wait budget while `historyId` is still `1` |
| `--debug` | Redacted request/response on stderr |

`--region` can be omitted: the script probes MAS hosts (US is tried first).

### Cloud + LAN V3 (`ac-cloud.pl`) — experimental

For Wi‑Fi modules that speak **LAN V3** (`0x8370`): the local session is
locked to a cloud-issued `token`/`key`, so the default AES key used by
`ac.pl` is not enough. `ac-cloud.pl` logs into SmartHome and fetches those
keys; `ac-ng.pl` and the bundled `ac-*.pl` scripts then do the V3 handshake
on port `6444` and run their usual `--get`/`--set` over it.

The cloud issues two token/key pairs per appliance, and only one of them
works with the module:

1. `ac-cloud.pl --get` tries both, reports which one the module accepted
   and prints the status reply frame as hex.
2. `ac-cloud.pl --token` prints both pairs; pass the accepted one, with
   the appliance id, to `ac-ng.pl` or your bundled script:

   ```sh
   ./ac-T_0000_AC_xxx.pl --ip 192.168.1.2 --get \
     --token <TOKEN> --key <KEY> --device-id <APPLIANCE_ID>

   ./ac-T_0000_AC_xxx.pl --ip 192.168.1.2 --set --power on --temperature 24 \
     --token <TOKEN> --key <KEY> --device-id <APPLIANCE_ID>
   ```

   The `--set` flags are your model's, as `--help` lists them (see
   [Use it](#use-it)); the three V3 flags go along with any of them. If the
   module does not answer the V3 handshake, the script says so and points
   out that a unit answering `ac.pl --get` is a LAN V2 module that needs no
   V3 keys.

None of this has been run against a real V3-locked unit; it is tested
against a simulated module only. If you have a V3 unit and can confirm it
works (or report what fails, with `--debug`), a PR or an issue would be
very welcome.

If your unit already answers **V2** with the default key (most older /
unbound modules; check with `ac.pl --ip <addr> --get`), use **`ac.pl`**
instead.

```sh
# List appliances
ac-cloud.pl --user EMAIL --pass PASS --list

# Fetch V3 token/key for an appliance (prints hex)
ac-cloud.pl --user EMAIL --pass PASS --device-id <APPLIANCE_ID> --token

# V3 handshake + status over LAN (cloud login to obtain keys)
ac-cloud.pl --ip 192.168.1.2 --device-id <APPLIANCE_ID> \
  --user EMAIL --pass PASS --get

# Same with keys already known (no login)
ac-cloud.pl --ip 192.168.1.2 --token-hex <TOKEN> --key-hex <KEY> --get

# Last-resort try of midealan preset keys (no cloud)
ac-cloud.pl --ip 192.168.1.2 --preset-keys --get
```

| Option | Description |
|--------|-------------|
| `--user EMAIL` / `--pass PASS` | Cloud credentials (or `MIDEA_EMAIL` / `MIDEA_PASSWORD`) |
| `--list` | List cloud appliances |
| `--device-id ID` | Appliance id (from `--list`) |
| `--token` | Print cloud V3 `token`/`key` hex for `--device-id` |
| `--ip HOST` | Device LAN address (port 6444) |
| `--get` | V3 authenticate (each token/key pair in turn) + status query |
| `--token-hex` / `--key-hex` | Use known keys instead of fetching from cloud |
| `--preset-keys` | Try built-in midealan default keys (no cloud) |
| `--region R` | `us` / `eu` / … (optional; omit to auto-probe) |
| `--debug` | Redacted protocol dump on stderr |
