# Infra audit — open items

Model this repo follows: **inventory = hosts, groups, vars** (three axes: location,
capability); **playbooks = group → roles**. Items below are the gaps found against that
model, ordered as found. Address one at a time.

Last review: **1, 2, 3 closed; 5 partly closed; 4, 6, 7, 8 open.**

Re-verify the whole list with:

```bash
ansible-inventory --graph
ansible-playbook site.yaml --list-hosts
for pb in playbooks/*.yaml docker-host.yaml; do echo "== $pb"; ansible-playbook $pb --list-hosts; done
```

## 4. `ha_project_path` is undefined — OPEN

Consumed by `roles/homeassistant/tasks/main.yaml`, defined nowhere (only a commented-out
line). Latent while `home_assistant_controller` has 0 hosts; the first run after re-adding a
host fails on an undefined var. Fix: define in inventory (site/host vars) or drop the HA
plays until the host returns.

## 6. Roles with no play — OPEN

`bootstrap`, `sync`, `systemd-resolved`, `updates` are never referenced by a playbook, so
their capability is not represented in inventory. `systemd-resolved` is deliberately off for
now: pihole binds 53 on a single LAN address because the stub listener stays enabled.

## 7. Dead artifacts — OPEN

`apt-upgrade.yaml` (task fragment, no `hosts:` — not runnable as a playbook) and the empty
`- hosts: all` play at `site.yaml:3` (matches 3 hosts, does nothing).

## 8. Location groups are inert — OPEN

`home` and `dzialka` are never targeted by a play, so location currently has no effect on
any run and a bare `ansible-playbook site.yaml` still converges every host in every site.

Fix (agreed design): every play uses `hosts: "<capability_group>:&{{ target_site }}"`,
with root wrappers `site-home.yaml` / `site-dzialka.yaml` setting `target_site` via
`import_playbook` vars. Running a shared playbook without `target_site` then fails hard
instead of converging everything.

# Closed

## 1. Playbooks bypassed the capability groups (`hosts: all`) — CLOSED

`tailscale.yaml`, `ups.yaml`, `docker-host.yaml` now target `tailscale_vpn_gw`,
`ups_monitor`, `docker_snap`; `bootstrap-pi.yaml` targets `raspberrypi` (2 Pis, laptop
excluded). The shutdown playbook was removed in favour of an explicit ad-hoc target:
`ansible <host> -b -m community.general.shutdown`.

## 2. `pihole_*` values sat on the capability axis — CLOSED

They were host vars on the single `pihole` host, mixing two axes: site values
(`pihole_lan_ip`, `pihole_dns_revservers` — this LAN's subnet and router) and capability defaults
(`pihole_project_path`, `pihole_dns_listeningmode`, `pihole_dns_upstreams`, `pihole_webui_http_port`).

Now split into `group_vars/pihole.yaml` (capability defaults + the vaulted `pihole_webui_password`,
shared across sites but scoped to pihole hosts), `group_vars/home.yaml` (site values) and a
`group_vars/dzialka.yaml` placeholder. Adding a second Pi-hole host no longer requires copying
seven vars, only its two site values.

## 3. Two hosts had no location group — CLOSED

Resolved by dropping the hosts: `sloop.local`, `galeon.local` and the `zypper` group were
removed in `infra: drop some hosts`; `yum_support` remains declared but empty.

## 5. Capability groups with no play — PARTLY CLOSED

`apt_support` and `yum_support` are used by `update-packages.yaml`. `snap_support` is
intentional: it gathers hosts with snaps so a future snap-update playbook has a target.

# Docs upkeep

`inventory/doc.yaml` is the group glossary and is parsed as inventory. Adding, renaming or
removing a group means updating `doc.yaml` and `AGENTS.md` in the same commit. Compare with:

```bash
ansible-inventory --graph   # authoritative group list
```
