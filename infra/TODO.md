# Infra audit — open items

Model this repo follows: **inventory = hosts, groups, vars** (three axes: location,
capability); **playbooks = group → roles**. Items below are the gaps found against that
model, ordered as found. Address one at a time.

Last review: **1–8 closed; 9 open.**

Re-verify the whole list with:

```bash
ansible-inventory --graph
ansible-playbook site.yaml --list-hosts
for pb in playbooks/*.yaml docker-host.yaml; do echo "== $pb"; ansible-playbook $pb --list-hosts; done
```

## 9. No automated check for dead groups or plays — OPEN

Issues 1 and 5 were only caught by hand, and the group renames were caught only because a
`--list-hosts` sweep was run manually. A ~15-line check would fail when a group that has hosts is
not targeted by any play, or when a play's pattern resolves to 0 hosts — with an allowlist for the
deliberate cases (`home`, `dzialka`, `laptops`, `yum_support`, `home_assistant_controller`).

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

## 4. `ha_project_path` was undefined — CLOSED

Consumed by all four tasks of `roles/homeassistant`, defined only as a commented-out host var, so
the first deploy after re-adding a host would have died on `'ha_project_path' is undefined`.

Now `inventory/group_vars/home_assistant_controller.yaml` defines it
(`/root/homeassistant`, forced by the docker snap's writable-path rules), with a comment on why.
Inert while the group has no hosts; verified that re-adding one resolves the value.

## 5. Capability groups with no play — CLOSED

`snap_support` now has `playbooks/snap-update.yaml` (gate on `snap refresh --list`, then
`snap refresh`, `serial: 1`, opt-in — snaps already auto-refresh 4x/day, this forces it now).
`apt_support` was already covered by `update-packages.yaml`. The `yum_support` play is kept
deliberately: no RPM host exists, and the group is declared empty so the pattern resolves
instead of warning.

## 6. Roles with no play — CLOSED

It was worse than "unused": `roles/{bootstrap,sync,updates,systemd-resolved}` were **not in git at
all**, and neither was `roles/pihole` — which `site.yaml` needs, so a fresh clone could not deploy.

- `roles/pihole` tracked.
- `roles/systemd-resolved` committed first (`11420aa`), then removed, so it stays
  recoverable. Its absence is deliberate: the stub listener owns `127.0.0.53:53`, which is why
  pihole binds DNS on `pihole_lan_ip` rather than `0.0.0.0`.
- `roles/{bootstrap,sync,updates}` deleted — superseded by `playbooks/bootstrap-pi.yaml` and
  `playbooks/update-packages.yaml`; they were untracked, so no history entry was lost.

## 7. Dead artifacts — CLOSED

- `apt-upgrade.yaml` deleted: a bare task list (no `hosts:`), so `ansible-playbook` rejected it with
  `'apt' is not a valid attribute for a Play`; its content duplicated `update-packages.yaml`.
- `site.yaml`'s empty `- hosts: all` play removed. It was not a no-op: a play without tasks still runs
  the implicit `Gathering Facts`, so every run SSHed into all inventory hosts, laptop included.
- `homeassistant-controller.yaml` (dangling symlink to a deleted playbook) and `ping.yaml` (duplicate
  of `ansible all -m ping`) deleted.
- `ansible-pihole/` deleted: it was a clean, unmodified clone of
  `github.com/shaderecker/ansible-pihole`, never part of this repo (its own `.git`), re-clonable.

## 8. Location groups were inert — CLOSED

Every play now reads `hosts: "<capability_group>:&{{ target_site }}"`. The site is supplied by
`site-home.yaml` / `site-dzialka.yaml` (3-line wrappers importing `site.yaml`), or by
`-e target_site=…` for the single-purpose playbooks. Running anything without it is a hard error.

Verified: `site-home.yaml` → only dca632b7b4e2; `site-dzialka.yaml` → only b827eb5617a4;
`site-dzialka.yaml --limit home` → 0 hosts everywhere; bare `site.yaml` → `'target_site' is undefined`.

`laptops` is a hardware group, so carrack.local sits outside site scope by design. `site.yaml` is now
a 5-play converge (docker_snap, pihole, home_assistant_controller, ups_monitor, tailscale_vpn_gw);
package updates stay in their own fenced playbooks because they upgrade and may reboot.

# Docs upkeep

`inventory/doc.yaml` is the group glossary and is parsed as inventory. Adding, renaming or
removing a group means updating `doc.yaml` and `AGENTS.md` in the same commit. Compare with:

```bash
ansible-inventory --graph   # authoritative group list
```
