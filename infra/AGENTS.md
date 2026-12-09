# Project Architecture & File Layout Summary

This is an **Ansible-based infrastructure automation** project for Raspberry Pi deployments. It
manages the home Pis (HA controller, Pi-hole, UPS monitoring, Tailscale) via
`inventory/hosts-*.yaml` (see "Inventory" below); containers are provisioned with **Terraform**
(`terraform/`).

`ansible-pihole/` (a vendored clone of github.com/shaderecker/ansible-pihole, its own inventory and
roles, different `docker`/`pihole`/`sync` implementations) was removed in favour of this project's
own Pi-hole role. Do not resurrect it by copying role names from it — same names, different behaviour.

## Common commands (see README.md)

```bash
ansible all -m ping                                            # connectivity check
ansible-playbook site-home.yaml                                # converge the home site
ansible-playbook site-dzialka.yaml                             # converge the dzialka site
ansible-playbook playbooks/update-packages.yaml -e target_site=home
ansible-playbook playbooks/pi-homeassistant-update.yaml -e target_site=home
```

Every play is fenced to one site: `hosts: "<capability_group>:&{{ target_site }}"`. Run
`site-<name>.yaml` (a 3-line wrapper) or pass `-e target_site=<home|dzialka>`; running any
playbook without it fails with `'target_site' is undefined`. `--limit` can narrow such a run
further but can never widen it to another site.

## Main repo layout

```
ansible.cfg                          # roles_path=./roles, inventory=./inventory
site.yaml                            # Site converge, NOT runnable bare: every play is
                                     #   "<capability>:&{{ target_site }}" → docker_snap, pihole,
                                     #   home_assistant_controller, ups_monitor, tailscale_vpn_gw
site-home.yaml                       # 3-line wrapper: imports site.yaml with target_site: home
site-dzialka.yaml                    # 3-line wrapper: imports site.yaml with target_site: dzialka.
requirements.yaml                    # Collections: community.general (others used but not listed: community.docker, community.crypto, ansible.posix)
playbooks/
  bootstrap-pi.yaml                  # Inline tasks (no role): set hostname from MAC, /etc/hosts, disable cloud-init, reboot. hosts: all
  pi-hole.yaml                       # hosts pihole → docker + terraform + pihole
  pi-hole-update.yaml                # hosts pihole → pihole
  pi-homeassistant.yaml              # hosts home_assistant_controller → docker + terraform + homeassistant
  pi-homeassistant-update.yaml       # hosts home_assistant_controller → homeassistant
  tailscale.yaml                     # hosts tailscale_vpn_gw, serial:1 → tailscale-vpn
  update-packages.yaml               # apt_support (apt) + yum_support (yum) plays; reboots when needed. No zypper play yet
  snap-update.yaml                   # hosts snap_support, serial:1: `snap refresh --list` gate, then `snap refresh`.
                                     #   Can bounce dockerd (docker snap) — not wired into site.yaml
  ups.yaml                           # hosts ups_monitor, serial:1 → upsd
docker-host.yaml                     # hosts docker_snap, serial:1 → docker (top-level playbook)
inventory/hosts-*.yaml               # One file per site/location — see "Inventory" below
inventory/doc.yaml                   # Group glossary. MUST be updated in the same commit as any group change
homeassistant/compose.yml            # Standalone HA compose (not used by the playbooks)
terraform/
  homeassistant/{main.tf,variables.tf}        # docker_container via kreuzwerker/docker 3.6.2, image ghcr.io/home-assistant/home-assistant:stable
  pihole/{main.tf,variables.tf,.terraform.lock.hcl}  # pihole/pihole:latest, ports 80→webui_http_port, 53/53, env TZ/api_password/listeningMode
roles/
  docker/            # Installs the Docker SNAP (community.general.snap). Handler: restart snap.docker.dockerd
  terraform/         # Installs the terraform apt package (Hashicorp repo). No handlers.
  homeassistant/     # Creates {{ha_project_path}} + config dir, copies terraform/homeassistant/, runs terraform (local_config_path var).
                     #   ha_project_path comes from group_vars/home_assistant_controller.yaml
  pihole/            # Copies terraform/pihole/ and runs terraform (local_config_path, dns_listeningmode, webui_password, webui_http_port vars).
  tailscale-vpn/     # Tailscale apt repo (ubuntu/noble) + install
  upsd/              # NUT: installs nut, copies files/usbhid.conf, blockinfile for upsd.conf (LISTEN * 3493), upsd.users, MODE=netserver;
                     #   verifies with `upsc ups0`. files/ also has nut.conf + ups.conf (not used by tasks).
                     #   ⚠️ Handler runs `upsc eaton` but the UPS entry is named `ups0` — inconsistent
```

### Inventory (`inventory/`)

Ansible merges every file in the directory (`ansible.cfg`: `inventory = ./inventory`). Each host is
declared in exactly **one** `hosts-*.yaml` — duplicate host entries merge silently, later file wins.

- `inventory/hosts-home.yaml` — site `home` (dca632b7b4e2.local, Pi 4B 8GB)
  - `pihole` — vars live in `group_vars/`, see below
  - `ups_monitor`, `tailscale_vpn_gw`, `apt_support`, `snap_support`, `docker_snap`, `raspberrypi`
  - `home_assistant_controller` — empty (host moved out); `yum_support` — empty (sloop.local dropped)
- `inventory/hosts-dzialka.yaml` — site `dzialka` (b827eb5617a4.local, Pi 3B 1GB):
  `tailscale_vpn_gw`, `apt_support`, `snap_support`, `raspberrypi`
- `inventory/hosts-laptops.yaml` — `laptops` (carrack.local)
- `inventory/doc.yaml` — group glossary, one comment per group. It also declares groups that exist
  purely as documentation: `nas` names the UNAS (`unas.localdomain` = 192.168.1.227, HTTP/NFS only,
  no sshd), so it shows up in `ansible-inventory --graph` without inventing a host Ansible could
  never connect to

Variables, one file per axis — a value that varies by site belongs in the site file, not on a host:

- `inventory/group_vars/home_assistant_controller.yaml` — capability values: `ha_project_path`
  (`/root/homeassistant`, forced by the docker snap's writable-path rules)
- `inventory/group_vars/pihole.yaml` — capability defaults (`pihole_project_path`,
  `pihole_dns_listeningmode`, `pihole_dns_upstreams`, `pihole_webui_http_port`) plus the vaulted
  `pihole_webui_password`, shared by all sites
- `inventory/group_vars/home.yaml` — site values: `pihole_lan_ip`, `pihole_dns_revservers`
- `inventory/group_vars/dzialka.yaml` — placeholder; that Pi is not a Pi-hole host yet, so the
  two site values are still commented out

Group axes:

- **location** — `home`, `dzialka`
- **what runs there** — `pihole`, `ups_monitor`, `tailscale_vpn_gw`, `home_assistant_controller`, `docker_snap`
- **how packages are managed** — `apt_support`, `yum_support`, `snap_support`
- **hardware** — `raspberrypi`, `laptops`

A host belongs to **at most one** location group: the `:&{{ target_site }}` intersection drops
anything without one, and two site groups on one host would silently let one site's `group_vars` win.
`laptops` is a hardware group, not a location — carrack.local is therefore outside every site run.

**Adding, renaming or removing a group means updating `inventory/doc.yaml` in the same commit.**
Playbooks reference groups by name; a group that no longer exists makes a play match 0 hosts with
only a warning, so a silent no-op is the default failure mode.

## Gotchas / known issues

- The systemd-resolved DNS stub listener is enabled **on purpose**: it holds `127.0.0.53:53`, which is why
`terraform/pihole` binds DNS to `pihole_lan_ip` instead of `0.0.0.0`. The role that would disable it
(`systemd-resolved`) was removed; recover it with `git show 11420aa:infra/roles/systemd-resolved/tasks/main.yaml`.
- Every playbook needs `-e target_site=<home|dzialka>` (or a `site-*.yaml` wrapper); a `--syntax-check`
  sweep needs the same flag, otherwise it stops on `'target_site' is undefined`.
- Package updates are deliberately not part of the converge: `update-packages.yaml` upgrades and may
  reboot, `snap-update.yaml` can bounce dockerd.
- `roles/upsd` handler verifies `upsc eaton` but the UPS is defined as `ups0`.
- `inventory/doc.yaml` is parsed as inventory (it only works because it is valid YAML inventory). A group
glossary left behind after a rename keeps the old group defined but empty, which makes affected plays
match 0 hosts *without* a warning.
- `requirements.yaml` lists only `community.general`, but roles/playbooks also use `community.docker`, `community.crypto`, `ansible.posix`, `community.general.snap` — install these collections on the controller.
- `homeassistant/compose.yml` and `terraform/` both define the HA container — the playbooks use the terraform one; the compose file appears to be a manual alternative.
