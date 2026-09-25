# Project Architecture & File Layout Summary

This is an **Ansible-based infrastructure automation** project for Raspberry Pi deployments. There are **two independent Ansible projects**:

1. **Main repo (`./`)** — manages the home Pis (HA controller, Pi-hole, UPS monitoring, Tailscale) via `inventory/home.yaml`. Containers are provisioned with **Terraform** (`terraform/`).
2. **`ansible-pihole/`** — a self-contained project (own inventory `inventory.yaml`, own roles) for bootstrapping Pi(s) running Pi-hole with optional **keepalived HA** and **rsync sync**. Containers are managed directly with `community.docker.docker_container`.

They share no roles or inventories — do not assume a role with the same name in both projects does the same thing (e.g. `docker`, `pihole`, `sync` behave very differently).

## Common commands (see README.md)

```bash
ansible all -m ping                                            # connectivity check
ansible-playbook --limit dca632b7b4e2.local -v playbooks/update-packages.yaml
ansible-playbook --limit dca632b7b4e2.local -v playbooks/pi-homeassistant-update.yaml
```

In `ansible-pihole/`: `ansible-playbook -i inventory.yaml bootstrap-pihole.yaml` (first run), `update-pihole.yaml` (subsequent), `keepalived.yaml`, `sync.yaml` (see its README.md).

## Main repo layout

```
ansible.cfg                          # roles_path=./roles, inventory=./inventory
site.yaml                            # Playbook (not inventory): pi_home_assistant_controller → docker+terraform+homeassistant;
                                     #   pi_ups_monitor → upsd. NOTE: first play is an empty "- hosts: all"
requirements.yaml                    # Collections: community.general (others used but not listed: community.docker, community.crypto, ansible.posix)
playbooks/
  bootstrap-pi.yaml                  # Inline tasks (no role): set hostname from MAC, /etc/hosts, disable cloud-init, reboot
  pi-hole.yaml                       # hosts pi_hole → systemd-resolved + pihole
  pi-hole-update.yaml                # hosts pi_hole → pihole
  pi-homeassistant.yaml              # hosts pi_home_assistant_controller → docker + terraform + homeassistant
  pi-homeassistant-update.yaml       # hosts pi_home_assistant_controller → homeassistant
  tailscale.yaml                     # hosts all, serial:1 → tailscale-vpn
  update-packages.yaml               # apt + yum group plays (zypper is a TODO); reboots when needed
  ups.yaml                           # hosts all, serial:1 → upsd
  shutdown-pi.yaml                   # hosts all → community.general.shutdown
docker-host.yaml                     # hosts all, serial:1 → docker (top-level playbook)
apt-upgrade.yaml                     # TASK FRAGMENT (no hosts line), apt-only — not runnable as a playbook
inventory/home.yaml                  # See "Inventory" below
homeassistant/compose.yml            # Standalone HA compose (not used by the playbooks)
terraform/
  homeassistant/{main.tf,variables.tf}        # docker_container via kreuzwerker/docker 3.6.2, image ghcr.io/home-assistant/home-assistant:stable
  pihole/{main.tf,variables.tf,.terraform.lock.hcl}  # pihole/pihole:latest, ports 80→webui_http_port, 53/53, env TZ/api_password/listeningMode
roles/
  docker/            # Installs the Docker SNAP (community.general.snap). Handler: restart snap.docker.dockerd
  terraform/         # Installs the terraform apt package (Hashicorp repo). No handlers.
  homeassistant/     # Creates {{ha_project_path}} + config dir, copies terraform/homeassistant/, runs terraform (local_config_path var)
  pihole/            # Copies terraform/pihole/ and runs terraform (local_config_path, dns_listeningmode, webui_password, webui_http_port vars).
                     #   ⚠️ Quirk: first task creates {{ ha_project_path }} dir (HA variable), second creates {{ pihole_project_path }}/config
  systemd-resolved/  # Disables DNS stub listener (resolved.conf.d/00-disable-stub.conf), re-links /etc/resolv.conf
  tailscale-vpn/     # Tailscale apt repo (ubuntu/noble) + install
  upsd/              # NUT: installs nut, copies files/usbhid.conf, blockinfile for upsd.conf (LISTEN * 3493), upsd.users, MODE=netserver;
                     #   verifies with `upsc ups0`. files/ also has nut.conf + ups.conf (not used by tasks).
                     #   ⚠️ Handler runs `upsc eaton` but the UPS entry is named `ups0` — inconsistent
  # --- roles NOT referenced by any playbook (dead/legacy): ---
  bootstrap/         # Lock password, bashrc aliases, timezone, hostname, dhcpcd + static DNS (superseded by playbooks/bootstrap-pi.yaml)
  pihole-ansible/    # Pi-hole via community.docker.docker_container (host network, /home/<user>/pihole → /etc/pihole, /admin health check)
  sync/              # ssh keypair + pihole_sync.sh (templates/pihole_sync.j2) + cron at 02:00/14:00 (rsync pihole settings between hosts)
  updates/           # apt dist-upgrade + reboot if /var/run/reboot-required exists (no handlers dir)
```

### Inventory (`inventory/home.yaml`)

- `pi` — dca632b7b4e2.local (Pi 4B 8GB), b827eb5617a4.local (Pi 3B 1GB), with `&pi4b8gb`/`&pi3b1gb` anchors
- `pi_home_assistant_controller` — dca632b7b4e2.local; vars: `ha_project_path=/root/homeassistant` (docker-snap writable-path limit)
- `pi_hole` — dca632b7b4e2.local; vars: `pihole_project_path=/root/pihole`, `pihole_dns_listeningmode=all`, `pihole_webui_password`, `pihole_webui_http_port=8880`
- `pi_ups_monitor` — dca632b7b4e2.local
- `tailscale_vpn_gw` — both Pis
- `laptops` — carrack.local; `apt` — both Pis; `zypper` — carrack.local; `yum` — sloop.local; `pacman` — galeon.local
- `ungrouped` — empty

## ansible-pihole/ layout

```
README.md                              # Detailed docs of all four playbooks (read it before changing this project)
inventory.yaml                         # pihole-1 (priority 101) @ .45, pihole-2 (priority 100) @ .46;
                                       #   vars: pihole_image, ftlconf_*, pihole_vip_ipv4/ipv6, sync_target, static_dns, timezone
bootstrap-pihole.yaml                  # first run, serial:1 → stop_keepalived, bootstrap, updates, docker, pihole, start_keepalived
update-pihole.yaml                     # subsequent runs, serial:1 → stop_keepalived, updates, pihole, start_keepalived
keepalived.yaml                        # serial:1 → stop_keepalived, keepalived, start_keepalived
sync.yaml                              # serial:1 → sync
roles/
  bootstrap/        # Lock password, bashrc aliases, timezone, hostname, dhcpcd static DNS (has handlers)
  updates/          # apt dist-upgrade + reboot-if-required (no handlers)
  docker/           # Docker via APT repo (docker-ce:armhf) + user in docker group + IPv6 daemon.json (differs from main repo's snap-based role!)
  pihole/           # docker_container: host network, /home/<user>/pihole → /etc/pihole, caps, /admin health check, image prune
  keepalived/       # sysctl ip_nonlocal_bind, keepalived apt, templates/keepalived.j2 (VRRP IPv4+IPv6, track check_pihole.sh), files/check_pihole.sh
  start_keepalived/ # Start service (tolerates "service not found" for first runs)
  stop_keepalived/  # Stop service (tolerates "service not found") — run before updates so the VIP shifts to the other Pi
  sync/             # ssh keypair, templates/pihole_sync.j2 (rsync gravity.db + pihole.toml from VIP/primary), cron 02:00/14:00
```

## Gotchas / known issues

- `site.yaml` first play is an empty `- hosts: all` (no tasks) — it will no-op.
- `roles/pihole` (main repo) references `ha_project_path` in its first task — copy-paste artifact.
- `roles/upsd` handler verifies `upsc eaton` but the UPS is defined as `ups0`.
- `apt-upgrade.yaml` is an orphaned task fragment, not a playbook.
- `requirements.yaml` lists only `community.general`, but roles/playbooks also use `community.docker`, `community.crypto`, `ansible.posix`, `community.general.snap` — install these collections on the controller.
- `ansible-pihole/inventory.yaml` contains a plaintext API password (comment suggests ansible-vault).
- `homeassistant/compose.yml` and `terraform/` both define the HA container — the playbooks use the terraform one; the compose file appears to be a manual alternative.
