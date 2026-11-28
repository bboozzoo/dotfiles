# Commands

Every play is fenced to one site: `hosts: "<capability>:&{{ target_site }}"` (an intersection).
Supply the site with a `site-<name>.yaml` wrapper (the converge) or with
`-e target_site=<home|dzialka>` (any single-purpose playbook). Omitting it is a hard error
(`'target_site' is undefined`) — that is the point: no run can reach the other site's hosts.
`--limit` can narrow a fenced run further, never widen it.

## Inspect

```bash
ansible all -m ping                              # connectivity
ansible-inventory --graph                        # groups and their members
ansible-inventory --host dca632b7b4e2.local      # effective variables for one host
```

## Converge a whole site

```bash
ansible-playbook site-home.yaml                  # = site.yaml -e target_site=home
ansible-playbook site-dzialka.yaml
```

Plays: `docker_snap`, `pihole`, `home_assistant_controller`, `ups_monitor`, `tailscale_vpn_gw`.
Package upgrades are deliberately not included — see below.

## One service

```bash
ansible-playbook playbooks/pi-hole.yaml                 -e target_site=home
ansible-playbook playbooks/pi-hole-update.yaml          -e target_site=home   # after bumping the tag in terraform/pihole/main.tf
ansible-playbook playbooks/ups.yaml                     -e target_site=home
ansible-playbook playbooks/tailscale.yaml               -e target_site=dzialka
ansible-playbook playbooks/pi-homeassistant.yaml        -e target_site=home
ansible-playbook playbooks/pi-homeassistant-update.yaml -e target_site=home
ansible-playbook docker-host.yaml                       -e target_site=home   # docker snap
```

## Package and snap updates

Kept out of the converge because they upgrade hosts and can reboot or bounce dockerd:

```bash
ansible-playbook playbooks/update-packages.yaml -e target_site=home   # apt upgrade + reboot if required
ansible-playbook playbooks/snap-update.yaml     -e target_site=home   # snap refresh (docker restarts dockerd)
```

## One host only

```bash
ansible-playbook playbooks/snap-update.yaml -e target_site=home --limit dca632b7b4e2.local
ansible-playbook site-home.yaml --check --diff                        # dry run
```

## Shutdown

No playbook on purpose — name the host explicitly:

```bash
ansible dca632b7b4e2.local -b -m community.general.shutdown
```

## Fresh Pi

```bash
ansible-playbook playbooks/bootstrap-pi.yaml -e target_site=home   # hostname from MAC, reboots
```

## Syntax check

The sweep needs the fence variable, otherwise it stops on the undefined-variable guard:

```bash
for pb in site*.yaml playbooks/*.yaml docker-host.yaml; do
  ansible-playbook --syntax-check "$pb" -e target_site=home || echo "FAIL $pb"
done
```

## Adding a site

1. `inventory/hosts-<site>.yaml` — the site group plus its service memberships
2. `inventory/group_vars/<site>.yaml` — values that differ per site
3. `inventory/doc.yaml` + `AGENTS.md` — group glossary and layout
4. `site-<site>.yaml` — a 3-line wrapper importing `site.yaml`
