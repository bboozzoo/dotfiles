# Project Architecture & File Layout Summary

This is an **Ansible-based infrastructure automation** project for managing Raspberry Pi deployments. There are **two separate Ansible projects**: the main infra repo and `ansible-pihole/`.

## Directory Structure

```
./                                          # Main infrastructure repository
├── ansible.cfg                              # Ansible config (roles_path)
├── apt-upgrade.yaml                         # Update DEB/RPM packages
├── data/                                    # Data directory (empty currently)
├── docker-host.yaml                         # Docker host setup
├── homeassistant/                           # HomeAssistant compose.yml
│   └── compose.yml                          # HA container config
├── inventory                                 # Main inventory directory
│   └── home.yaml                            # Hosts & group definitions
├── ping.yaml                                # Connectivity check playbook
├── requirements.yaml                        # Python collections (community.general)
├── site.yaml                                # Inventory groups + role assignments
├── playbooks/                               # Ansible playbooks
│   ├── bootstrap-pi.yaml                    # First-time Pi setup
│   ├── pi-hole.yaml                         # Run pihole + docker roles
│   ├── pi-homeassistant.yaml                # Run HA + terraform + docker
│   ├── pi-homeassistant-update.yaml         # Update HA container only
│   ├── shutdown-pi.yaml                     # Shutdown all Pis
│   ├── update-packages.yaml                 # Update system packages
│   ├── tailscale.yaml                       # Install/configure Tailscale
│   └── ups.yaml                             # Run UPSC/NUT monitoring role
├── roles/                                   # Ansible role definitions
│   ├── bootstrap/handlers/main.yaml        # Lock password, set aliases, timezone, hostname
│   │   └── tasks/main.yaml                 # Install dhcpcd, configure DNS, reboot
│   ├── docker/handlers/main.yaml            # Restart Docker daemon
│   │   └── tasks/main.yaml                 # Add user to docker group, enable IPv6
│   ├── homeassistant/tasks/main.yaml        # Create HA state dir, copy terraform, start HA container
│   ├── pihole-ansible/tasks/main.yaml       # (in ansible-pihole/) Start/Update Pi-hole container
│   │   └── main.yaml                        # Check container health via /admin endpoint
│   ├── pihole/tasks/main.yaml               # (in ansible-pihole/) Create dir, start/update Pi-hole
│   │   └── main.yaml                        # Same as above — start/Update Pi-hole container
│   ├── sync/handlers/main.yaml              # Cron job: run rsync between Pi-hole instances twice/day
│   │   └── tasks/main.yaml                 # Create /home/<user>/pihole dir, configure docker container
│   │       ─── Volumes: /etc/pihole → host path; capabilities include SYS_NICE, etc.
│   ├── sync/templates/pihole_sync.j2        # Rsync configuration template
│   ├── systemd-resolved/handlers/main.yaml  # Restart systemd-resolved service
│   │   └── tasks/main.yaml                 # Disable local DNS stub via /etc/systemd/resolved.conf.d/00-disable-stub.conf
│   ├── tailscale-vpn/tasks/main.yaml         # Add Tailscale GPG key, install tailscale apt repo + package
│   ├── terraform/handlers/main.yaml          # Run terraform init & apply
│   │   └── tasks/main.yaml                 # Provision HA and Pi-hole Docker containers via kreuzwerker/docker provider
│   │       ─── Variables: local_config_path, webui_password, dns listening mode
│   ├── updates/handlers/main.yaml            # Flush apt cache, reboot if packages changed
│   │   └── tasks/main.yaml                 # Update all packages with autoremove
│   └── upsd/files/nut.conf                  # MODE=netserver (NUT server accepts network connections)
│       ├── files/ups.conf                   # [eaton] driver = usbhid-ups, port = auto
│       │   └── files/usbhid.conf             # USB HID quirks for device detection
│       ├── handlers/main.yaml               # Verification: ensure /etc/nut/upsd.conf exists
│       │   └── tasks/main.yaml              # Core change: LISTEN * 3493 (bind to all interfaces on port 3493)
│           ─── User accounts defined in [monitor] section: nobody, ups, monitor, nut
├── playbooks/                               # See above
└── requirements.yaml                        # collections: community.general

ansible-pihole/                              # Separate Ansible project for Pi-hole HA setup
├── bootstrap-pihole.yaml                    # First-time run: bootstrap + docker + pihole roles
│   └── update-pihole.yaml                   # Subsequent runs: updates only (faster)
├── keepalived.yaml                          # High availability failover between Pi-hole instances
│   └── sync.yaml                            # Rsync settings between primary/secondary
├── README.md                                # Full documentation of the pi-hole project
├── inventory.yaml                           # Pi-hole host groups (pi_hole, pihole_vip_ipv4, priority)
│   ├── start_keepalived.yaml                # Stop keepalived before updates to shift VIP
│   └── stop_keepalived.yaml                 # Reverse of above
└── roles/                                   # Same as main repo but scoped for Pi-hole only
    ├── bootstrap/tasks/main.yaml            # Lock password, set aliases, timezone, hostname, DHCP config
    ├── docker/tasks/main.yaml               # Add Docker apt key/repo/package, add user to docker group
    ├── pihole/tasks/main.yaml                # Create pihole dir, start/update container, verify /admin endpoint
    └── sync/templates/pihole_sync.j2        # Rsync configuration template

homeassistant/                               # HomeAssistant compose (not managed by Terraform in main repo)
├── compose.yml                              # HA container: ghcr.io/home-assistant/stable
│   ├── volumes: /PATH_TO_YOUR_CONFIG:/config
│   ├── volumes: /etc/localtime:/etc/localtime:ro
│   └── network_mode: host, restart: unless-stopped

terraform/                                   # Terraform state + configs for Docker provisioning
├── homeassistant/main.tf                   # ghcr.io/home-assistant/stable container via kreuzwerker/docker
│   ├── variables.tf                         # local_config_path variable
│   └── .terraform.lock.hcl
└── pihole/main.tf                          # pihole/pihole:latest container with ports 80/53, env vars
    ├── variables.tf                         # webui_password, dns_listeningmode, etc.
    └── .terraform.lock.hcl

inventory/home.yaml                           # Hosts & groups (see site.yaml for role assignments)
├── ungroupped:                              # Raw host definitions
│   └── pi:                                  # dca632b7b4e2.local (&pi4b8gb), b827eb5617a4.local (&pi3b1gb)
├── pi_home_assistant_controller:             # Docker + Terraform + HomeAssistant roles
│   └── dca632b7b4e2.local:                  # ha_project_path: "/root/homeassistant" (Docker volume mount path)
├── pi_hole:                                 # Pi-hole specific settings
│   └── dca632b7b4e2.local:                  # pihole_project_path, pihole_dns_listeningmode, webui_password, http_port
├── pi_ups_monitor:                          # UPSC/NUT monitoring role (where changes live)
│   └── dca632b7b4e2.local:
├── tailscale_vpn_gw:                        # Tailscale VPN gateways (both Pis)
├── laptops:                                # carrack.local
├── apt:                                     # Both Pis (DEB packages)
└── zypper, yum, pacman:                    # Other OS groups (unused currently)

# TODO: Add pihole-ansible, sync, systemd-resolved, tailscale-vpn, terraform, updates roles to the directory structure above.
```
