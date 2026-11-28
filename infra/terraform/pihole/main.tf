terraform {
  required_providers {
    docker = {
      source  = "kreuzwerker/docker"
      version = "3.6.2"
    }
  }
}

provider "docker" {}

resource "docker_image" "pihole" {
  name         = "pihole/pihole:latest"
  keep_locally = true
}

resource "docker_container" "pihole" {
  image      = docker_image.pihole.image_id
  name       = "pihole"
  log_driver = "journald"
  restart    = "unless-stopped"

  capabilities {
    add = ["NET_ADMIN", "SYS_NICE"]
  }

  ports {
    internal = 80
    external = var.webui_http_port
    protocol = "tcp"
  }
  ports {
    ip       = var.lan_ip
    internal = 53
    external = 53
    protocol = "tcp"
  }
  ports {
    ip       = var.lan_ip
    internal = 53
    external = 53
    protocol = "udp"
  }

  env = [
    "FTLCONF_webserver_api_password=${var.webui_password}",
    "FTLCONF_dns_listeningMode=${var.dns_listeningmode}",
    "FTLCONF_dns_upstreams=${var.dns_upstreams}",
    "FTLCONF_dns_revServers=${var.dns_revservers}",
    "TZ=${var.timezone}",
  ]

  volumes {
    container_path = "/etc/pihole"
    host_path      = var.local_config_path
  }

}
