variable "dns_revservers" {
  type        = string
  description = "Conditional forwarding: <enabled>,<cidr>,<server>,<domain>"
}

variable "dns_upstreams" {
  type        = string
  description = "Upstream DNS servers, semicolon separated"
}

variable "lan_ip" {
  type        = string
  description = "Host LAN address to bind DNS on; systemd-resolved keeps the stub listener"
}

variable "local_config_path" {}

variable "dns_listeningmode" {}

variable "webui_password" {
  type        = string
  description = "Web UI password"
}

variable "webui_http_port" {
  type        = number
  description = "Web UI port (HTTP)"
}

variable "timezone" {
  type        = string
  description = "Timezone"
}
