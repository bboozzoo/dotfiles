# Run from this directory: make check
ANSIBLE_LINT ?= ansible-lint

.PHONY: check
check:  ## lint playbooks, roles and inventory (config: .ansible-lint)
	$(ANSIBLE_LINT)
