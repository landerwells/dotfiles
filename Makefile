# Everyday commands for this flake. Run `make` to list them.
# The same names work on every machine: the OS picks the system to build.

ifeq ($(shell uname),Darwin)
REBUILD := darwin-rebuild
HOST    := macbook
else
REBUILD := nixos-rebuild
HOST    := $(shell uname -n)
endif

# Dotfiles (packages in stow/) to link on this machine: these everywhere,
# seneca included, plus the ones for programs only some machines have.
STOW := git nvim rex tmux zsh
ifeq ($(HOST),macbook)
STOW += aerospace doom ghostty karabiner linearmouse vim
else ifeq ($(HOST),epictetus)
STOW += doom ghostty hypr quickshell xdg zathura
endif

.DEFAULT_GOAL := help
.PHONY: help switch link build rollback update check fmt deploy install secret epictetus-only

help: ## List the commands
	@awk -F':.*## ' '/^[a-z-]+:.*## /{printf "  make %-9s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

switch: link ## Build this machine and switch to it
	sudo $(REBUILD) switch --flake .#$(HOST)

link: ## Link this machine's dotfiles into ~ (switch does this too)
	mkdir -p ~/.config
	stow $(STOW)

build: ## Build this machine without switching (shows whether it builds)
	$(REBUILD) build --flake .#$(HOST)

rollback: ## Switch this machine back to its previous generation
	sudo $(REBUILD) switch --rollback

update: ## Update flake.lock (epictetus also does this every night)
	nix flake update

check: ## Format check, lints, and evaluate every system
	nix flake check

fmt: ## Format every .nix file
	nix fmt

deploy: epictetus-only ## Build seneca, switch it to this checkout and link its dotfiles
	nixos-rebuild switch --flake .#seneca --target-host seneca --sudo
	rsync -a --delete --exclude=.git --exclude=/secrets --filter=':- .gitignore' ./ seneca:dotfiles/
	ssh seneca make -C dotfiles link

install: epictetus-only ## First install of seneca onto a fresh Debian box: make install IP=<ip>
	@[ -n "$(IP)" ] || { echo "usage: make install IP=<public ip>"; exit 1; }
	dir=$$(mktemp -d) && trap 'rm -rf "$$dir"' EXIT && \
	install -d -m 755 "$$dir/etc" "$$dir/etc/ssh" && \
	(cd secrets && nix run --inputs-from .. agenix -- -d seneca-host-key.age) > "$$dir/etc/ssh/ssh_host_ed25519_key" && \
	chmod 600 "$$dir/etc/ssh/ssh_host_ed25519_key" && \
	nix run github:nix-community/nixos-anywhere -- --flake .#seneca --extra-files "$$dir" root@$(IP)

secret: ## Edit a secret in secrets/: make secret NAME=seneca-tailscale-key
	@[ -n "$(NAME)" ] || { echo "usage: make secret NAME=<name, without .age>"; exit 1; }
	cd secrets && nix run --inputs-from .. agenix -- -e $(NAME).age

# seneca is x86_64-linux and small, so epictetus builds and deploys it.
epictetus-only:
	@[ "$(HOST)" = epictetus ] || { echo "Run this on epictetus: it builds seneca."; exit 1; }
