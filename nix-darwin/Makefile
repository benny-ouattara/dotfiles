# Paths and Binaries
FLAKE_DIR := $(shell dirname $(realpath $(lastword $(MAKEFILE_LIST))))
GIT_HOOKS := $(shell git -C $(shell dirname $(realpath $(lastword $(MAKEFILE_LIST)))) rev-parse --absolute-git-dir)/hooks
LOGS := $(HOME)/.logs/mcron.out.log $(HOME)/.logs/mcron.err.log \
        $(HOME)/.logs/skhd.out.log $(HOME)/.logs/skhd.err.log \
        $(HOME)/.logs/sketchybar.out.log $(HOME)/.logs/sketchybar.err.log \
        $(HOME)/.logs/backup.out.log $(HOME)/.logs/backup.err.log \
        /usr/local/var/log/yabai/yabai.out.log /usr/local/var/log/yabai/yabai.err.log

# Binaries
MAKE         ?= make
SHELL        := $(shell which bash)
DARWIN_REB   := $(shell which darwin-rebuild 2>/dev/null || echo "/run/current-system/sw/bin/darwin-rebuild")
BREW         := /usr/local/bin/brew


# Colors for the help menu
CYAN  := $(shell printf "\033[36m")
RESET := $(shell printf "\033[0m")

.DEFAULT_GOAL := help

help: ## Show this help menu
	@echo "Usage: up <target>"
	@echo ""
	@echo "Available targets:"
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | \
		awk 'BEGIN {FS = ":.*?## "}; {printf "  $(CYAN)%-20s$(RESET) %s\n", $$1, $$2}'

check-sudo:
	@sudo -v

## --- Core Deployment ---

# Home-Manager is a nix-darwin module here, so the system switch applies both.
kite: check-sudo ## Rebuild and switch nix-darwin and Home-Manager
	@echo "$(CYAN)>>> Applying Kite Flake (kite)...$(RESET)"
	@sudo $(DARWIN_REB) switch --flake $(FLAKE_DIR)#kite
	@echo "Now on generation $$(readlink /nix/var/nix/profiles/system | cut -d- -f2)"

%!: ## Suffix with ! to run a profile (e.g., make kite!)
	@echo "$(CYAN)>>> Activating profile: $*...$(RESET)"
	@sudo -v
	@sudo $(DARWIN_REB) switch --flake $(FLAKE_DIR)#$* --show-trace

## --- Services & Window Management ---

reset: kite restart-skhd restart-yabai ## Rebuild, switch and restart yabai/skhd

restart-skhd: ## Restart skhd
	@echo "$(CYAN)>>> Restarting skhd...$(RESET)"
	@launchctl kickstart -k gui/$(shell id -u)/org.nixos.skhd 2>/dev/null || true

restart-yabai: ## Restart yabai
	@echo "$(CYAN)>>> Restarting yabai...$(RESET)"
	@launchctl kickstart -k gui/$(shell id -u)/homebrew.mxcl.yabai 2>/dev/null || true

restart-%: ## Restart a service (e.g., make restart-yabai)
	@echo "$(CYAN)>>> Restarting $*...$(RESET)"
	@launchctl kickstart -k gui/$(shell id -u)/org.nixos.$* 2>/dev/null || \
	 launchctl kickstart -k gui/$(shell id -u)/homebrew.mxcl.$*

## --- Maintenance ---

build: ## Dry build a nix file and cleanup results (Usage: make build FILE=test.nix)
	@echo "$(CYAN)>>> Running nix build...$(RESET)"
	@nix build -f $(FILE)
	@rm -f result*

gc: ## Collect Nix garbage and delete old generations
	@echo "$(CYAN)>>> Collecting garbage...$(RESET)"
	@nix-collect-garbage -d

clean-safe: ## Delete system generations older than 30 days
	@echo "$(CYAN)>>> Deleting old generations (30d+)...$(RESET)"
	@sudo nix-env --delete-generations +30d -p /nix/var/nix/profiles/system
	@nix-collect-garbage

# Quick way to see what's taking up space in the Nix store
size: ## Show the size of the current system closure
	@nix path-info -Sh /run/current-system

# The previous generation may already have been garbage-collected.
diff: ## Show what changed in the last switch
	@prev=$$(ls -d /nix/var/nix/profiles/system-*-link | sort -t- -k2 -n | tail -2 | head -1); \
	if [ "$$(readlink -f $$prev)" = "$$(readlink -f /run/current-system)" ]; then \
		echo "No previous generation left to compare with."; \
	else \
		nix store diff-closures $$prev /run/current-system; \
	fi

health: ## Check the Nix daemon and store integrity
	@echo "$(CYAN)>>> Checking Nix Daemon...$(RESET)"
	@ps aux | grep -v grep | grep nix-daemon > /dev/null && echo "✅ Daemon is running" || echo "❌ Daemon is DOWN"

	@echo "$(CYAN)>>> Verifying Nix Store (Read-only check)...$(RESET)"
	@nix-store --verify --check-contents
	@echo "✅ Store integrity verified."

repair: ## Repair Nix store (Requires sudo)
	@echo "$(CYAN)>>> Repairing Nix Store...$(RESET)"
	@sudo nix-store --verify --check-contents --repair

list: check-sudo ## List system generations with dates
	@sudo nix-env --list-generations -p /nix/var/nix/profiles/system

status: check-sudo ## Complete system health dashboard for Kite
	@echo "$(CYAN)>>> Nix Store Status$(RESET)"
	@sudo du -sh /nix 2>/dev/null || echo "Nix Store: Access Denied (use sudo)"
	@echo -n "Generations: "
	@sudo nix-env --list-generations -p /nix/var/nix/profiles/system | wc -l
	@echo ""
	@echo "$(CYAN)>>> Disk Pressure$(RESET)"
	@sudo df -h /nix | tail -1 | awk '{print "Usage: " $$5 " (Free: " $$4 ")"}'
	@echo ""
	@echo "$(CYAN)--- Host Identity ---$(RESET)"
	@hostname && uname -m
	@echo ""
	@echo "$(CYAN)--- Service Health ---$(RESET)"
	@launchctl list | grep -E "mcron|skhd|yabai" || echo "Some services are DOWN"

why: ## Explain why the system depends on a command (Usage: make why PKG=...)
	@nix why-depends /run/current-system $$(realpath $$(which $(PKG)))

yabai-hash: ## Print yabai's sha256 for the sudoers rule in kite.nix
	@shasum -a 256 /usr/local/bin/yabai | cut -d' ' -f1

install-hooks: ## Install git pre-commit hooks
	@echo "Installing git hooks..."
	@chmod +x $(FLAKE_DIR)/scripts/validate.sh
	@ln -sf $(FLAKE_DIR)/scripts/validate.sh $(GIT_HOOKS)/pre-commit
	@echo "✅ Hooks installed to $(GIT_HOOKS)/pre-commit"

dry-run: ## Build the next system and show what would change, without switching
	@echo "$(CYAN)>>> Building new system (not activating)...$(RESET)"
	@new=$$(nix build $(FLAKE_DIR)#darwinConfigurations.kite.system --no-link --print-out-paths) && \
	echo "$(CYAN)>>> Changes from the running system:$(RESET)" && \
	nix store diff-closures /run/current-system $$new

find-config: ## Advanced search using ripgrep (Usage: make find-config QUERY=...)
	@echo "$(CYAN)>>> Searching for '$(QUERY)' using ripgrep...$(RESET)"
	@rg -L "$(QUERY)" /etc /run/current-system/etc

index-update: ## Update the nix-index database
	@echo "$(CYAN)>>> Updating nix-index...$(RESET)"
	@nix-index

rollback: ## Rollback to the previous system generation
	@echo "$(CYAN)>>> Rolling back to previous generation...$(RESET)"
	@sudo $(DARWIN_REB) rollback
	@echo "$(CYAN)>>> Restarting services...$(RESET)"
	@# Not `reset`: that rebuilds from the flake and would undo the rollback.
	@$(MAKE) -f $(FLAKE_DIR)/Makefile restart-skhd restart-yabai

update: ## Update flake.lock inputs
	@echo "$(CYAN)>>> Updating Flake inputs...$(RESET)"
	@nix flake update --flake $(FLAKE_DIR)

upgrade: update kite ## Update pins and apply kite profile

## --- Diagnostics ---

trace: ## Trace why a package is in your system (Usage: make trace PKG=...)
	@echo "$(CYAN)>>> Finding paths that depend on $(PKG)...$(RESET)"
	$(eval TARGET_PATH := $(shell which $(PKG) || echo $(PKG)))
	@nix-store --query --referrers-closure $(TARGET_PATH)

tree: ## Visual tree of system dependencies (requires nix-tree)
	@nix shell nixpkgs#nix-tree -c nix-tree /run/current-system

visualize-storage: ## Generate a storage usage graph
	@echo "$(CYAN)>>> Analyzing the Nix store (this takes a moment)...$(RESET)"
	@nix shell nixpkgs#nix-du nixpkgs#graphviz --command bash -c \
		"nix-du -s 500M | dot -Tpng > $(HOME)/Desktop/nix-store-usage.png"
	@echo "$(CYAN)>>> Graph saved to Desktop/nix-store-usage.png$(RESET)"

find-app: ## Search Homebrew for Casks and Formulae (Usage: make find-app QUERY=...)
	@echo "$(CYAN)>>> Searching Homebrew for '$(QUERY)'...$(RESET)"
	@brew search --casks "$(QUERY)" | sed 's/^/  [Cask]    /'
	@brew search --formulae "$(QUERY)" | sed 's/^/  [Formula] /'
	@echo ""
	@echo "$(CYAN)Tip: add the name to brew.nix and run 'up kite'$(RESET)"

check-updates: ## See which Homebrew apps have updates available
	@echo "$(CYAN)>>> Checking for App Updates...$(RESET)"
	@$(BREW) outdated

## --- Backup ---

backup: ## Run the restic backup to otter now
	@kite-backup

backup-status: ## List backup snapshots on otter
	@kite-backup snapshots --compact

## --- Models ---

# Each ollama/*/Modelfile starts with "# model: <name>". The local ollama is
# only a client; the models are built and stored on otter.
models: ## Create or update otter's Ollama models from ollama/*/Modelfile
	@for f in $(FLAKE_DIR)/../ollama/*/Modelfile; do \
		name=$$(sed -n 's/^# model: *//p' $$f | head -1); \
		if [ -z "$$name" ]; then echo "skipping $$f: no '# model:' line"; continue; fi; \
		echo "$(CYAN)>>> $$name$(RESET)"; \
		OLLAMA_HOST=http://otter:11434 ollama create "$$name" -f "$$f" || exit 1; \
	done

## --- Logging ---

logs: ## Tail all system and service logs in one view
	@echo "$(CYAN)>>> Tailing Kite Service Logs...$(RESET)"
	@tail -f $(LOGS) 2>/dev/null | awk '/==>/ {print "\033[33m" $$0 "\033[0m"; next} {print}'

## --- Bootstrap ---

bootstrap: ## Setup a fresh Mac as "Kite"
	@echo "$(CYAN)>>> Starting Kite Bootstrap...$(RESET)"
	@# 1. Install Nix if missing
	@command -v nix >/dev/null 2>&1 || \
		(echo "Installing Nix..." && curl -L https://nixos.org/nix/install | sh)
	@# 2. Install Homebrew if missing
	@command -v brew >/dev/null 2>&1 || \
		(echo "Installing Homebrew..." && /bin/bash -c "$$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)")
	@# 3. Initial build. Flakes are not enabled yet on a fresh install, and
	@# activation has to run as root.
	@echo "Applying Kite configuration..."
	sudo nix --extra-experimental-features "nix-command flakes" \
		run nix-darwin -- switch --flake $(FLAKE_DIR)#kite
	@echo "$(CYAN)>>> Bootstrap Complete. Please restart your terminal.$(RESET)"
