# Read by every zsh (login, interactive and scripts), so keep it to exports.
# Points tools that would otherwise drop dotfiles in $HOME at XDG-style paths.

export CARGO_HOME="$HOME/.local/share/cargo"
export RUSTUP_HOME="$HOME/.local/share/rustup"
export LESSHISTFILE="$HOME/.local/state/less/history"
export PYTHON_HISTORY="$HOME/.local/state/python/history"   # Python 3.13+
export MPLCONFIGDIR="$HOME/.cache/matplotlib"
export npm_config_cache="$HOME/.cache/npm"
