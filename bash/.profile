# shellcheck shell=bash
# shellcheck disable=SC2155,SC2010

# Shared profile among shells

# History
# Ongoing session
export HISTSIZE=10000
# Ignore common commands
export HISTIGNORE="&:[ ]*:exit:ls:bg:fg:history:pls:clear:*/pypoetry/virtualenvs/*"

# Default
export EDITOR=nvim
export VISUAL=nvim
export BROWSER=qutebrowser
export TERMINAL=kitty
export DIFFPROG=vimdiff
export PAGER=less
# Vimpager for man pager
export MANOPT=-Pvimpager
export MYVIMRC="$HOME/.config/nvim/lua/plugins/user.lua"

# Disable groff/grotty SGR color+OSC8 hyperlink escapes in man pages.
# Needed because vimpager/nvim (AnsiEsc plugin) and `most` don't
# handle OSC 8 hyperlinks (used in coreutils man page cross-refs),
# causing garbled ]8;;URL...]8;; text. Revisit if switching to a
# pager with real OSC 8 support (less 581+) or if AnsiEsc gets fixed
# for the E519 nvim 'highlight' option bug.
export GROFF_NO_SGR=1

export DOTFILES_DIR="$HOME/.dotfiles"
export EDITOR_GUI=nvim-qt

# Conform to XDG standards
export XDG_CONFIG_HOME="$HOME/.config"
export XDG_DATA_HOME="$HOME/.local/share"
export XDG_STATE_HOME="$HOME/.local/state"
export XDG_CACHE_HOME="$HOME/.cache"
export XDG_MUSIC_HOME="$HOME/Music"
export XAUTHORITY="$HOME"/.Xauthority

# https://wiki.archlinux.org/title/XDG_Base_Directory
export GTK2_RC_FILES="$XDG_CONFIG_HOME/gtk-2.0/gtkrc-2.0"
export VIMPAGER_RC="$XDG_CONFIG_HOME/vimpagerrc"
export JUPYTER_CONFIG_DIR="$XDG_CONFIG_HOME/jupyter"
export INPUTRC="$XDG_CONFIG_HOME/readline/inputrc"
export ZDOTDIR="$XDG_CONFIG_HOME/zsh"
export NOTMUCH_CONFIG="$XDG_CONFIG_HOME/notmuch/config"
export XINITRC="$XDG_CONFIG_HOME/X11/xinitrc"
export XDG_CONFIG_ISYNC="$XDG_CONFIG_HOME/isync/mbsyncrc"
export IPYTHONDIR="$XDG_CONFIG_HOME/ipython"
export PARALLEL_HOME="$XDG_CONFIG_HOME"/parallel
export PYTHONSTARTUP="${XDG_CONFIG_HOME}/python/pythonrc.py"
export NPM_CONFIG_USERCONFIG="$XDG_CONFIG_HOME/npm/npmrc"

export GNUPGHOME="$XDG_DATA_HOME/gnupg"
export PASSWORD_STORE_DIR="$XDG_DATA_HOME/pass"
export GOPATH="$XDG_DATA_HOME/go"
export CARGO_HOME="$XDG_DATA_HOME"/cargo

export CUDA_CACHE_PATH="$XDG_CACHE_HOME"/nv
export TEXMFVAR="$XDG_CACHE_HOME"/texlive/texmf-var
export TEXMFHOME="$XDG_CONFIG_HOME/latex" # Load beamer themes

# Path to notes
export NOTES_ORG_HOME="$HOME/notes"

# Make cmus <escape> works
export ESCDELAY=25
# Used by bitwarden cli
export BW_SESSION=$(pass show bw_session)

export GTK_THEME="Adwaita:dark" # Remove the warning from GTK apps "gtk-contained-dark.css Missing closing bracket"

# Specifying language environment
export LC_ALL="en_US.utf8"

# Hunspell's Dictionary path
export DICPATH="$XDG_CONFIG_HOME/.dictionary_en"

# Used by polybar config
# Network interfaces
export IFACE_WLAN=$(ls /sys/class/net | grep -E '^(wlan|wlp)' | tail -n1 | cut -d ' ' -f1)
export IFACE_ETH=$(ls /sys/class/net | grep -E '^(eth|enp)' | tail -n1 | cut -d ' ' -f1)
# Battery & adapter
export BATTERY=$(ls /sys/class/power_supply | grep -E '^BAT' | tail -n1 | cut -d ' ' -f1)
export ADAPTER=$(ls /sys/class/power_supply | grep -E '^ADP' | tail -n1 | cut -d ' ' -f1)

# shellcheck disable=1091
source "$XDG_CONFIG_HOME/fzf/config"

PATH=$PATH:$HOME/bin:$HOME/.local/bin:$XDG_CONFIG_HOME/jupyter/bin:$XDG_CONFIG_HOME/neomutt/bin:$XDG_CONFIG_HOME/tmux/bin:$XDG_DATA_HOME/cargo/bin:$XDG_DATA_HOME/npm/bin:$XDG_CONFIG_HOME/Zotero/bin
PATH=$PATH$(find "$HOME/bin/" -xtype d -printf ":%p")
export PATH

# Disable pipx's emojis
export USE_EMOJI=0

export EMACS_DEFAULT_SOCKET="default"
export EMACS_ORG_SOCKET="org"

SERVER="WAYLAND"

if [ -z "${WAYLAND_DISPLAY}" ] && [ -z "${DISPLAY}" ] && [ -z "$SSH_CONNECTION" ] && [ -z "$SSH_TTY" ] && [ -z "$TMUX" ]; then
	# Execute at start of session
	# Start manager for GPG & SSH agents
	eval "$(keychain --quick --quiet --nogui --eval --noask id_ed25519 B08290CD65BD78DAC41A38368DBCA4F866308AAC)"
	git -C "$DOTFILES_DIR" pull origin >/dev/null 2>&1 &
	disown

	if [ "$SERVER" = "WAYLAND" ]; then
		# Xwayland
		if grep -wq "^xwayland disable" "$XDG_CONFIG_HOME/sway/config"; then
			export QT_QPA_PLATFORM="wayland"
		else
			export QT_QPA_PLATFORM="xcb"
		fi
		exec systemd-cat --identifier=sway sway
	elif [ "$SERVER" = "X" ]; then
		exec startx "${XINITRC}"
	fi
fi
