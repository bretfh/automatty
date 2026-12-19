;; Real emulators for the headless compatibility tests.
(use-modules (guix profiles) (gnu packages))

(specifications->manifest
 '("python" "tmux" "xorg-server" "alacritty" "vte" "wezterm"
   "xterm" "kitty" "rxvt-unicode" "screen" "cage" "foot" "st" "xfce4-terminal"
   "lxterminal" "qterminal" "sakura" "terminator" "konsole"))
