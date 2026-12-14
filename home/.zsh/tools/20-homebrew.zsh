# Homebrew (macOS)
#
# On PATH from ~/.zshenv. No analytics, and no update before each install,
# brew update runs when asked to.

is_macos && has brew || return

export HOMEBREW_NO_ANALYTICS=1
export HOMEBREW_NO_AUTO_UPDATE=1
