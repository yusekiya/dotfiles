-- Rex configuration, migrated from tmux, Ghostty and WezTerm.

---------------------------------------------------------------------------
-- tmux (~/.config/tmux/tmux.conf), prefix ctrl+t
---------------------------------------------------------------------------
rex.bind("ctrl+t>ctrl+t", "pane.send_key", { key = "ctrl+t" })
rex.bind("ctrl+t>2", "pane.split", { direction = "down" })
rex.bind("ctrl+t>3", "pane.split", { direction = "right" })
rex.bind("ctrl+t>h", "pane.focus", { direction = "left" })
rex.bind("ctrl+t>j", "pane.focus", { direction = "down" })
rex.bind("ctrl+t>k", "pane.focus", { direction = "up" })
rex.bind("ctrl+t>l", "pane.focus", { direction = "right" })

-- bind -r: plain sequences, plus a repeat mode (ctrl+t r enters, enter/escape leaves)
rex.mode("repeat", { exclusive = true })
rex.bind("ctrl+t>r", "client.mode.enter", { name = "repeat" })
rex.bind("repeat/enter", "client.mode.exit")
rex.bind("repeat/escape", "client.mode.exit")
rex.bind("ctrl+t>ctrl+h", "pane.resize", { amount = 1, direction = "left" })
rex.bind("repeat/ctrl+h", "pane.resize", { amount = 1, direction = "left" })
rex.bind("ctrl+t>ctrl+l", "pane.resize", { amount = 1, direction = "right" })
rex.bind("repeat/ctrl+l", "pane.resize", { amount = 1, direction = "right" })
rex.bind("ctrl+t>ctrl+j", "pane.resize", { amount = 1, direction = "down" })
rex.bind("repeat/ctrl+j", "pane.resize", { amount = 1, direction = "down" })
rex.bind("ctrl+t>ctrl+k", "pane.resize", { amount = 1, direction = "up" })
rex.bind("repeat/ctrl+k", "pane.resize", { amount = 1, direction = "up" })

---------------------------------------------------------------------------
-- Ghostty (~/.config/ghostty/config.ghostty)
---------------------------------------------------------------------------
rex.bind("ctrl+cmd+l", "client.tab.move", { direction = "forward" })
rex.bind("ctrl+cmd+h", "client.tab.move", { direction = "backward" })
rex.bind("shift+cmd+k", "pane.focus", { direction = "up" })
rex.bind("shift+cmd+j", "pane.focus", { direction = "down" })
rex.bind("shift+cmd+h", "pane.focus", { direction = "left" })
rex.bind("shift+cmd+l", "pane.focus", { direction = "right" })
rex.bind("cmd+c", "pane.copy")

-- key table vim -> Rex copy mode (the rest of the vim keys are Rex defaults)
rex.bind("alt+v", "pane.copy_mode.enter")
rex.bind("copy/shift+j", "pane.copy_mode.move", { to = "page_down" })
rex.bind("copy/shift+k", "pane.copy_mode.move", { to = "page_up" })
rex.bind("copy/shift+;", "client.palette.toggle")
rex.bind("copy/i", "pane.copy_mode.exit")

---------------------------------------------------------------------------
-- WezTerm (~/.config/wezterm/wezterm.lua), leader shift+space
---------------------------------------------------------------------------
rex.bind("shift+space>shift+space", "pane.send_key", { key = "shift+space" })
rex.bind("shift+space>z", "pane.zoom")
rex.bind("shift+up", "client.scroll.lines", { count = -1 })
rex.bind("shift+down", "client.scroll.lines", { count = 1 })
rex.bind("shift+pageup", "client.scroll.pages", { count = -0.5 })
rex.bind("shift+pagedown", "client.scroll.pages", { count = 0.5 })
rex.bind("shift+enter", "com.superlogical.terminal.write", { data = "\n" })

-- key table pane_control (one_shot = false)
rex.bind("shift+space>s", "client.mode.enter", { name = "pane_control" })
rex.bind("pane_control/-", "pane.split", { direction = "down" })
rex.bind("pane_control/shift+\\", "pane.split", { direction = "right" })
rex.bind("pane_control/h", "pane.focus", { direction = "left" })
rex.bind("pane_control/j", "pane.focus", { direction = "down" })
rex.bind("pane_control/k", "pane.focus", { direction = "up" })
rex.bind("pane_control/l", "pane.focus", { direction = "right" })
rex.bind("pane_control/shift+h", "pane.resize", { amount = 5, direction = "left" })
rex.bind("pane_control/shift+j", "pane.resize", { amount = 2, direction = "down" })
rex.bind("pane_control/shift+k", "pane.resize", { amount = 2, direction = "up" })
rex.bind("pane_control/shift+l", "pane.resize", { amount = 5, direction = "right" })
rex.bind("pane_control/escape", "client.mode.exit")
rex.bind("pane_control/enter", "client.mode.exit")
