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

rex.bind("shift+enter", "com.superlogical.terminal.write", { data = "\n" })
rex.bind("shift+up", "client.scroll.lines", { count = -1 })
rex.bind("shift+down", "client.scroll.lines", { count = 1 })
rex.bind("shift+pageup", "client.scroll.pages", { count = -0.5 })
rex.bind("shift+pagedown", "client.scroll.pages", { count = 0.5 })

rex.set("resume.trust.rextexview", {
  command = { os.getenv("HOME") .. "/.cargo/bin/rextexview", "open", rex.match.under("~"), "--page", rex.match.id },
})
