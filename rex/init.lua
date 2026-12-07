-- Rex configuration migrated from Ghostty.
-- tmux keeps its own prefix and key bindings inside a Rex pane.

-- Ghostty bindings
rex.bind("ctrl+cmd+=", "pane.balance")
rex.bind("shift+cmd+down", "client.prompt.next")
rex.bind("shift+cmd+f", "client.window.fullscreen.toggle")
rex.bind("cmd+c", "pane.copy")
rex.bind("shift+cmd+up", "client.prompt.previous")
rex.bind("shift+cmd+,", "client.config.reload")
rex.bind("shift+cmd+1", "client.tab.next")
rex.bind("cmd+a", "pane.select_all")
rex.bind("shift+cmd+2", "client.tab.previous")
rex.bind("cmd+n", "client.window.new")
rex.bind("cmd+0", "client.font.reset")

-- Ghostty binds cmd+k to Clear Terminal. Keep Rex's session picker on cmd+k
-- and put Clear Terminal on shift+cmd+k, by request.
rex.bind("shift+cmd+k", "com.superlogical.terminal.clear")

rex.bind("cmd+v", "pane.paste")
rex.bind("shift+cmd+c", "pane.copy")
rex.bind("alt+cmd+c", "pane.copy")
