local prefix = "ctrl+s>"

rex.bind(prefix .. "s", "pane.send_key", { key = "ctrl+s" })
rex.bind(prefix .. "ctrl+z", function() return true end)

rex.bind(prefix .. "c", "client.tab.new")
rex.bind(prefix .. "n", "client.tab.next")
rex.bind(prefix .. "p", "client.tab.previous")
rex.bind(prefix .. "ctrl+n", "client.tab.next")
rex.bind(prefix .. "ctrl+p", "client.tab.previous")
rex.bind(prefix .. "9", "session.previous")
rex.bind(prefix .. "0", "session.next")

for index = 1, 8 do
	rex.bind(prefix .. index, "client.tab.goto", { index = index })
end

rex.bind(prefix .. "shift+\\", "pane.split", { direction = "right" })
rex.bind(prefix .. "-", "pane.split", { direction = "down" })
rex.bind(prefix .. "i", "pane.split", { direction = "auto" })
rex.bind(prefix .. "z", "pane.zoom")
rex.bind(prefix .. "x", "pane.close")
rex.bind(prefix .. "b", "pane.move_to_new_tab")

for key, direction in pairs({ h = "left", j = "down", k = "up", l = "right" }) do
	rex.bind(prefix .. key, "pane.focus", { direction = direction })
	-- Rex resizes by percentage, not tmux's five terminal cells.
	rex.bind(prefix .. "shift+" .. key, "pane.resize", { direction = direction, amount = 5 })
end

rex.action({
	name = "reload",
	title = "Reload Config and Application Themes",
	run = function()
		rex.client.queue("client.config.reload")
		rex.exec.start({ "zsh", "-lc", "~/.bin/reload-theme" }, { detach = true })
	end,
})

rex.bind(prefix .. "r", "reload")

-- Return to the pane, tab or session that had focus before the current one.
rex.action({
	name = "last",
	title = "Focus Last Pane, Tab or Session",
	args = { scope = "string" },
	run = function(ctx, args)
		local tab = rex.session.view().active_window_id
		local filters = {
			pane = { window_id = tab },
			tab = { session_id = ctx.session_id, not_window_id = tab },
			session = { not_session_id = ctx.session_id },
		}
		local filter = filters[args.scope] or error("scope must be pane, tab or session", 0)

		local last = rex.call("focus_history.reverse", filter)
		if last and last.reversed then
			-- the server moves focus, but the app may still be showing another session
			rex.client.queue("session.select", { session_id = last.session_id, window_id = last.window_id })
		end
	end,
})

rex.bind(prefix .. "ctrl+o", "last", { scope = "pane" })
rex.bind(prefix .. "ctrl+j", "last", { scope = "tab" })
rex.bind(prefix .. "ctrl+s", "last", { scope = "tab" })
rex.bind(prefix .. "ctrl+l", "last", { scope = "session" })

rex.bind(prefix .. "shift+p", "pane.move_to_tab")
rex.bind(prefix .. "y", "client.sidebar.activity.toggle")

-- Run a command in a centred floating pane, in the focused pane's directory.
-- size is the fraction of the window's width and height to fill.
-- The command sees REX_POPUP=1, and REX_CLIENT set to the app that opened the popup.
rex.action({
	name = "popup",
	title = "Run Command in Popup",
	args = { command = "string", size = "number?" },
	run = function(ctx, args)
		local size = args.size or 0.6
		local margin = (1 - size) / 2
		local process = rex.block.call("com.superlogical.terminal", "process", {})

		rex.session.new_layer({
			bounds = { margin, margin, size, size },
			focus = true,
			layout = {
				block = {
					flavor = "com.superlogical.terminal.shell",
					options = {
						command = { args.command },
						cwd = process and process.foreground and process.foreground.cwd,
						interactive = true,
						env = {
							REX_POPUP = "1",
							-- client IDs from this server mean nothing on a remote session's server
							REX_CLIENT = not ctx.server and ctx.client_id or nil,
						},
						-- keep the pane open after any failure, so the error can be read
						exit = { quick_exit_threshold_ms = 4294967295 },
					},
				},
			},
		})
	end,
})

rex.bind(prefix .. "a", "popup", { command = "listprojects" })
rex.bind(prefix .. "f", "popup", { command = "tmux-session-history" })
rex.bind(prefix .. "o", "popup", { command = "lazygit", size = 0.95 })
rex.bind(prefix .. "u", "popup", { command = "jjui", size = 0.95 })

rex.bind(prefix .. "[", "pane.copy_mode.enter")
