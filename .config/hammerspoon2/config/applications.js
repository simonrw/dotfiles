const { isWork } = require("./introspection")

// Hammerspoon 2 launches applications by bundle ID, not by name. To find one:
// `osascript -e 'id of app "Ghostty"'`
module.exports = {
    terminal: "com.mitchellh.ghostty",
    browser: "net.imput.helium",
    chat: "com.tinyspeck.slackmacgap",
    linear: "com.linear",
    todo: isWork ? "com.todoist.mac.Todoist" : "com.apple.reminders",
    notes: "notion.id",
    editor: "dev.zed.Zed",
    agent: "com.t3tools.t3code",
}
