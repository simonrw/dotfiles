const applications = require("./applications")
const { isWork } = require("./introspection")

const launchers = {
    c: applications.browser,
    t: applications.terminal,
    y: applications.agent,
    r: applications.todo,
}

if (isWork) {
    launchers.l = applications.linear
    launchers.e = applications.notes
}

for (const [key, bundleID] of Object.entries(launchers)) {
    hs.hotkey.bind(["cmd", "alt"], key, () => {
        hs.application.launchOrFocus(bundleID)
    })
}
