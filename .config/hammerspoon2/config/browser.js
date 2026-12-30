const applications = require("./applications")

// Only called when Hammerspoon 2 is the default browser
hs.urlevent.httpCallback = (scheme, host, params, fullURL) => {
    hs.urlevent.openURLWithBundle(fullURL, applications.browser)
}

hs.urlevent.setDefaultHandler("http", "net.tenshu.Hammerspoon-2")
hs.urlevent.setDefaultHandler("https", "net.tenshu.Hammerspoon-2")
