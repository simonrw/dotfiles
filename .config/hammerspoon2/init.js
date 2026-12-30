// Disable all window animations when changing
hs.window.animationDuration = 0

require("./config/browser")
require("./config/launchers")

hs.fs.createPathWatcher(hs.appinfo.configDir)
    .setCallback(() => hs.reload())
    .start()

hs.ui.alert("Config reloaded").duration(2).show()
