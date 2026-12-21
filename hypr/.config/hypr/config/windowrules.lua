--  Window rules wiki https://wiki.hypr.land/Configuring/Basics/Window-Rules/

-- Picture-in-Picture
hl.window_rule({
    match = { title = "^([Pp]icture[-\\s]?[Ii]n[-\\s]?[Pp]icture)(.*)$" },
    float = true,
    keep_aspect_ratio = true,
    size = { "max(monitor_w, monitor_h)*0.25", "min(monitor_w, monitor_h)*0.25" },
    pin = true,
    opacity = "1.0 override",
})

-- Gaming -----------------------------------------------------------------------------------
local gamingApps = "^(steam_app.*|gamescope)$"
local gamingWorkspace = "name:gaming"

hl.window_rule({ match = { content = "game" }, workspace = gamingWorkspace })
hl.window_rule({
    match = { xdg_tag = "^(.*game.*)$" },
    workspace = gamingWorkspace,
    fullscreen_state = 2,
    content = "game",
    sync_fullscreen = true,
})
hl.window_rule({ match = { class = gamingApps }, workspace = gamingWorkspace })
hl.window_rule({ match = { class = "^(steam)$", title = "^(Friends List)$" }, float = true })
hl.window_rule({
    match = { class = "^(steam)$", title = "^(Launching\\.{3})$" },
    float = true,
    center = true,
    workspace = gamingWorkspace,
})
hl.window_rule({
    match = {
        class = gamingApps,
        title = "^(.+)$",
        initial_title = "negative:^(.*\\\\home\\\\.*)$",
    },
    content = "game",
    decorate = false,
    fullscreen_state = 2,
    size = { "monitor_w", "monitor_h" },
    sync_fullscreen = true,
})
hl.window_rule({
    match = {
        class = "^(steam_app.*)$",
        initial_title = "^$",
    },
    center = true,
    float = true,
    fullscreen = false,
    fullscreen_state = 0,
    workspace = gamingWorkspace,
})

-- Apps ----------------------------------------------------------------------------------------
hl.window_rule({
    match = { class = "^(.*[Cc]alc.*)$" },
    float = true,
    size = { "max(monitor_w, monitor_h)*0.17", "min(monitor_w, monitor_h)*0.43" },
})

hl.window_rule({ match = { class = "^(org\\.kde\\.keditfiletype)$" }, float = true })

hl.window_rule({
    match = { class = "^(org\\.kde\\.ark)$" },
    -- size = { "max(monitor_w, monitor_h)*0.40", "min(monitor_w, monitor_h)*0.40" },
    -- float = true,
})

hl.window_rule({
    match = { class = "^(.*swash)$", title = "^(Swash)$" },
    min_size = { "max(monitor_w, monitor_h)*0.35", "min(monitor_w, monitor_h)*0.35" },
    float = true,
})

hl.window_rule({
    match = { class = "^(dev\\.)?(noctalia\\.Noctalia(\\.Settings)?)$" },
    float = true,
    size = { "monitor_w*0.75", "monitor_h*0.75" },
})

hl.window_rule({
    match = {
        class = "^(org\\.kde\\.dolphin|dev.noctalia.luciole)$",
        title =
        "negative:^(Moving.*|Create New.*|Extract.*|Compress.*|Copying.*|Progress.*|Configure.*|Properties.*|Choose\\sApplication.*)$",
    },
    -- float = true,
    -- size = { "max(monitor_w, monitor_h)*0.60", "min(monitor_w, monitor_h)*0.65" },
})

hl.window_rule({
    name = "move-hyprland-run",
    match = { class = "hyprland-run" },

    move = "20 monitor_h-120",
    float = true,
})

hl.window_rule({
    name = "qbittorrent-main",
    match = {
        class = "^(org\\.qbittorrent\\.qBittorrent)$",
        title = "qBittorrent v.*",
    },
})

hl.window_rule({
    name = "qbittorrent-popups",
    match = {
        class = "^(org\\.qbittorrent\\.qBittorrent)$",
        title = "negative:qBittorrent v.*",
    },
    float = true,
    center = true,
})

hl.window_rule({
    name = "Windscribe",
    match = {
        initial_class = "^(Windscribe)$",
    },
    float = true,
    center = true,
    persistent_size = true,
})

hl.window_rule({
    name = "Music player",
    match = {
        initial_class = "^(tauonmb)$",
    },
    float = true,
    persistent_size = true,
    focus_on_activate = true,
})

hl.window_rule({
    name = "Browser's Task Manager",
    match = {
        initial_title = "^(Task Manager( - (Helium|Brave|Thorium))?)$",
    },
    float = true,
    center = true,
    persistent_size = true,
})

hl.window_rule({
    name = "Gwenview",
    match = {
        class = "org.kde.gwenview"
    },
    float = true,
    center = true,
    size = { "monitor_w*0.90", "monitor_h*0.90" },
    dim_around = true
})


-- Opacity Overrides ---------------------------------------------------------------------------
hl.window_rule({ match = { class = "^(firefox|zen)$" }, opacity = "1.0 override" })
hl.window_rule({
    match = { class = "^(kitty|ghostty|[Kk]onsole|Alacritty|gnome-terminal|xfce[0-9]?-terminal)$" },
    opacity = "1.0 override",
})
hl.window_rule({
    match = { class = "^(mpv|org.kde.haruna|.*plex.*|org\\.kde\\.gwenview|.*vlc.*)$" },
    opacity = "1.0 override",
})

-- Float Utility Windows ----------------------------------------------------------------------------
hl.window_rule({
    match = { class = "^(kvantummanager|qt[56]ct|nwg-look|org.keepassxc.KeePassXC)$" },
    float = true,
    persistent_size = true,
})
hl.window_rule({
    match = { class = "^(org.pulseaudio.pavucontrol|blueman-manager|nm-applet|nm-connection-editor)$" },
    float = true,
    persistent_size = true,
})
hl.window_rule({ match = { title = "^(Winetricks.*|Protontricks.*)$" }, float = true, persistent_size = true })

hl.window_rule({
    match = {
        title =
        "^(Open|Authentication Required|Add Folder to Workspace|Choose Files|Save As|Confirm to replace files|File Operation Progress)$",
    },
    float = true,
    center = true,
    dim_around = true,
    focus_on_activate = true,
})
hl.window_rule({
    match = { initial_title = "^(Open File)$" },
    float = true,
    center = true,
    dim_around = true,
    focus_on_activate = true,
})
hl.window_rule({
    match = { class = "^([Xx]dg-desktop-portal-gtk|hyprland-share-picker|.*dialog.*)$" },
    float = true,
    center = true,
    dim_around = true,
    focus_on_activate = true,
})
hl.window_rule({
    match = { title = "^(.*dialog.*)$" },
    float = true,
    center = true,
    dim_around = true,
    focus_on_activate = true,
})
hl.window_rule({
    match = { title = "^(File Upload|Choose wallpaper|Library)(.*)$" },
    float = true,
    center = true,
    dim_around = true,
    focus_on_activate = true,
})

-- Ignore maximize requests from all apps. You'll probably like this.
hl.window_rule({
    name = "suppress-maximize-events",
    match = { class = ".*" },
    suppress_event = "maximize",
})

-- Fix some dragging issues with XWayland
hl.window_rule({
    name = "fix-xwayland-drags",
    match = {
        class = "^$",
        title = "^$",
        xwayland = true,
        float = true,
        fullscreen = false,
        pin = false,
    },
    no_focus = true,
})

-- Noctalia layer rule
hl.layer_rule({
    name = "noctalia",
    match = {
        namespace = "^noctalia-(bar-.+|notification|dock|panel|attached-panel|osd|window-switcher)$",
    },
    no_anim = true,
    ignore_alpha = 0.5,
    blur = true,
    blur_popups = true,
})

-- "Smart gaps" / "No gaps when only"
hl.workspace_rule({ workspace = "w[tv1]", gaps_out = 0, gaps_in = 0 })
hl.workspace_rule({ workspace = "f[1]", gaps_out = 0, gaps_in = 0 })
hl.window_rule({ match = { float = false, workspace = "w[tv1]" }, border_size = 0 })
hl.window_rule({ match = { float = false, workspace = "w[tv1]" }, rounding = 0 })
hl.window_rule({ match = { float = false, workspace = "f[1]" }, border_size = 0 })
hl.window_rule({ match = { float = false, workspace = "f[1]" }, rounding = 0 })

hl.window_rule({
    match = { workspace = "5" },
    float = true,
    center = true,
})
