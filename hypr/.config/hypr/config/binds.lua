local mainMod = "SUPER"
local noctCall = "noctalia msg "
local launchPrefix = "uwsm app -- " -- if you are not using UWSM, make this empty (e.g. "")

-- Hyprland default apps

TERMINAL = "alacritty"
TERMINAL_2 = "kitty"
FILE_MANAGER_2 = "luciole"
FILE_MANAGER = "dolphin"
BROWSER = "helium-browser"
EDITOR = "emacsclient -c -a ''"
CALCULATOR = "gnome-calculator"
SYS_MONITOR = "resources"
TORRENT = "qbittorrent"

-- AZERTY fix: the number-row keys emit symbols (& é " ' ...) without Shift, so
-- binding to the digit characters fails. Bind by physical keycode instead.
-- Digit d -> evdev keycode: 1..9 => 10..18, 0 => 19
local function digitCode(d)
    return "code:" .. (d == 0 and 19 or (9 + d))
end
---@param bind_table table<HL.LayoutNamespace, HL.Dispatcher>
---@return fun()
local function layout_bind(bind_table)
    return function()
        local workspace = hl.get_active_special_workspace() or hl.get_active_workspace()
        if not workspace then
            return
        end

        local layout = workspace.tiled_layout

        if bind_table[layout] then
            hl.dispatch(bind_table[layout])
        end
    end
end
---------------------------
---- WINDOW MANAGEMENT ----
---------------------------

-- Window manipulation
hl.bind(mainMod .. " + Q", hl.dsp.window.close())
hl.bind(mainMod .. " + S", hl.dsp.window.float({ action = "toggle" }))
hl.bind(mainMod .. " + F", hl.dsp.window.fullscreen())
hl.bind(mainMod .. " + Ctrl + F", hl.dsp.window.fullscreen({ mode = "maximized" }))
hl.bind(
    mainMod .. " + grave",
    layout_bind({
        dwindle = hl.dsp.layout("togglesplit"),
        scrolling = hl.dsp.layout("fit_into_view"),
    })
)

hl.bind(mainMod .. " + SHIFT + P", hl.dsp.window.pseudo())
-- Change focus
-- Move focus with mainMod + arrow keys
hl.bind(
    mainMod .. " + Left",
    layout_bind({
        dwindle = hl.dsp.focus({ direction = "left" }),
        scrolling = hl.dsp.layout("focus l"),
    })
)
hl.bind(mainMod .. " + Right",
    layout_bind({
        dwindle = hl.dsp.focus({ direction = "right" }),
        scrolling = hl.dsp.layout("focus r"),
    })
)
hl.bind(
    mainMod .. " + H",
    layout_bind({
        dwindle = hl.dsp.focus({ direction = "left" }),
        scrolling = hl.dsp.layout("focus l"),
    })
)
hl.bind(mainMod .. " + L",
    layout_bind({
        dwindle = hl.dsp.focus({ direction = "right" }),
        scrolling = hl.dsp.layout("focus r"),
    })
)
hl.bind(
    mainMod .. " + K",
    layout_bind({
        dwindle = hl.dsp.focus({ direction = "up" }),
        scrolling = hl.dsp.layout("colresize +conf"),
    })
)
hl.bind(
    mainMod .. " + J",
    layout_bind({
        dwindle = hl.dsp.focus({ direction = "down" }),
        scrolling = hl.dsp.layout("colresize -conf"),
    })
)
hl.bind("ALT + Tab", hl.dsp.exec_cmd(noctCall .. "window-switcher hold"))
hl.bind("ALT + SHIFT + Tab", hl.dsp.exec_cmd(noctCall .. "window-switcher hold reverse"))
hl.bind(mainMod .. " + Tab", function()
    local window = hl.get_active_window()
    if not window then
        return
    end

    hl.dispatch(hl.dsp.window.cycle_next({
        floating = not window.floating,
        tiled = window.floating,
    }))
end, { description = "Switch focus between tiled and floating windows" })

-- Move active window around workspaces & monitors
hl.bind(
    mainMod .. " + SHIFT + J",
    layout_bind({
        dwindle = hl.dsp.window.move({ direction = "d" }),
        scrolling = hl.dsp.layout("consume"),
    })
)
hl.bind(
    mainMod .. " + SHIFT + K",
    layout_bind({
        dwindle = hl.dsp.window.move({ direction = "u" }),
        scrolling = hl.dsp.layout("promote"),
    })
)
hl.bind(
    mainMod .. " + SHIFT + L",
    layout_bind({
        dwindle = hl.dsp.window.move({ direction = "r" }),
        scrolling = hl.dsp.layout("swapcol r"),
    })
)
hl.bind(
    mainMod .. " + SHIFT + H",
    layout_bind({
        dwindle = hl.dsp.window.move({ direction = "l" }),
        scrolling = hl.dsp.layout("swapcol l"),
    })
)
hl.bind(mainMod .. " + SHIFT + mouse_up", hl.dsp.window.move({ monitor = "-1" }))
hl.bind(mainMod .. " + SHIFT + mouse_down", hl.dsp.window.move({ monitor = "+1" }))

-- Move & Resize with mouse
hl.bind(mainMod .. " + mouse:272", hl.dsp.window.drag())
hl.bind(mainMod .. " + mouse:273", hl.dsp.window.resize())

-- Zoom
local function zoomfunction(value)
    local zoomvalue = hl.get_config("cursor:zoom_factor")
    if (zoomvalue + value) > 3.0 then
        hl.config({ cursor = { zoom_factor = 3.0 } })
    elseif (zoomvalue + value) < 1.0 then
        hl.config({ cursor = { zoom_factor = 1.0 } })
    else
        hl.config({ cursor = { zoom_factor = zoomvalue + value } })
    end
end

--# Zoom with keypad
hl.bind(mainMod .. " + code:82", function()
    zoomfunction(-0.5)
end, { repeating = true })
hl.bind(mainMod .. " + code:86", function()
    zoomfunction(0.5)
end, { repeating = true })

------------------
---- LAUNCHER ----
------------------

hl.bind(mainMod .. " + X", hl.dsp.exec_cmd(TERMINAL))
hl.bind(mainMod .. " + Shift + X", hl.dsp.exec_cmd(TERMINAL_2))
hl.bind(mainMod .. " + T", hl.dsp.exec_cmd(TORRENT))
hl.bind(mainMod .. " + E", hl.dsp.exec_cmd(FILE_MANAGER))
hl.bind(mainMod .. " + SHIFT + E", hl.dsp.exec_cmd(FILE_MANAGER_2))
hl.bind(mainMod .. " + C", hl.dsp.exec_cmd(EDITOR))
hl.bind(mainMod .. " + KP_ENTER", hl.dsp.exec_cmd(CALCULATOR))
hl.bind("XF86Calculator", hl.dsp.exec_cmd(CALCULATOR))
hl.bind(mainMod .. " + B", hl.dsp.exec_cmd(BROWSER .. " --profile-directory='Default'"))
hl.bind(mainMod .. " + SHIFT + B", hl.dsp.exec_cmd(BROWSER .. " --profile-directory='Profile 3'"))
hl.bind(mainMod .. " + backspace", hl.dsp.exec_cmd(SYS_MONITOR))
hl.bind(mainMod .. " + Z", hl.dsp.exec_cmd(noctCall .. "settings-toggle"))
hl.bind(mainMod .. " + Return", hl.dsp.exec_cmd(noctCall .. "panel-toggle control-center"))
hl.bind(mainMod .. " + Space", hl.dsp.exec_cmd(noctCall .. "panel-toggle launcher"))
hl.bind(mainMod .. " + period", hl.dsp.exec_cmd(noctCall .. "panel-toggle launcher /emo"))
hl.bind(mainMod .. " + Escape", hl.dsp.exec_cmd(noctCall .. "session lock"))
hl.bind(mainMod .. " + Ctrl + Escape", hl.dsp.exec_cmd(noctCall .. "panel-toggle session"))
hl.bind(mainMod .. " + Ctrl + Shift + Escape", hl.dsp.exec_cmd(noctCall .. "session lock-and-suspend"))
hl.bind(mainMod .. " + ALT + C", hl.dsp.exec_cmd(noctCall .. "panel-toggle session"))

---------------------------
---- HARDWARE CONTROLS ----
---------------------------

-- Audio
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd(noctCall .. "volume-up"), { locked = true, repeating = true })
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd(noctCall .. "volume-down"), { locked = true, repeating = true })
hl.bind("XF86AudioMute", hl.dsp.exec_cmd(noctCall .. "volume-mute"), { locked = true })
hl.bind("XF86AudioMicMute", hl.dsp.exec_cmd(noctCall .. "mic-mute"), { locked = true })

-- Media
hl.bind("XF86AudioPlay", hl.dsp.exec_cmd(noctCall .. "media toggle"), { locked = true })
hl.bind("XF86AudioPause", hl.dsp.exec_cmd(noctCall .. "media toggle"), { locked = true })
hl.bind("XF86AudioNext", hl.dsp.exec_cmd(noctCall .. "media next"), { locked = true })
hl.bind("XF86AudioPrev", hl.dsp.exec_cmd(noctCall .. "media previous"), { locked = true })

-- Brightness
hl.bind("XF86MonBrightnessUp", hl.dsp.exec_cmd(noctCall .. "brightness-up"), { locked = true, repeating = true })
hl.bind("XF86MonBrightnessDown", hl.dsp.exec_cmd(noctCall .. "brightness-down"), { locked = true, repeating = true })

-------------------
---- UTILITIES ----
-------------------

-- Screen Capture
hl.bind(mainMod .. " + P", hl.dsp.exec_cmd("hyprpicker -a -n"))
hl.bind("Print", hl.dsp.exec_cmd(noctCall .. "screenshot-region"))
hl.bind(mainMod .. " + Print", hl.dsp.exec_cmd(noctCall .. "screenshot-fullscreen"))

-- Theming and Wallpaper
hl.bind(mainMod .. " + SHIFT + W", hl.dsp.exec_cmd(noctCall .. "panel-toggle wallpaper"))

-- Clipboard
hl.bind(mainMod .. " + comma", hl.dsp.exec_cmd(noctCall .. "panel-toggle clipboard"))

-- Notifications
hl.bind(mainMod .. " + A", hl.dsp.exec_cmd(noctCall .. "panel-toggle control-center notifications"))

hl.bind("Ctrl_R + Shift_R", hl.dsp.exec_cmd("hyprctl switchxkblayout all next"))

-------------------------------
---- WORKSPACES & MONITORS ----
-------------------------------

-- Focus on workspace number
-- Absolute
for i = 1, 10 do
    local key = i % 10
    hl.bind(mainMod .. "+" .. digitCode(key), hl.dsp.focus({ workspace = i }))
    hl.bind(mainMod .. " + SHIFT + " .. key, hl.dsp.window.move({ workspace = i }))
end

-- Move to adjacent workspaces and next empty on a given monitor
hl.bind(mainMod .. " + Ctrl + Right", hl.dsp.focus({ workspace = "m+1" }))
hl.bind(mainMod .. " + Ctrl + Left", hl.dsp.focus({ workspace = "m-1" }))
hl.bind(mainMod .. " + mouse_down", hl.dsp.focus({ workspace = "m+1" }))
hl.bind(mainMod .. " + mouse_up", hl.dsp.focus({ workspace = "m-1" }))

-- Special workspace (scratchpad)
hl.bind(mainMod .. " + SHIFT + bracketright", hl.dsp.window.move({ workspace = "special" }))
hl.bind(mainMod .. " + bracketright", hl.dsp.workspace.toggle_special())

-- toggle monitor
hl.bind(mainMod .. " + F12", hl.dsp.exec_cmd("~/.config/hypr/scripts/toggle-monitor.sh"))
