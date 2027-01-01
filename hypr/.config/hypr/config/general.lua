-- Look and feel configuration

hl.config({
    general = {
        gaps_in = 3,
        gaps_out = 8,
        gaps_workspaces = 8,
        float_gaps = -1,
        border_size = 2,
        resize_on_border = false,
        allow_tearing = false,
        layout = "dwindle",
        snap = {
            enabled = true,
            window_gap = 10,
            monitor_gap = 10,
            border_overlap = false,
            respect_gaps = false
        }
    },

    dwindle = {
        force_split = 2,
        preserve_split = true,
    },
    master = {
        new_status = "slave",
        allow_small_split = true,
    },
    scrolling = {
        fullscreen_on_one_column = false,
        follow_min_visible = 0.6,
        follow_focus = 1,
        column_width = 0.5,
        wrap_focus = false,
        wrap_swapcol = false
    },
    layers = {
        allow_new_top_layers_over_existing_fullscreen = true, -- Set to false to make newly mapped top layers render below existing covering fullscreen window
    },
    decoration = {
        dim_inactive = true,
        dim_strength = 0.1,
        dim_special = 0.8,
        rounding = 10,
        rounding_power = 2,
        active_opacity = 1,
        inactive_opacity = 0.85,
        fullscreen_opacity = 1,
        shadow = {
            enabled = true,
            range = 3,
            render_power = 1,
        },
        blur = {
            enabled = true,
            size = 6,
            passes = 3,
            new_optimizations = true,
            ignore_opacity = true,
            xray = false,
            popups = true,
            special = false,
        },
    },
    animations = {
        enabled = true,
    },
})
