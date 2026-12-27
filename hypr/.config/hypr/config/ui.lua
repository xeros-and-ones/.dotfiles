-- Look and feel configuration

hl.config({
    general = {
        gaps_in = 3,
        gaps_out = 8,
        border_size = 2,
        resize_on_border = false,
        allow_tearing = false,
        layout = "dwindle",
        col = {
            active_border = {
                colors = { CACHYLGREEN, CACHYDGREEN },
                angle = 45,
            },
            inactive_border = CACHYGRAY,
        },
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
        column_width = 0.5,
        wrap_focus = false,
        wrap_swapcol = false
    },
    layers = {
        allow_new_top_layers_over_existing_fullscreen = true, -- Set to false to make newly mapped top layers render below existing covering fullscreen window
    },
    group = {
        col = {
            border_active = CACHYLBLUE,
            border_inactive = CACHYGRAY,
            border_locked_active = CACHYDBLUE,
            border_locked_inactive = CACHYGRAY,
        },
        groupbar = {
            col = {
                active = CACHYLGREEN,
                inactive = CACHYGRAY,
                locked_active = CACHYDBLUE,
                locked_inactive = CACHYGRAY,
            },
        },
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
