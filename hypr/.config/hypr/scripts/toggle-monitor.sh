#!/bin/bash
if hyprctl monitors all | grep -A25 "Monitor eDP-1" | grep -q "disabled: true"; then
	# Currently disabled, enable it (must explicitly write disabled = false)
	hyprctl eval 'hl.monitor({ output = "eDP-1", mode = "preferred", position = "auto", scale = 1, disabled = false })'
else
	# Currently enabled, disable it
	hyprctl eval 'hl.monitor({ output = "eDP-1", disabled = true })'
fi
