-- Monitor wiki https://wiki.hypr.land/Configuring/Basics/Monitors/
hl.monitor({
	output = "desc:BNQ BenQ GW2780 R4N0461001Q",
	mode = "1920x1080@60.00",
	position = "0x0",
	scale = 1,
	vrr = 0,
	sdr_min_luminance = 0.2,
	sdr_max_luminance = 80,
})

hl.monitor({
	output = "desc:AU Optronics 0x48EC",
	-- disabled = true,
})
