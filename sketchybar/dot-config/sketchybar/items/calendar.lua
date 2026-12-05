local settings = require("settings")
local colors = require("colors")

-- Padding item required because of bracket
-- sbar.add("item", { position = "right", width = settings.group_paddings })

local cal = sbar.add("item", "calendar", {
  label = {
    color = colors.white,
    padding_right = 8,
    width = 49,
    align = "right",
    font = { family = settings.font.numbers },
  },
  position = "right",
  update_freq = 30,
  padding_left = 1,
  padding_right = 15,
  -- Open Fantastical's mini window. A URL needs no Accessibility permission,
  -- unlike a System Events keystroke (which TCC ties to the sketchybar
  -- store path, so it would break on every SketchyBar update).
  click_script = "open 'x-fantastical3://show/mini'",
})

cal:subscribe({ "forced", "routine", "system_woke" }, function(env)
  cal:set({ label = os.date("%H:%M") })
end)
