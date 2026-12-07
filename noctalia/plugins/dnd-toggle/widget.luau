--!nonstrict

local GLYPH_SIZE = 18
local COLOR_MUTED = "on_surface_variant"

local dndOn = false
local busy = false

local function render()
  barWidget.render(ui.glyph({
    key = "mark",
    name = dndOn and "bell-off" or "bell",
    size = GLYPH_SIZE,
    color = dndOn and COLOR_MUTED or nil,
  }))
  if dndOn then
    barWidget.setTooltip("Do Not Disturb is on. Click to turn off.")
  else
    barWidget.setTooltip("Do Not Disturb is off. Click to turn on.")
  end
end

local function refresh()
  noctalia.runAsync("noctalia msg notification-dnd-status", function(result)
    if result and result.exitCode == 0 then
      local state = (result.stdout or ""):gsub("%s+", "")
      dndOn = state == "on"
    end
    render()
  end, 5000)
end

local function toggle()
  if busy then
    return
  end
  busy = true
  noctalia.runAsync("noctalia msg notification-dnd-toggle", function(result)
    busy = false
    if not result or result.exitCode ~= 0 then
      local detail = result and (result.stderr or result.stdout) or "no result"
      noctalia.notifyError("Do Not Disturb", "Toggle failed: " .. tostring(detail))
    end
    refresh()
  end, 5000)
end

function update()
  noctalia.setUpdateInterval(5000)
  refresh()
end

function onClick()
  toggle()
end

function onIpc(event)
  if event == "toggle" then
    toggle()
  end
end

render()