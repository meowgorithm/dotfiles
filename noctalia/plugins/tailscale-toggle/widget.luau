--!nonstrict

local GLYPH = "grid-dots"
local GLYPH_SIZE = 18
local COLOR_DISCONNECTED = "on_surface_variant"

local running = false
local busy = false

local function render()
  local vertical = barWidget.isVertical()
  local container = vertical and ui.column or ui.row
  local children = {
    ui.glyph({
      key = "mark",
      name = GLYPH,
      size = GLYPH_SIZE,
      color = not running and COLOR_DISCONNECTED or nil,
    }),
  }
  if not running then
    local strikeProps = {
      key = "strike",
      width = 2,
      height = 21,
      radius = 1,
      fill = COLOR_DISCONNECTED,
      rotation = -45,
    }
    if vertical then
      strikeProps.translateY = -(GLYPH_SIZE / 2 + 21 / 2)
    else
      strikeProps.translateX = -(GLYPH_SIZE / 2 + 1)
    end
    table.insert(children, ui.box(strikeProps))
  end
  barWidget.render(container({
    gap = 0,
    align = "center",
    justify = "start",
    width = GLYPH_SIZE,
    height = GLYPH_SIZE,
  }, children))
  if running then
    barWidget.setTooltip("Tailscale is on. Click to turn off.")
  else
    barWidget.setTooltip("Tailscale is off. Click to turn on.")
  end
end

local function refresh()
  noctalia.runAsync("tailscale status --json | jq -r .BackendState", function(result)
    if result and result.exitCode == 0 then
      local state = (result.stdout or ""):gsub("%s+", "")
      running = state == "Running"
    end
    render()
  end, 5000)
end

local function toggle()
  if busy then
    return
  end
  busy = true
  local command = running and "tailscale down" or "tailscale up"
  noctalia.runAsync(command, function(result)
    busy = false
    if not result or result.exitCode ~= 0 then
      local detail = result and (result.stderr or result.stdout) or "no result"
      noctalia.notifyError("Tailscale", "Toggle failed: " .. tostring(detail))
    end
    refresh()
  end, 30000)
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