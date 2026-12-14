--!nonstrict

local SERVICE = "llama-swap.service"
local ICON_SIZE = 18

local running = false
local busy = false

local function render()
  barWidget.setImage(running and "laptop-on.svg" or "laptop-off.svg", false, ICON_SIZE)
  barWidget.setTooltip(running and "llama-swap is active. Click to stop." or "llama-swap is not active. Click to start.")
end

local function refresh()
  noctalia.runAsync("systemctl --user is-active --quiet " .. SERVICE, function(result)
    running = result ~= nil and result.exitCode == 0
    render()
  end, 5000)
end

local function toggle()
  if busy then
    return
  end
  busy = true
  local command = "systemctl --user " .. (running and "stop " or "start ") .. SERVICE
  noctalia.runAsync(command, function(result)
    busy = false
    if not result or result.exitCode ~= 0 then
      local detail = result and (result.stderr or result.stdout) or "no result"
      noctalia.notifyError("llama-swap", "Toggle failed: " .. tostring(detail))
    end
    refresh()
  end, 30000)
end

function onClick()
  toggle()
end

function update()
  noctalia.setUpdateInterval(5000)
  refresh()
end

render()
