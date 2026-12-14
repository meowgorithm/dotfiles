--!nonstrict

local SERVICE = "gufo-qwen4.service"
local ICON_SIZE = 18

local running = false
local busy = false

local function render()
  barWidget.setImage(running and "laptop-on.svg" or "laptop-off.svg", false, ICON_SIZE)
  if busy then
    barWidget.setTooltip(running and "Stopping gufo Qwen4…" or "Starting gufo Qwen4…")
  elseif running then
    barWidget.setTooltip("gufo Qwen4 is on. Click to stop.")
  else
    barWidget.setTooltip("gufo Qwen4 is off. Click to start.")
  end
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
  render()
  local action = running and "stop" or "start"
  noctalia.runAsync("systemctl --user " .. action .. " " .. SERVICE, function(result)
    busy = false
    if not result or result.exitCode ~= 0 then
      local detail = result and (result.stderr or result.stdout) or "no result"
      noctalia.notifyError("gufo Qwen4", "Toggle failed: " .. tostring(detail))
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
