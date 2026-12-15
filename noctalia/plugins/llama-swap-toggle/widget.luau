--!nonstrict

local SERVICE = "llama-swap.service"
local ICON_SIZE = 18

local running = nil
local modelState = "unknown"
local busy = false
local generation = 0

local function render()
  local icon = "laptop-off.svg"
  if running and modelState == "loaded" then
    icon = "laptop-on.svg"
  elseif running and modelState == "unloaded" then
    icon = "laptop-idle.svg"
  end
  barWidget.setImage(icon, false, ICON_SIZE)
  local tooltip
  if running == nil then
    tooltip = "llama-swap service status unknown."
  elseif not running then
    tooltip = "llama-swap is stopped. Click to start."
  elseif modelState == "loaded" then
    tooltip = "llama-swap is active; a model is loaded. Click to stop."
  elseif modelState == "unloaded" then
    tooltip = "llama-swap is active; no model is loaded. Click to stop."
  elseif modelState == "transitioning" then
    tooltip = "llama-swap is active; a model is starting or stopping. Click to stop."
  else
    tooltip = "llama-swap is active; model status unknown. Click to stop."
  end
  if busy then
    tooltip = "llama-swap service is changing."
  end
  barWidget.setTooltip(tooltip)
end

local function refresh()
  if busy then return end
  generation = generation + 1
  local request = generation
  noctalia.runAsync("systemctl --user is-active " .. SERVICE, function(result)
    if request ~= generation or busy then return end
    local state = result and (result.stdout or ""):gsub("%s+", "") or ""
    if state == "active" then
      running = true
      modelState = "unknown"
      render()
      noctalia.runAsync([[curl --silent --show-error --fail --max-time 3 http://127.0.0.1:8080/running | jq -er 'if (.running | type) != "array" or any(.running[]; (.state | type) != "string") then error("invalid response") elif any(.running[]; .state == "ready") then "loaded" elif any(.running[]; .state == "starting" or .state == "stopping") then "transitioning" elif all(.running[]; .state == "stopped" or .state == "shutdown") then "unloaded" else error("unknown state") end']], function(apiResult)
        if request ~= generation or busy then return end
        local value = apiResult and (apiResult.stdout or ""):gsub("%s+", "") or ""
        if apiResult and apiResult.exitCode == 0 and (value == "loaded" or value == "unloaded" or value == "transitioning") then
          modelState = value
        else
          modelState = "unknown"
        end
        render()
      end, 5000)
    else
      if state == "inactive" or state == "failed" then
        running = false
      else
        running = nil
      end
      modelState = "unknown"
      render()
    end
  end, 5000)
end

local function toggle()
  if busy or running == nil then return end
  busy = true
  generation = generation + 1
  local command = "systemctl --user " .. (running and "stop " or "start ") .. SERVICE
  render()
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
