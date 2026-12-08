local weekdays = { "日", "一", "二", "三", "四", "五", "六" }

function update()
  local timestamp = os.time()
  local weekday = weekdays[tonumber(noctalia.formatTime("%w", timestamp)) + 1]
  local format = "%-m月%-d日 周" .. weekday .. " %H:%M"
  barWidget.setText(noctalia.formatTime(format, timestamp))
end

noctalia.setUpdateInterval(1000)
update()
