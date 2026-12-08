function update()
  barWidget.setVisible(noctalia.mediaPlayer() == nil)
end

barWidget.setGlyph("music-off")
noctalia.setUpdateInterval(250)
update()
