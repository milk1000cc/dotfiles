-- Ghostty の新規ウィンドウの位置を補正する
-- メインディスプレイが選択されている状態で起動すると、サブディスプレイで window-position-x / y が効かないため (v1.4.0)
hs.window.filter.new("Ghostty"):subscribe(hs.window.filter.windowCreated, function(win)
  local frame = hs.screen.primaryScreen():next():frame()
  win:setTopLeft({ x = frame.x + 10, y = frame.y + 10 })
end)
