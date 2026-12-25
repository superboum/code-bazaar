function love.load()
  pad_motion = 200

  pad_margin_from_border = 10
  pad_height = 150
  pad_width = 10

  h1 = love.graphics.getHeight() / 2 - pad_height / 2
  h1_x = pad_margin_from_border
  
  h2 = h1
  h2_x = love.graphics.getWidth() - pad_margin_from_border - pad_width

end

function love.update(dt)
  -- player 1
  if love.keyboard.isDown("q") then
  	h1 -= pad_motion*dt
  elseif love.keyboard.isDown("a") then
	h1 += pad_motion*dt
  end
  
  -- player 2
  if love.keyboard.isDown("p") then
	h2 -= pad_motion*dt
  elseif love.keyboard.isDown("l") then
	h2 += pad_motion*dt
  end

end

function love.draw()
  -- pad left
  love.graphics.rectangle("line", h1_x, h1, pad_width, pad_height)

  -- pad right
  love.graphics.rectangle("line", h2_x, h2, pad_width, pad_height)


end
