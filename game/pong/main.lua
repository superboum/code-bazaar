function love.load()
  love.window.setFullscreen(true, "desktop")

  font = love.graphics.getFont()
  pad_motion = 200

  pad_margin_from_border = 10
  pad_height = 150
  pad_width = 10

  h1 = 0
  h2 = 0
  h1_x = pad_margin_from_border
  h1_x_bump = h1_x + pad_width
  h2_x = 0
  h2_x_bump = 0

  ball_dx = 0
  ball_dy = 0
  ball_sz = 8
  ball_x = 0
  ball_y = 0

  score_x = 0
  score_left = 0
  score_right = 0
  ball_wait = true
end

function love.resize(w, h)
  pad_motion = love.graphics.getHeight() / 2
  pad_height = love.graphics.getHeight() / 4
  h1 = love.graphics.getHeight() / 2 - pad_height / 2
  h2 = h1
  h2_x = love.graphics.getWidth() - pad_margin_from_border - pad_width
  h2_x_bump = h2_x

  score_x = love.graphics.getWidth() / 2

  ball_x = love.graphics.getWidth() / 2
  ball_y = love.graphics.getHeight() / 2

end

function love.update(dt)
  -- restart
  if love.keyboard.isDown("r") then
	love.load()
  end

  if love.keyboard.isDown("escape") then
	love.event.quit()
  end

  if ball_wait and love.keyboard.isDown("space") then
	ball_dx = love.graphics.getWidth() / 3
	ball_dy = love.graphics.getHeight() / 2
	ball_wait = false
  end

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

  -- ball
  ball_x += ball_dx*dt
  ball_y += ball_dy*dt

  -- bounce on top/bottom
  if ball_y < 0 or ball_y > love.graphics.getHeight() then
	ball_dy *= -1 -- the real computation
  	ball_y += ball_dy*dt -- prettier on screen
  end

  -- bounce on pad or score
  if ball_x < h1_x_bump then
    if ball_y > h1 and ball_y < h1+pad_height then
      ball_dy = ((ball_y - h1 - (pad_height / 2)) / pad_height) * love.graphics.getHeight()
      ball_dx *= -1.2
    else
      -- @FIXME: update score
      ball_x = love.graphics.getWidth() / 2
      ball_y = love.graphics.getHeight() / 2
      ball_dx = 0
      ball_dy = 0
      ball_wait = true
      score_right += 1
    end 
  elseif ball_x > h2_x_bump then
    if ball_y > h2 and ball_y < h2+pad_height then
      ball_dy = ((ball_y - h2 - (pad_height / 2)) / pad_height) * love.graphics.getHeight()
      ball_dx *= -1.2
    else
      ball_x = love.graphics.getWidth() / 2
      ball_y = love.graphics.getHeight() / 2
      ball_dx = 0
      ball_dy = 0
      ball_wait = true
      score_left += 1
    end
  end


end

function love.draw()
  -- pad left
  love.graphics.rectangle("fill", h1_x, h1, pad_width, pad_height)

  -- pad right
  love.graphics.rectangle("fill", h2_x, h2, pad_width, pad_height)

  -- ball
  love.graphics.circle("fill", ball_x, ball_y, ball_sz)


  score_table = string.format("%d | %d", score_left, score_right)
  score_width = font:getWidth(score_table)
  love.graphics.print(score_table, score_x - score_width/2, 0)
end
