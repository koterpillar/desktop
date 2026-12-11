require("hs.ipc")

function realConfigPath()
  path = hs.configdir .. "/init.lua"
  return hs.fs.symlinkAttributes(path).target
end

configWatcher = hs.pathwatcher.new(realConfigPath(), hs.reload):start()

-- Dismiss individual Secretive signing notifications from Herdr Core, VS Code, and launchd.
local function isDismissibleSecretiveAlert(element, children)
  local title
  for _, child in ipairs(children) do
    if child:attributeValue("AXIdentifier") == "title" then
      title = child:attributeValue("AXValue")
      break
    end
  end
  if title ~= "Signed Request from Herdr Core"
    and title ~= "Signed Request from Code"
    and title ~= "Signed Request from launchd" then
    return false
  end

  -- Notification Center prefixes the description with its sender label.
  local description = element:attributeValue("AXAttributedDescription")
  if type(description) == "userdata" then
    description = description:getString()
  end
  local sender = type(description) == "string" and description:match("^([^,]+),")
  return sender == "Secretive" or sender == "SecretAgent"
end

local function dismissSecretiveSigningNotifications(element, ancestors)
  for _, ancestor in ipairs(ancestors) do
    if ancestor == element then
      return
    end
  end

  local children = element:attributeValue("AXChildren") or {}
  local subrole = element:attributeValue("AXSubrole")
  if subrole == "AXNotificationCenterBanner" or subrole == "AXNotificationCenterAlert" then
    if isDismissibleSecretiveAlert(element, children) then
      for _, action in ipairs(element:actionNames() or {}) do
        if action == "Close" or action:match("^Name:Close\n") then
          element:performAction(action)
          break
        end
      end
    end
    return
  end

  -- shortcut: collapsed stacks expose only Clear All, so match individual banners.
  ancestors[#ancestors + 1] = element
  for _, child in ipairs(children) do
    dismissSecretiveSigningNotifications(child, ancestors)
  end
  ancestors[#ancestors] = nil
end

secretiveSigningNotificationTimer = hs.timer.new(1, function()
  local app = hs.application.get("com.apple.notificationcenterui")
  if app then
    local center = hs.axuielement.applicationElement(app)
    for _, window in ipairs(center:attributeValue("AXWindows") or {}) do
      dismissSecretiveSigningNotifications(window, {})
    end
  end
end, true):start()

function orderedScreens()
  local screens = hs.screen.allScreens()
  local sorted = {}

  for _, screen in pairs(screens) do
    table.insert(sorted, screen)
  end

  table.sort(sorted, function(a, b)
    local af = a:fullFrame()
    local bf = b:fullFrame()
    return (af.w * af.h) > (bf.w * bf.h)
  end)

  return sorted
end

widgetMarginX = 78
widgetMarginY = 41
widgetSpacing = 15
widgetSizeX = 345

function zoomWindowCreated(win, app, event)
  if win:title() == "Zoom Workplace" then
    target = orderedScreens()[2]
    if target then
      win:moveToScreen(target)
      local screenFrame = target:frame()
      local newRect = hs.geometry.copy(screenFrame)
      newRect.x = screenFrame.x + widgetMarginX + widgetSizeX + widgetSpacing
      newRect.y = screenFrame.y + widgetMarginY
      newRect.x2 = screenFrame.x2 - widgetMarginX
      newRect.y2 = screenFrame.y2 - widgetMarginY
      win:setFrame(newRect)
    end
  elseif win:title() == "zoom floating video window" then
    target = orderedScreens()[2]
    if target then
      win:moveToScreen(target)
      local screenFrame = target:frame()
      local newRect = hs.geometry.copy(screenFrame)
      newRect.x = screenFrame.x2 - win:frame().w
      newRect.y = screenFrame.y
      newRect.w = win:frame().w
      newRect.h = win:frame().h
      win:setFrame(newRect)
    end
  end
end

zoomFilter = hs.window.filter.new('Zoom')
zoomFilter:subscribe(hs.window.filter.windowCreated, zoomWindowCreated)

function mainFullScreen(win)
  local target = orderedScreens()[1]
  if target then
    win:moveToScreen(target)
    win:setFrame(target:frame())
  end
end

function codeWindowCreated(win, app, event)
  mainFullScreen(win)
end

codeFilter = hs.window.filter.new('Code')
codeFilter:subscribe(hs.window.filter.windowCreated, codeWindowCreated)

function grokBuildWindowCreated(win, app, event)
  mainFullScreen(win)
end

grokBuildFilter = hs.window.filter.new('Grok Build')
grokBuildFilter:subscribe(hs.window.filter.windowCreated, grokBuildWindowCreated)

function refresh()
  local zoomApp = hs.application.get('us.zoom.xos')
  if zoomApp then
    for _, win in pairs(zoomApp:allWindows()) do
      zoomWindowCreated(win, zoomApp, nil)
    end
  end

  local codeApp = hs.application.get('Code')
  if codeApp then
    for _, win in pairs(codeApp:allWindows()) do
      codeWindowCreated(win, codeApp, nil)
    end
  end

  local grokBuildApp = hs.application.get('com.todesktop.230313mzl4w4u92')
  if grokBuildApp then
    for _, win in pairs(grokBuildApp:allWindows()) do
      grokBuildWindowCreated(win, grokBuildApp, nil)
    end
  end
end
