-- TODO(sdh): reorganize this file, it's a huge mess.

os.execute("sh -c \"> ~/awesome.log\"")
local function debug_log(c)
  os.execute("sh -c 'echo " .. c .. " >> ~/awesome.log'")
end

-- Standard awesome library
local gears = require("gears")
local awful = require("awful")
require("awful.autofocus")
-- Widget and layout library
local wibox = require("wibox")
-- Theme handling library
local beautiful = require("beautiful")
-- Notification library
local naughty = require("naughty")
local menubar = require("menubar")
local hotkeys_popup = require("awful.hotkeys_popup").widget

local volume_widget = require('awesome-wm-widgets.volume-widget.volume')
local ruled = require("ruled")

-- local batteryarc_widget = pcall(require, "awesome-wm-widgets.batteryarc-widget.batteryarc")
-- if not batteryarc_widget then
--    batteryarc_widget = function(...) return nil end
-- end

-- Load Debian menu entries
require("debian.menu")

-- {{{ Error handling
-- Check if awesome encountered an error during startup and fell back to
-- another config (This code will only ever execute for the fallback config)
if awesome.startup_errors then
    naughty.notify({ preset = naughty.config.presets.critical,
                     title = "Oops, there were errors during startup!",
                     text = awesome.startup_errors })
end

-- Handle runtime errors after startup
do
    local in_error = false
    awesome.connect_signal("debug::error", function (err)
        -- Make sure we don't go into an endless error loop
        if in_error then return end
        in_error = true

        naughty.notify({ preset = naughty.config.presets.critical,
                         title = "Oops, an error happened!",
                         text = tostring(err) })
        in_error = false
    end)
end
-- }}}

-- {{{ Variable definitions
-- Themes define colours, icons, font and wallpapers.
beautiful.init(awful.util.get_themes_dir() .. "default/theme.lua")

-- This is used later as the default terminal and editor to run.
terminal = os.getenv("HOME") .. "/local/bin/alacritty" -- "x-terminal-emulator"
-- lock = "xflock4"
-- lock = "gnome-screensaver-command -l"
-- lock = "dm-tool lock"
lock = "xsecurelock"
chrome = os.getenv("HOME") .. "/local/bin/chrome"
chromeFlags = ""

playerctl = "playerctl --player=spotify "

extraChromeFlags = true
if extraChromeFlags then
  chromeFlags = "--disable-features=UseChromeOSDirectVideoDecoder " ..
                "--enable-features=VaapiVideoDecoder,CanvasOopRasterization,VaapiVideoEncoder,WebUIDarkMode " ..
                "--ignore-gpu-blocklist " ..
                "--high-dpi-support=1 " ..
                "--force-device-scale-factor=1 " ..
                "--enable-gpu-rasterization " ..
                "--enable-zero-copy " ..
                "--password-store=gnome "
end

editor = os.getenv("EDITOR") or "editor"
editor_cmd = terminal .. " -e " .. editor

-- Default modkey.
-- Usually, Mod4 is the key with a logo between Control and Alt.
-- If you do not like this or do not have such a key,
-- I suggest you to remap Mod4 to another key using xmodmap or other tools.
-- However, you can use another modifier like Mod1, but it may interact with others.
modkey = "Mod4"

-- Table of layouts to cover with awful.layout.inc, order matters.
awful.layout.layouts = {
    awful.layout.suit.floating,
    awful.layout.suit.tile,
    awful.layout.suit.tile.left,
    awful.layout.suit.tile.bottom,
    awful.layout.suit.tile.top,
    awful.layout.suit.fair.horizontal, -- sdh: This one is awesome!
    awful.layout.suit.fair, -- sdh: I'm dubious on this
    awful.layout.suit.spiral, -- sdh: Testing this provisionally?
    awful.layout.suit.spiral.dwindle, -- sdh: Testing this provisionally?
    awful.layout.suit.max,
    -- awful.layout.suit.max.fullscreen, -- sdh: Covers top bar
    -- awful.layout.suit.magnifier, -- sdh: I don't find this useful
    -- awful.layout.suit.corner.nw, -- sdh: I dislike how inflexible this is
    -- awful.layout.suit.corner.ne, -- sdh: commented out by default
    -- awful.layout.suit.corner.sw, -- sdh: commented out by default
    -- awful.layout.suit.corner.se, -- sdh: commented out by default
}
-- }}}

-- {{{ Helper functions
local function client_menu_toggle_fn()
    local instance = nil

    return function ()
        if instance and instance.wibox.visible then
            instance:hide()
            instance = nil
        else
            instance = awful.menu.clients({ theme = { width = 250 } })
        end
    end
end
-- }}}

-- {{{ Menu
-- Create a launcher widget and a main menu
myawesomemenu = {
   { "hotkeys", function() return false, hotkeys_popup.show_help end},
   { "manual", terminal .. " -e man awesome" },
   { "edit config", editor_cmd .. " " .. awesome.conffile },
   { "restart", awesome.restart },
   { "quit", function() awesome.quit() end}
}

mymainmenu = awful.menu({
  items = {
    { "awesome", myawesomemenu, beautiful.awesome_icon },
    { "Debian", debian.menu.Debian_menu.Debian },
    { "open terminal", terminal },
    -- sdh: added a few extra buttons
    { "settings", "gnome-control-center" }, -- TODO - move into submenu, copy others
    { "chrome", chrome .. " " .. chromeFlags },
    { "lock", lock },
  }})

mylauncher = awful.widget.launcher({ image = beautiful.awesome_icon,
                                     menu = mymainmenu })

-- Menubar configuration
menubar.utils.terminal = terminal -- Set the terminal for applications that require it
-- }}}

-- Keyboard map indicator and switcher
mykeyboardlayout = awful.widget.keyboardlayout()

-- {{{ Wibar
-- Create a textclock widget
mytextclock = wibox.widget.textclock()

-- sdh: Volume (and battery) widget
--local volumearc = require("volume")
--local batteryarc = require("battery")
--local volume = volume_widget:new({})

-- Create a wibox for each screen and add it
local taglist_buttons = awful.util.table.join(
                    awful.button({ }, 1, function(t) t:view_only() end),
                    awful.button({ modkey }, 1, function(t)
                                              if client.focus then
                                                  client.focus:move_to_tag(t)
                                              end
                                          end),
                    awful.button({ }, 3, awful.tag.viewtoggle),
                    awful.button({ modkey }, 3, function(t)
                                              if client.focus then
                                                  client.focus:toggle_tag(t)
                                              end
                                          end),
                    awful.button({ }, 4, function(t) awful.tag.viewnext(t.screen) end),
                    awful.button({ }, 5, function(t) awful.tag.viewprev(t.screen) end)
                )

local tasklist_buttons = awful.util.table.join(
                     awful.button({ }, 1, function (c)
                                              if c == client.focus then
                                                  c.minimized = true
                                              else
                                                  -- Without this, the following
                                                  -- :isvisible() makes no sense
                                                  c.minimized = false
                                                  if not c:isvisible() and c.first_tag then
                                                      c.first_tag:view_only()
                                                  end
                                                  -- This will also un-minimize
                                                  -- the client, if needed
                                                  client.focus = c
                                                  c:raise()
                                              end
                                          end),
                     awful.button({ }, 3, client_menu_toggle_fn()),
                     awful.button({ }, 4, function ()
                                              awful.client.focus.byidx(1)
                                          end),
                     awful.button({ }, 5, function ()
                                              awful.client.focus.byidx(-1)
                                          end))

local function set_wallpaper(s)
    -- Wallpaper
    if beautiful.wallpaper then
        local wallpaper = beautiful.wallpaper
        -- If wallpaper is a function, call it with the screen
        if type(wallpaper) == "function" then
            wallpaper = wallpaper(s)
        end
        gears.wallpaper.maximized(wallpaper, s, true)
    end
end

-- Re-set wallpaper when a screen's geometry changes (e.g. different resolution)
screen.connect_signal("property::geometry", set_wallpaper)

awful.screen.connect_for_each_screen(function(s)
    -- Wallpaper
    set_wallpaper(s)

    -- Each screen has its own tag table.
    awful.tag({ "1", "2", "3", "4", "5", "6", "7", "8", "9" }, s, awful.layout.layouts[1])

    -- Create a promptbox for each screen
    s.mypromptbox = awful.widget.prompt()
    -- Create an imagebox widget which will contains an icon indicating which layout we're using.
    -- We need one layoutbox per screen.
    s.mylayoutbox = awful.widget.layoutbox(s)
    s.mylayoutbox:buttons(awful.util.table.join(
                           awful.button({ }, 1, function () awful.layout.inc( 1) end),
                           awful.button({ }, 3, function () awful.layout.inc(-1) end),
                           awful.button({ }, 4, function () awful.layout.inc( 1) end),
                           awful.button({ }, 5, function () awful.layout.inc(-1) end)))
    -- Create a taglist widget
    s.mytaglist = awful.widget.taglist(s, awful.widget.taglist.filter.all, taglist_buttons)

    -- Create a tasklist widget
    s.mytasklist = awful.widget.tasklist(s, awful.widget.tasklist.filter.currenttags, tasklist_buttons)

    -- Create the wibox
    s.mywibox = awful.wibar({ position = "top", screen = s })

    -- Add widgets to the wibox
    s.mywibox:setup {
        layout = wibox.layout.align.horizontal,
        { -- Left widgets
            layout = wibox.layout.fixed.horizontal,
            mylauncher,
            s.mytaglist,
            s.mypromptbox,
        },
        s.mytasklist, -- Middle widget
        { -- Right widgets
            layout = wibox.layout.fixed.horizontal,
            mykeyboardlayout,
            wibox.widget.systray(),
	    --volumearc, -- sdh
            volume_widget(),
            -- sdh (TODO - how to disable on non-laptop?)
	    --batteryarc_widget({
            --  warning_msg_title = "Houston, we have a problem",
            --}),
	    --wibox.widget.textbox("hello sailor"),
            mytextclock,
            s.mylayoutbox,
        }
    }
end)
-- }}}

-- {{{ Mouse bindings
root.buttons(awful.util.table.join(
    awful.button({ }, 3, function () mymainmenu:toggle() end),
    awful.button({ }, 4, awful.tag.viewnext),
    awful.button({ }, 5, awful.tag.viewprev)
))
-- }}}

-- {{{ Key bindings
globalkeys = awful.util.table.join(
    awful.key({ modkey,           }, "s",      hotkeys_popup.show_help,
              {description="show help", group="awesome"}),
    awful.key({ modkey,           }, "Left",   awful.tag.viewprev,
              {description = "view previous", group = "tag"}),
    awful.key({ modkey,           }, "Right",  awful.tag.viewnext,
              {description = "view next", group = "tag"}),
    awful.key({ modkey,           }, "Escape", awful.tag.history.restore,
              {description = "go back", group = "tag"}),

    awful.key({ modkey,           }, "j",
        function ()
            awful.client.focus.byidx( 1)
        end,
        {description = "focus next by index", group = "client"}
    ),
    awful.key({ modkey,           }, "k",
        function ()
            awful.client.focus.byidx(-1)
        end,
        {description = "focus previous by index", group = "client"}
    ),
    awful.key({ modkey,           }, "w", function () mymainmenu:show() end,
              {description = "show main menu", group = "awesome"}),

    -- Layout manipulation
    awful.key({ modkey, "Shift"   }, "j", function () awful.client.swap.byidx(  1)    end,
              {description = "swap with next client by index", group = "client"}),
    awful.key({ modkey, "Shift"   }, "k", function () awful.client.swap.byidx( -1)    end,
              {description = "swap with previous client by index", group = "client"}),
    awful.key({ modkey, "Control" }, "j", function () awful.screen.focus_relative( 1) end,
              {description = "focus the next screen", group = "screen"}),
    awful.key({ modkey, "Control" }, "k", function () awful.screen.focus_relative(-1) end,
              {description = "focus the previous screen", group = "screen"}),
    awful.key({ modkey,           }, "u", awful.client.urgent.jumpto,
              {description = "jump to urgent client", group = "client"}),
    awful.key({ modkey,           }, "Tab",
        function ()
            awful.client.focus.history.previous()
            if client.focus then
                client.focus:raise()
            end
        end,
        {description = "go back", group = "client"}),

    -- Standard program
    awful.key({ modkey,           }, "Semicolon", function () awful.spawn(chrome .. "https://emoji.julien-marcou.fr/") end,
              {description = "open a terminal", group = "launcher"}),
    awful.key({ modkey,           }, "Return", function () awful.spawn(terminal) end,
              {description = "open a terminal", group = "launcher"}),
    awful.key({ modkey, "Control" }, "r", awesome.restart,
              {description = "reload awesome", group = "awesome"}),
    awful.key({ modkey, "Shift"   }, "q", awesome.quit,
              {description = "quit awesome", group = "awesome"}),

    awful.key({ modkey,           }, "l",     function () awful.tag.incmwfact( 0.05)          end,
              {description = "increase master width factor", group = "layout"}),
    awful.key({ modkey,           }, "h",     function () awful.tag.incmwfact(-0.05)          end,
              {description = "decrease master width factor", group = "layout"}),
    awful.key({ modkey, "Shift"   }, "h",     function () awful.tag.incnmaster( 1, nil, true) end,
              {description = "increase the number of master clients", group = "layout"}),
    awful.key({ modkey, "Shift"   }, "l",     function () awful.tag.incnmaster(-1, nil, true) end,
              {description = "decrease the number of master clients", group = "layout"}),
    awful.key({ modkey, "Control" }, "h",     function () awful.tag.incncol( 1, nil, true)    end,
              {description = "increase the number of columns", group = "layout"}),
    awful.key({ modkey, "Control" }, "l",     function () awful.tag.incncol(-1, nil, true)    end,
              {description = "decrease the number of columns", group = "layout"}),
    awful.key({ modkey,           }, "space", function () awful.layout.inc( 1)                end,
              {description = "select next", group = "layout"}),
    awful.key({ modkey, "Shift"   }, "space", function () awful.layout.inc(-1)                end,
              {description = "select previous", group = "layout"}),

    awful.key({ modkey, "Control" }, "n",
              function ()
                  local c = awful.client.restore()
                  -- Focus restored client
                  if c then
                      client.focus = c
                      c:raise()
                  end
              end,
              {description = "restore minimized", group = "client"}),

    -- Prompt
    awful.key({ modkey },            "r",     function () awful.screen.focused().mypromptbox:run() end,
              {description = "run prompt", group = "launcher"}),

    awful.key({ modkey }, "x",
              function ()
                  awful.prompt.run {
                    prompt       = "Run Lua code: ",
                    textbox      = awful.screen.focused().mypromptbox.widget,
                    exe_callback = awful.util.eval,
                    history_path = awful.util.get_cache_dir() .. "/history_eval"
                  }
              end,
              {description = "lua execute prompt", group = "awesome"}),
    -- Menubar
    awful.key({ modkey }, "p", function() menubar.show() end,
              {description = "show the menubar", group = "launcher"})

    -- sdh bindings
    -- TODO(sdh): add naughty notifications with volume levels
    ,awful.key({ modkey }, "F11", function () awful.spawn("pkill -HUP awesome") end)
    ,awful.key({ modkey }, "F12", function () awful.spawn(lock) end)
    ,awful.key({ }, "XF86Favorites", function ()
                 awful.spawn("xterm -name prodaccess -e 'prodaccess; updatecert'", {
                                floating = true,
                                tag = mouse.screen.selected_tag,
                                placement = awful.placement.under_mouse,
                 })
               end)
    ,awful.key({ modkey }, "Insert", function () awful.spawn("xclip -o | ~/local/bin/xclipd copy") end)

    -- sdh - resize vertically (only in awesomewm v4)
    -- ,awful.key({ modkey, "Shift" }, "Next",  function (c) c:relative_move(20, 20, -40, -40) end)
    -- ,awful.key({ modkey, "Shift" }, "Prior", function (c) c:relative_move(-20, -20, 40, 40) end)
    -- sdh - resize vertically (only in 3.x)
    ,awful.key({ modkey, "Shift", "Control" }, "Right", function () awful.tag.incmwfact(-0.01) end)
    ,awful.key({ modkey, "Shift", "Control" }, "Left",  function () awful.tag.incmwfact( 0.01) end)
    ,awful.key({ modkey, "Shift", "Control" }, "Down",  function () awful.client.incwfact( 0.01) end)
    ,awful.key({ modkey, "Shift", "Control" }, "Up",    function () awful.client.incwfact(-0.01) end)

    -- sdh - laptop only?
    -- ,awful.key({ modkey, "Control" }, "F12",
    --     function ()
    --         awful.spawn(os.getenv("HOME") .. "/local/bin/suspend.sh") end)

    -- ,awful.key({ }, "XF86AudioRaiseVolume", function() volumearc.up() end)
    -- ,awful.key({ }, "XF86AudioLowerVolume", function() volumearc.down() end)
    -- ,awful.key({ }, "XF86AudioMute", function () volumearc.toggle() end)
    -- ,awful.key({ "Shift" }, "XF86AudioMute",
    --    function() 
    --      volumearc.toggle()
    --      gears.timer.start_new(30, function() volumearc.toggle() end)
    --    end)
    -- ,awful.key({ }, "XF86AudioPlay",
    --    function() awful.spawn(os.getenv("HOME") .. "/local/bin/connect-headset connect") end)
    -- ,awful.key({ "Shift" }, "XF86AudioPlay",
    --    function() awful.spawn(os.getenv("HOME") .. "/local/bin/connect-headset disconnect") end)

    ,awful.key({ }, "XF86AudioRaiseVolume", function() volume_widget.inc() end)
    ,awful.key({ }, "XF86AudioLowerVolume", function() volume_widget.dec() end)
    ,awful.key({ }, "XF86AudioMute", function () volume_widget.toggle() end)
    ,awful.key({ }, "XF86AudioPlay",
       function() awful.spawn(playerctl .. "playpause") end)
    ,awful.key({ }, "XF86AudioNext",
       function() awful.spawn(playerctl .. "next") end)
    ,awful.key({ }, "XF86AudioPrevious",
       function() awful.spawn(playerctl .. "previous") end)

    -- Brightness
    ,awful.key({ }, "XF86MonBrightnessDown", function ()
        awful.util.spawn("bright -") end)
    ,awful.key({ }, "XF86MonBrightnessUp", function ()
        awful.util.spawn("bright +") end)

    -- See if we can make Super+Shift+Left/right work
    ,awful.key({ modkey, "Shift"  }, "Left",
      function (c)
        if client.focus then
          local curidx = awful.tag.getidx()
	  local screen = awful.screen.focused()
	  local idx = curidx - 1
	  if idx < 1 then idx = 9 end
	  local tag = client.focus.screen.tags[i]
	  client.focus:move_to_tag(client.focus.screen.tags[idx])
          awful.tag.viewprev()
        end
      end)
    ,awful.key({ modkey, "Shift"   }, "Right",
      function (c)
        if client.focus then
          local curidx = awful.tag.getidx()
	  local screen = awful.screen.focused()
	  local idx = math.fmod(curidx, 9) + 1
	  local tag = client.focus.screen.tags[i]
	  client.focus:move_to_tag(client.focus.screen.tags[idx])
          awful.tag.viewnext()
        end
      end)
    ,awful.key({ modkey }, "F7", switch) -- has the laptop icon on it
    -- SDH: play around with preset tmux layouts?
    ,awful.key({ modkey, "Shift" }, "Return",
        function ()
            -- awful.spawn(terminal .. " -e " .. os.getenv("HOME") .. "/local/bin/tmux-start")
	    -- TODO(sdh): why doesn't this work?!?!?
            awful.spawn(terminal .. " -e " .. "tmux-start")
        end)
    ,awful.key({ modkey }, "b",
        function () awful.spawn(os.getenv("HOME") .. "/local/bin/rotate-bg") end)
    ,awful.key({ modkey, "Shift" }, "z",
        function () -- SDH: Set up a new three-window layout
	  -- awful.layout.set(awful.layout.suit.tile.left)
          -- awful.spawn(terminal .. " -e " .. os.getenv("HOME") .. "/local/bin/tmux-start")
          -- awful.spawn(terminal .. " -e " .. os.getenv("HOME") .. "/local/bin/tmux-start")
          -- awful.spawn(terminal .. " -e " .. os.getenv("HOME") .. "/local/bin/tmux-start")
	end)
)

clientkeys = awful.util.table.join(
    awful.key({ modkey,           }, "f",
        function (c)
            c.fullscreen = not c.fullscreen
            c:raise()
        end,
        {description = "toggle fullscreen", group = "client"}),
    awful.key({ modkey, "Shift"   }, "c",      function (c) c:kill()                         end,
              {description = "close", group = "client"}),
    awful.key({ modkey, "Control" }, "space",  awful.client.floating.toggle                     ,
              {description = "toggle floating", group = "client"}),
    awful.key({ modkey, "Control" }, "Return", function (c) c:swap(awful.client.getmaster()) end,
              {description = "move to master", group = "client"}),
    awful.key({ modkey,           }, "o",      function (c) c:move_to_screen()               end,
              {description = "move to screen", group = "client"}),
    awful.key({ modkey,           }, "t",      function (c) c.ontop = not c.ontop            end,
              {description = "toggle keep on top", group = "client"}),
    awful.key({ modkey,           }, "n",
        function (c)
            -- The client currently has the input focus, so it cannot be
            -- minimized, since minimized clients can't have the focus.
            c.minimized = true
        end ,
        {description = "minimize", group = "client"}),
    awful.key({ modkey,           }, "m",
        function (c)
            c.maximized = not c.maximized
            c:raise()
        end ,
        {description = "maximize", group = "client"})
)

-- Bind all key numbers to tags.
-- Be careful: we use keycodes to make it works on any keyboard layout.
-- This should map on the top row of your keyboard, usually 1 to 9.
for i = 1, 9 do
    globalkeys = awful.util.table.join(globalkeys,
        -- View tag only.
        awful.key({ modkey }, "#" .. i + 9,
                  function ()
                        local screen = awful.screen.focused()
                        local tag = screen.tags[i]
                        if tag then
                           tag:view_only()
                        end
                  end,
                  {description = "view tag #"..i, group = "tag"}),
        -- Toggle tag display.
        awful.key({ modkey, "Control" }, "#" .. i + 9,
                  function ()
                      local screen = awful.screen.focused()
                      local tag = screen.tags[i]
                      if tag then
                         awful.tag.viewtoggle(tag)
                      end
                  end,
                  {description = "toggle tag #" .. i, group = "tag"}),
        -- Move client to tag.
        awful.key({ modkey, "Shift" }, "#" .. i + 9,
                  function ()
                      if client.focus then
                          local tag = client.focus.screen.tags[i]
                          if tag then
                              client.focus:move_to_tag(tag)
                          end
                     end
                  end,
                  {description = "move focused client to tag #"..i, group = "tag"}),
        -- Toggle tag on focused client.
        awful.key({ modkey, "Control", "Shift" }, "#" .. i + 9,
                  function ()
                      if client.focus then
                          local tag = client.focus.screen.tags[i]
                          if tag then
                              client.focus:toggle_tag(tag)
                          end
                      end
                  end,
                  {description = "toggle focused client on tag #" .. i, group = "tag"})
    )
end

clientbuttons = awful.util.table.join(
    awful.button({ }, 1, function (c) client.focus = c; c:raise() end),
    awful.button({ modkey }, 1, awful.mouse.client.move),
    awful.button({ modkey }, 3, awful.mouse.client.resize))

-- SDH: Additional key bindings...
-- See http://www.holgerschurig.de/en/awesome-4.0-bindings/

local function globalkey(mod, key, func, desc)
   local key = awful.key(mod, key, func, desc)
   for k,v in pairs(key) do
      table.insert(globalkeys, v)
   end
end

local function clientkey(mod, key, func, desc)
   local key = awful.key(mod, key, func, desc)
   for k,v in pairs(key) do
      table.insert(clientkeys, v)
   end
end

-- Super+Ctrl+T: Toggle title bar on an individual window
clientkey({modkey, "Control"}, "t",
   awful.titlebar.toggle,
   {description = "Toggle title bar", group = "Clients"})






-- Set keys
root.keys(globalkeys)
-- }}}

-- {{{ Rules
-- Rules to apply to new clients (through the "manage" signal).
awful.rules.rules = {
    -- All clients will match this rule.
    { rule = { },
      properties = { border_width = beautiful.border_width,
                     border_color = beautiful.border_normal,
                     focus = awful.client.focus.filter,
                     raise = true,
                     keys = clientkeys,
                     buttons = clientbuttons,
                     screen = awful.screen.preferred,
                     placement = awful.placement.no_overlap+awful.placement.no_offscreen
     }
    },

    -- Floating clients.
    { rule_any = {
        instance = {
          "DTA",  -- Firefox addon DownThemAll.
          "copyq",  -- Includes session name in class.
        },
        class = {
          "Arandr",
          "Gpick",
          "Kruler",
          "MessageWin",  -- kalarm.
          "Sxiv",
          "Wpa_gui",
          "pinentry",
          "veromix",
          "xtightvncviewer"},

        name = {
          "Event Tester",  -- xev.
        },
        role = {
          "AlarmWindow",  -- Thunderbird's calendar.
          "pop-up",       -- e.g. Google Chrome's (detached) Developer Tools.
        }
      }, properties = { floating = true }},

    -- Add titlebars to normal clients and dialogs
    { rule_any = {type = { "normal", "dialog" }
      }, properties = { titlebars_enabled = true }
    },

    -- Set Firefox to always map on the tag named "2" on screen 1.
    -- { rule = { class = "Firefox" },
    --   properties = { screen = 1, tag = "2" } },
}
-- }}}

-- {{{ Signals
-- Signal function to execute when a new client appears.
client.connect_signal("manage", function (c)
    -- Set the windows at the slave,
    -- i.e. put it at the end of others instead of setting it master.
    -- if not awesome.startup then awful.client.setslave(c) end

    if awesome.startup and
      not c.size_hints.user_position
      and not c.size_hints.program_position then
        -- Prevent clients from being unreachable after screen count changes.
        awful.placement.no_offscreen(c)
    end
end)

-- Add a titlebar if titlebars_enabled is set to true in the rules.
client.connect_signal("request::titlebars", function(c)
    -- buttons for the titlebar
    local buttons = awful.util.table.join(
        awful.button({ }, 1, function()
            client.focus = c
            c:raise()
            awful.mouse.client.move(c)
        end),
        awful.button({ }, 3, function()
            client.focus = c
            c:raise()
            awful.mouse.client.resize(c)
        end)
    )

    awful.titlebar(c) : setup {
        { -- Left
            awful.titlebar.widget.iconwidget(c),
            buttons = buttons,
            layout  = wibox.layout.fixed.horizontal
        },
        { -- Middle
            { -- Title
                align  = "center",
                widget = awful.titlebar.widget.titlewidget(c)
            },
            buttons = buttons,
            layout  = wibox.layout.flex.horizontal
        },
        { -- Right
            awful.titlebar.widget.floatingbutton (c),
            awful.titlebar.widget.maximizedbutton(c),
            awful.titlebar.widget.stickybutton   (c),
            awful.titlebar.widget.ontopbutton    (c),
            awful.titlebar.widget.closebutton    (c),
            layout = wibox.layout.fixed.horizontal()
        },
        layout = wibox.layout.align.horizontal
    }
    -- Hide the title bar if we're not floating
    -- http://www.holgerschurig.de/en/awesome-4.0-titlebars/
    local l = awful.layout.get(c.screen)
    if not (l.name == "floating" or c.floating) then
       awful.titlebar.hide(c)
    end
end)

client.connect_signal("property::floating", function(c)
  if c.floating then
    awful.titlebar.show(c)
  else
    awful.titlebar.hide(c)
  end
end)

-- TODO(sdh): This doesn't seem to make any difference, for some reason?
-- We might try to debug it by printing some messages?
awful.tag.attached_connect_signal(s, "property::layout", function (t)
  local float = t.layout.name == "floating"
  for _,c in pairs(t:clients()) do
    c.floating = float
  end
end)

-- Enable sloppy focus, so that focus follows mouse.
client.connect_signal("mouse::enter", function(c)
    if awful.layout.get(c.screen) ~= awful.layout.suit.magnifier
        and awful.client.focus.filter(c) then
        client.focus = c
    end
end)

client.connect_signal("focus", function(c) c.border_color = beautiful.border_focus end)
client.connect_signal("unfocus", function(c) c.border_color = beautiful.border_normal end)
-- }}}

-- SDH: Windows-style edge snapping is annoying and I've never wanted it.
awful.mouse.snap.client_enabled = false
awful.mouse.snap.edge_enabled = false

-- SDH: Add goobuntu-indicator (the little "G" icon)
awful.util.spawn_with_shell("/usr/share/goobuntu-indicator/goobuntu_indicator.py")

-- SDH: chrome notifications: http://g/awesome-users/N7o8tbqTv94
naughty.config.defaults.screen = 1
naughty.config.defaults.timeout = 0
naughty.config.defaults.font = "sans 10"
naughty.config.defaults.width = 256
naughty.config.defaults.icon_size = 32
naughty.config.presets.low.font = "sans 8"
naughty.config.presets.critical.font = "sans 12"
naughty.config.presets.critical.bg = "#dca3a3"
naughty.config.presets.critical.fg = "#000000"

-- SDH: do some things when we first start
awesome.connect_signal(
   "startup",
   function(args)
      awful.util.spawn("/home/sdh/local/bin/startup")
   end
)

-- SDH: dedupe notifications (https://gemini.google.com/corp/app/7760c9a524d77a3a)

local recent_notifications = {} -- Tiny sliding cache to track recent notifications
local DEBOUNCE_TIME = 2 -- seconds to ignore exact duplicates

-- v3
ruled.notification.connect_signal("request::rules", function()
    -- 1. GLOBAL RULE FOR ALL NOTIFICATIONS
    ruled.notification.append_rule {
        id       = "global_mouse_bindings",
        rule     = { }, 
        callback = function(n)
            n:connect_signal("request::display", function()
                local wibox = n.box
                if wibox then
                    wibox:buttons(
                        awful.util.table.join(
                            -- LEFT CLICK: Explicitly invoke the app's default canvas action
                            awful.button({ }, 1, function()
                                -- Look for a primary action, fallback to legacy execution hook, 
                                -- or just dismiss if the app sent nothing.
                                if #n.actions > 0 and n.actions[1].id ~= "default" then
                                    n.actions[1]:keep_alive_invoke()
                                elseif type(n.run) == "function" then
                                    n.run() -- Executes Chrome's main canvas-click target
                                else
                                    n:destroy(naughty.notification_closed_reason.dismissed)
                                end
                            end),
                            
                            -- RIGHT CLICK: Absolute nuclear option. Destroy the window completely,
                            -- skipping all child action captures or default link triggers.
                            awful.button({ }, 3, function()
                                n:destroy(naughty.notification_closed_reason.dismissed)
                            end)
                        )
                    )
                end
            end)
        end
    }

    -- 2. SPECIFIC CHROME DE-DUPLICATOR RULE
    ruled.notification.append_rule {
        id       = "chrome_deduplicator",
        rule     = { app_name = "Google Chrome" },
        callback = function(n)
            local current_time = os.time()
            local notif_key = (n.title or "") .. "||" .. (n.message or "")

            if recent_notifications[notif_key] then
                if os.difftime(current_time, recent_notifications[notif_key]) < DEBOUNCE_TIME then
                    n.ignore = true
                    return
                end
            end
            recent_notifications[notif_key] = current_time
        end
    }
end)



-- -- v2
-- ruled.notification.connect_signal("request::rules", function()
--     -- 1. GLOBAL RULE FOR ALL NOTIFICATIONS
--     ruled.notification.append_rule {
--         id       = "global_mouse_bindings",
--         rule     = { }, 
--         properties = {
--             -- If you want red/critical alerts to auto-dismiss after a few seconds,
--             -- uncomment this next line. Otherwise, leave it commented to keep them pinned
--             -- until you explicitly click or right-click them away.
--             -- timeout = 5
--         },
--         callback = function(n)
--             -- Listen directly to the display engine event rather than attaching to the container widget.
--             -- This intercepts the physical click on the wibox canvas before child widgets consume it.
--             n:connect_signal("request::display", function()
--                 local wibox = n.box
--                 if wibox then
--                     wibox:buttons(
--                         awful.util.table.join(
--                             -- Left click: Default behavior
--                             awful.button({ }, 1, function()
--                                 if #n.actions > 0 then
--                                     n.actions[1]:keep_alive_invoke()
--                                 else
--                                     n:destroy(naughty.notification_closed_reason.dismissed)
--                                 end
--                             end),
--                             -- Right click: Bulletproof force-dismiss anywhere on the window
--                             awful.button({ }, 3, function()
--                                 n:destroy(naughty.notification_closed_reason.dismissed)
--                             end)
--                         )
--                     )
--                 end
--             end)
--         end
--     }

--     -- 2. SPECIFIC CHROME DE-DUPLICATOR RULE
--     ruled.notification.append_rule {
--         id       = "chrome_deduplicator",
--         rule     = { app_name = "Google Chrome" },
--         callback = function(n)
--             local current_time = os.time()
--             local notif_key = (n.title or "") .. "||" .. (n.message or "")

--             if recent_notifications[notif_key] then
--                 if os.difftime(current_time, recent_notifications[notif_key]) < DEBOUNCE_TIME then
--                     n.ignore = true
--                     return
--                 end
--             end
--             recent_notifications[notif_key] = current_time
--         end
--     }
-- end)

-- -- v1
-- ruled.notification.connect_signal("request::rules", function()
--     -- 1. GLOBAL RULE FOR ALL NOTIFICATIONS (Fixes Right-Click & Pinned Red Alerts)
--     ruled.notification.append_rule {
--         id       = "global_mouse_bindings",
--         rule     = { }, -- Empty match applies to EVERY notification
--         properties = {
--             -- This ensures even critical (red) alerts timeout normally if you want, 
--             -- or you can comment this out to keep them persistent but click-dismissible.
--             -- timeout = 5 
--         },
--         callback = function(n)
--             -- Bind mouse buttons properly using the correct layout context
--             n.buttons = {
--                 -- Left click (Button 1): Invoke the action/link if present, else dismiss
--                 awful.button({ }, 1, function()
--                     if #n.actions > 0 then
--                         n.actions[1]:keep_alive_invoke()
--                     else
--                         n:destroy(naughty.notification_closed_reason.dismissed)
--                     end
--                 end),
--                 -- Right click (Button 3): Force-kill the popup completely (fixes stuck alerts)
--                 awful.button({ }, 3, function()
--                     n:destroy(naughty.notification_closed_reason.dismissed)
--                 end)
--             }
--         end
--     }

--     -- 2. SPECIFIC CHROME DE-DUPLICATOR RULE
--     ruled.notification.append_rule {
--         id       = "chrome_deduplicator",
--         rule     = { app_name = "Google Chrome" },
--         callback = function(n)
--             local current_time = os.time()
--             local notif_key = (n.title or "") .. "||" .. (n.message or "")

--             if recent_notifications[notif_key] then
--                 if os.difftime(current_time, recent_notifications[notif_key]) < DEBOUNCE_TIME then
--                     -- Drop the duplicate tab notifications entirely
--                     n.ignore = true
--                     return
--                 end
--             end
--             recent_notifications[notif_key] = current_time
--         end
--     }
-- end)

-- BEGIN: Preserve client screen & tag assignments across KVM disconnects
local saved_clients = {}

-- Whenever a client's tags or screen change while screens are stable, record its state
local function record_client_state(c)
    if not c.screen or not c.first_tag then return end
    -- Only record if both screens are currently attached (prevents overwriting during collapse)
    if screen.count() >= 2 then
        local tags = {}
        for _, t in ipairs(c:tags()) do
            table.insert(tags, t.name)
        end
        saved_clients[c.window] = {
            screen_index = c.screen.index,
            tags = tags,
            floating = c.floating,
            geometry = c:geometry()
        }
    end
end

client.connect_signal("tagged", record_client_state)
client.connect_signal("untagged", record_client_state)
client.connect_signal("property::screen", record_client_state)
client.connect_signal("manage", record_client_state)

client.connect_signal("unmanage", function(c)
    saved_clients[c.window] = nil
end)

-- Restore clients to their recorded screen and tag(s) when a screen reconnects
screen.connect_signal("added", function(s)
    -- Delay slightly so tags are initialized on the new screen
    gears.timer.start_new(0.5, function()
        for _, c in ipairs(client.get()) do
            local state = saved_clients[c.window]
            if state and state.screen_index == s.index then
                local target_tags = {}
                for _, tag_name in ipairs(state.tags) do
                    local t = awful.tag.find_by_name(s, tag_name)
                    if t then
                        table.insert(target_tags, t)
                    end
                end
                if #target_tags > 0 then
                    c:move_to_screen(s)
                    c:tags(target_tags)
                    if state.floating then
                        c.floating = true
                        c:geometry(state.geometry)
                    end
                end
            end
        end
        return false
    end)
end)
-- END: Preserve client screen & tag assignments across KVM disconnects
