-- After rendering: date the items of the feed. Quarto gives them the time when their file was last written, which is
-- the time of the checkout where the website is made. The address of an entry has its day.

local path = (os.getenv("QUARTO_PROJECT_OUTPUT_DIR") or "_site") .. "/index.xml"
local file = io.open(path, "rb")
-- No entry yet, no feed.
if not file then return end
local feed = file:read("a")
file:close()

local days = { "Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat" }
local months = { "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" }

feed = feed:gsub("<item>.-</item>", function(item)
  local year, month, day = item:match("<link>[^<]*/(%d%d%d%d)%-(%d%d)%-(%d%d)%.html</link>")
  if not year then return nil end
  -- Noon, so that it is the same day almost everywhere.
  local weekday = os.date("*t", os.time({ year = year, month = month, day = day, hour = 12 })).wday
  local date = string.format("%s, %s %s %s 12:00:00 GMT", days[weekday], day, months[tonumber(month)], year)
  return (item:gsub("<pubDate>[^<]*</pubDate>", "<pubDate>" .. date .. "</pubDate>"))
end)

file = assert(io.open(path, "wb"))
file:write(feed)
file:close()
