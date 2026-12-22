local input = {}
for i = 1, 128 do input[i] = i <= 63 and "a" or "bc" end

local function fields()
    local text = table.concat(input, "/")
    local parts, start = {}, 1
    while true do
        local pos = text:find("/", start, true)
        if not pos then
            parts[#parts + 1] = text:sub(start)
            return parts
        end
        parts[#parts + 1] = text:sub(start, pos - 1)
        start = pos + 1
    end
end
