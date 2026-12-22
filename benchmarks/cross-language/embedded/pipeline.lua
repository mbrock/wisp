local input = {}
for i = 1, 64 do input[i] = i - 1 end

local function pipeline()
    local mapped, mirrored, large = {}, {}, {}
    for i = 1, #input do mapped[i] = input[i] + 1 end
    table.move(mapped, 1, #mapped, 1, mirrored)
    for i = #mapped, 1, -1 do mirrored[#mirrored + 1] = mapped[i] end
    for i = 1, #mirrored do
        if mirrored[i] >= 32 then large[#large + 1] = mirrored[i] end
    end
    return #large
end
