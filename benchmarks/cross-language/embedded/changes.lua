local function summarize(rows)
    local added, deleted, large, biggest = 0, 0, 0, 0
    for i = 1, #rows do
        local row = rows[i]
        local a, d = row[1], row[2]
        local size = a + d
        added, deleted = added + a, deleted + d
        if size >= 100 then large = large + 1 end
        if size > biggest then biggest = size end
    end
    return {added, deleted, large, biggest}
end
