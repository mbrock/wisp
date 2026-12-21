-- The eight patterns in core/lisp/repo-benchmarks.wisp. False binds a part.
local routes = {
    {"GET", ""}, {"GET", "index.js"}, {"POST", "eval"},
    {"GET", "git", false, false}, {"POST", "git", false, "git-upload-pack"},
    {"OPTIONS", "git", false, false}, {"GET", "api", "health"},
    {"GET", "git", false, "info", "refs"},
}

local function match(pattern, parts)
    if #pattern ~= #parts then return nil end
    local bindings = {}
    for i = 1, #parts do
        if pattern[i] == false then
            bindings[#bindings + 1] = parts[i]
        elseif pattern[i] ~= parts[i] then
            return nil
        end
    end
    return bindings
end

local function route(parts)
    for i = 1, #routes do
        local bindings = match(routes[i], parts)
        if bindings then return bindings end
    end
    return "not-found"
end
