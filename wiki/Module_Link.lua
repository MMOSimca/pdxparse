-------------------------------------------------------------------------------
--
--                                 Module:Link
--
-- This module implements Template:EventLink and Template:DecisionLink, which
-- pdxparse writes wherever script names an event, a decision or a mission:
--
--   {{EventLink|SEA_Japan|SEA_japan_foreign_policy.1|The Title}}
--   {{DecisionLink|ENG|ENG_concessions_to_the_trade_unions|The Name}}
--
-- The first argument is the game file the thing is written in, the second its
-- id, which the page that lists it anchors it by, and the third the words to
-- show. Which page a file's contents are listed on is said in
-- Module:Link/config and nowhere else.
--
-- DRAFT, written alongside pdxparse and not yet run on the wiki.
-------------------------------------------------------------------------------

require('strict')

local cfg = mw.loadData('Module:Link/config')

local errors = {
    wrapper = '<span style="color: red; font-size: 11px;">(%s)</span>[[Category:Pages with unrecognized link files]]',
    unrecognized = 'Unrecognized file "%s" for [[Template:%s]]',
}

-- The page a routing entry comes to: a country's adjective or a shared name,
-- then what kind of thing is listed there.
local function page_of(entry, kind, splits_by_expansion)
    local name
    if entry.page then
        return entry.page
    elseif entry.shared then
        name = cfg.shared[entry.shared]
    else
        name = cfg.adjectives[entry.tag]
    end
    if not name then
        return nil
    end
    local page = name .. ' ' .. kind
    if splits_by_expansion and entry.base_game then
        page = page .. ' (base game)'
    end
    return page
end

local function link(frame, template, routes, kind, splits_by_expansion)
    local args = frame:getParent().args
    local file = mw.text.trim(args[1] or '')
    local id = mw.text.trim(args[2] or '')
    local text = args[3] or id

    local entry = routes[file:lower()]
    local page = entry and page_of(entry, kind, splits_by_expansion)
    if not page then
        -- The words still stand; the page is filed where someone will see it.
        return text .. string.format(errors.wrapper, string.format(errors.unrecognized, file, template))
    end
    return string.format('[[%s#%s|%s]]', page, id, text)
end

local p = {}

-- Template:EventLink. One country's events are split by expansion, as its
-- focus trees are: the newest on "<Adjective> events", the older on
-- "<Adjective> events (base game)".
function p.event_link(frame)
    return link(frame, 'EventLink', cfg.events, 'events', true)
end

-- Template:DecisionLink. One country's decisions and missions are all on
-- "<Adjective> decisions".
function p.decision_link(frame)
    return link(frame, 'DecisionLink', cfg.decisions, 'decisions', false)
end

return p
