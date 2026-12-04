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

-- The page that lists an id of a file: one of the file's parts where its
-- contents are spread over several pages, or else the file's own page.
local function page_of(entry, id)
    if entry.parts then
        local namespace, number = id:match('^(.-)%.(%d+)$')
        namespace = (namespace or id):lower()
        number = tonumber(number)
        for _, part in ipairs(entry.parts) do
            if part.namespaces then
                if part.namespaces[namespace] then
                    return part.page
                end
            elseif part.upto then
                if number and number <= part.upto then
                    return part.page
                end
            else
                return part.page
            end
        end
    end
    return entry.page
end

local function link(frame, template, routes)
    local args = frame:getParent().args
    local file = mw.text.trim(args[1] or '')
    local id = mw.text.trim(args[2] or '')
    local text = args[3] or id

    local entry = routes[file:lower()]
    if not entry then
        -- The words still stand; the page is filed where someone will see it.
        return text .. string.format(errors.wrapper, string.format(errors.unrecognized, file, template))
    end
    return string.format('[[%s#%s|%s]]', page_of(entry, id), id, text)
end

local p = {}

-- Template:EventLink
function p.event_link(frame)
    return link(frame, 'EventLink', cfg.events)
end

-- Template:DecisionLink
function p.decision_link(frame)
    return link(frame, 'DecisionLink', cfg.decisions)
end

return p
