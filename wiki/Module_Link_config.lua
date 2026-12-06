-------------------------------------------------------------------------------
--
-- Routing for links to the pages that list events and decisions.
--
-- pdxparse writes {{EventLink|<file>|<id>|<text>}} and
-- {{DecisionLink|<file>|<id>|<text>}}, where <file> is the name of the game
-- file the event or decision is written in, lower case here, without its
-- extension. This module says which page each file's contents are listed on,
-- so a new expansion is a matter of adding its files here.
--
-- An entry names the page. Where a file's contents are spread over several
-- pages, `parts` picks one by the id: a part with `upto` takes the ids whose
-- number is no higher, a part with `namespaces` (lower case) takes the ids in
-- those namespaces, a part with neither takes what is left, and with no such
-- part the entry's own page does.
--
-- DRAFT. A page marked "new" was not on the wiki on 2026-12-04; it is named the
-- way the pages beside it are.
--
-------------------------------------------------------------------------------

local cfg = {}

cfg.events = {
    -- Countries. The first file a country got is on "<Adjective> events"; a later one adds the short name of the expansion it came with.
    ['goe_afghanistan'] = { page = 'Afghan events' },
    ['usa'] = { page = 'American events' },
    ['mtg_usa'] = { page = 'American events MtG' },
    ['toa_argentina'] = { page = 'Argentinean events' },
    ['tfv_australia'] = { page = 'Australian events' },
    ['taog_australia'] = { page = 'Australian events TAoG' },  -- new
    ['wuw_austria'] = { page = 'Austrian events' },  -- new
    ['wuw_belgium'] = { page = 'Belgian events' },  -- new
    ['wuw_congo'] = { page = 'Belgian Congolese events' },  -- new
    ['toa_brazil'] = { page = 'Brazilian events' },
    ['britain'] = { page = 'British events' },
    ['wtt_britain'] = { page = 'British events WtT' },
    ['mtg_britain'] = { page = 'British events MtG' },
    ['tfv_raj'] = { page = 'British Raj events' },
    ['goe_raj'] = { page = 'British Raj events GoE' },  -- new
    ['bulgaria'] = { page = 'Bulgarian events' },
    ['bftb_bulgaria'] = { page = 'Bulgarian events BftB' },
    ['tfv_canada'] = { page = 'Canadian events' },
    ['toa_chile'] = { page = 'Chilean events' },  -- new
    ['china'] = { page = 'Chinese events' },
    ['wtt_china'] = { page = 'Chinese events WtT' },
    ['sea_nat_china'] = { page = 'Chinese events NCNS' },  -- new
    ['wtt_prc'] = { page = 'Communist Chinese events' },  -- new
    ['sea_communist_china'] = { page = 'Communist Chinese events NCNS' },  -- new
    ['dod_czechoslovakia'] = { page = 'Czechoslovakian events' },
    ['mun_czechoslovakia'] = { page = 'Czechoslovakian events PfOT' },
    ['aat_denmark'] = { page = 'Danish events' },  -- new
    ['taog_indonesia'] = { page = 'Dutch East Indies events' },  -- new
    ['nsb_estonia'] = { page = 'Estonian events' },
    ['ethiopia'] = { page = 'Ethiopian events' },
    ['bba_ethiopia'] = { page = 'Ethiopian events BBA' },  -- new
    ['finland'] = { page = 'Finnish events' },
    ['aat_finland'] = { page = 'Finnish events AAT' },
    ['france'] = { page = 'French events' },
    ['lar_france'] = { page = 'French events LaR' },
    ['germany'] = { page = 'German events' },
    ['wtt_germany'] = { page = 'German events WtT' },
    ['mtg_germany'] = { page = 'German events MtG' },
    ['wuw_germany'] = { page = 'German events GD' },
    ['greece'] = { page = 'Greek events' },
    ['bftb_greece'] = { page = 'Greek events BftB' },  -- new
    ['hungary'] = { page = 'Hungarian events' },
    -- Is this distinction really necessary? Why?
    ['dod_hungary'] = { page = 'Hungarian events DoD 1', parts = {
        { upto = 100, page = 'Hungarian events DoD 1' },
        { page = 'Hungarian events DoD 2' },
    } },
    ['wuw_hungary'] = { page = 'Hungarian events GD' },  -- new
    ['aat_iceland'] = { page = 'Icelandic events AAT' },
    ['goe_persia'] = { page = 'Iranian events' },  -- new
    ['goe_iraq'] = { page = 'Iraqi events' },  -- new
    ['italy'] = { page = 'Italian events' },
    ['bba_italy'] = { page = 'Italian events BBA' },
    ['japan'] = { page = 'Japanese events' },
    ['wtt_japan'] = { page = 'Japanese events WtT' },
    ['sea_japan'] = { page = 'Japanese events NCNS' },  -- new
    ['nsb_latvia'] = { page = 'Latvian events' },  -- new
    ['nsb_lithuania'] = { page = 'Lithuanian events' },
    ['wtt_manchukou'] = { page = 'Manchukou events' },
    ['tsr_manchukuo'] = { page = 'Manchukou events NCNS' },  -- new
    ['mexico'] = { page = 'Mexican events' },
    ['mtg_netherlands'] = { page = 'Netherlands events' },
    ['tfv_new_zealand'] = { page = 'New Zealand events' },
    ['aat_norway'] = { page = 'Norwegian events' },  -- new
    ['sea_philippines'] = { page = 'Philippine events' },  -- new
    ['poland'] = { page = 'Polish events' },
    ['nsb_poland'] = { page = 'Polish events NSB' },
    ['lar_portugal'] = { page = 'Portuguese events' },
    ['romania'] = { page = 'Romanian events' },
    ['dod_romania'] = { page = 'Romanian events DoD' },
    ['ttbe_romania'] = { page = 'Romanian events TTBE' },  -- new
    ['taog_siam'] = { page = 'Siamese events' },  -- new
    ['mun_slovakia'] = { page = 'Slovak events' },  -- new
    ['tfv_south_africa'] = { page = 'South African events' },
    ['sovietunion'] = { page = 'Soviet events' },
    ['wtt_soviet'] = { page = 'Soviet events WtT' },
    -- Same as above, I don't know why this distinction was made and having to even support it requires this kind of custom case.
    ['nsb_soviet'] = { page = 'Soviet events NSB', parts = {
        { page = 'Soviet events NSB 2', namespaces = {
            nsb_soviet_civil_war_common = true,
            nsb_soviet_communist_civil_war = true,
            nsb_soviet_fascist_civil_war = true,
            nsb_soviet_fascist_tsarist = true,
            nsb_soviet_for_the_common_good = true,
            nsb_soviet_nationalist = true,
            nsb_soviet_permanent_revolution = true,
        } },
    } },
    ['spain'] = { page = 'Spanish events' },
    ['lar_spain'] = { page = 'Spanish events LaR' },
    ['aat_sweden'] = { page = 'Swedish events' },  -- new
    ['bba_switzerland'] = { page = 'Swiss events' },
    ['turkey'] = { page = 'Turkish events' },
    ['bftb_turkey'] = { page = 'Turkish events BftB' }, -- new
    ['dod_yugoslavia'] = { page = 'Yugoslavian events DoD' },
    ['yugoslavia'] = { page = 'Yugoslavian events' },
    -- News. Currently only goes up to 4 but I added support for more just in case.
    ['newsevents'] = { page = 'News events 6', parts = {
        { upto = 100, page = 'News events 1' },
        { upto = 200, page = 'News events 2' },
        { upto = 300, page = 'News events 3' },
        { upto = 400, page = 'News events 4' },
        { upto = 500, page = 'News events 5' },
    } },
    ['dod_newsevents'] = { page = 'News events DoD' },
    ['wtt_newsevents'] = { page = 'News events WtT' },
    ['mtg_newsevents'] = { page = 'News events MtG' },
    ['lar_newsevents'] = { page = 'News events LaR' },
    ['bftb_newsevents'] = { page = 'News events BftB' },
    ['nsb_newsevents'] = { page = 'News events NSB' },  -- new
    ['bba_newsevents'] = { page = 'News events BBA' },  -- new
    ['aat_newsevents'] = { page = 'News events AAT' },  -- new
    ['taog_newsevents'] = { page = 'News events TAoG' },  -- new
    -- Shared by a group of countries.
    ['abda_events'] = { page = 'ABDA events' },  -- new
    ['bba_africanunion_events'] = { page = 'African union events' },
    ['baltic'] = { page = 'Baltic events' },
    ['nsb_baltic'] = { page = 'Baltic events NSB' },
    ['sea_warlords'] = { page = 'Chinese warlord events' },  -- new
    ['wtt_china_political_power_struggle'] = { page = 'Chinese political power struggle events' },
    ['paraguay'] = { page = 'Guay events' },
    ['toa_guay'] = { page = 'Guay events' },
    ['bba_italoethiopianwar'] = { page = 'Italo-Ethiopian War events' },  -- new
    ['treaty_orgs'] = { page = 'NATO events' },
    ['aat_nordic'] = { page = 'Nordic events' },
    -- One mechanic each.
    ['acepilots'] = { page = 'Ace pilots events' },
    ['lar_agent_events'] = { page = 'Agent events' },
    ['wtt_border_conflict_events'] = { page = 'Border conflict events' },
    ['decisions_events'] = { page = 'Decision events' },
    ['electionevents'] = { page = 'Election events' },
    ['lar_espionage_operations'] = { page = 'Espionage operation events' },
    ['mtg_generic'] = { page = 'Exiled government events' },
    ['stability_events'] = { page = 'Low Stability events' },
    ['mtg_naval_treaty_events'] = { page = 'Naval treaty events' },
    ['nukeevents'] = { page = 'Nuke events' },
    ['lar_occupation'] = { page = 'Occupation events' },
    ['politicalevents'] = { page = 'Political events' },
    ['ss_recruitment_event'] = { page = 'SS recruitment events' },
    ['warjustification'] = { page = 'War justification events' },
    -- Single events the wiki keeps together. Possibly review this because these don't make much sense at all.
    ['capitulationevents'] = { page = 'General events' },
    ['lowcountries'] = { page = 'General events' },
    ['wtt_denmark'] = { page = 'General events' },
    -- Any country's.
    ['generic'] = { page = 'Generic events' },
    ['aat_generic_events'] = { page = 'Generic events AAT' },
    ['goe_generic_events'] = { page = 'Generic events GoE' },  -- new
    ['got_generic_events'] = { page = 'Generic events GD' }, -- new
    ['sea_generic_events'] = { page = 'Generic events NCNS' },  -- new
    ['special_project_events'] = { page = 'Generic events GD' }, -- new
    ['toa_generic_events'] = { page = 'Generic events ToA' },  -- new
    -- Test and debug files
    ['debug_events'] = { page = 'Generic events' },
    ['lar_testevents'] = { page = 'Generic events' },
    ['testevents'] = { page = 'Generic events' },
}

cfg.decisions = {
    -- Countries: all of one country's decisions are on "<Adjective> decisions", thankfully, unlike Events.
    ['afg'] = { page = 'Afghan decisions' },  -- new
    ['arg'] = { page = 'Argentinean decisions' },  -- new
    ['ast'] = { page = 'Australian decisions' },  -- new
    ['aus'] = { page = 'Austrian decisions' },  -- new
    ['bel'] = { page = 'Belgian decisions' },  -- new
    ['bol'] = { page = 'Bolivian decisions' },
    ['bra'] = { page = 'Brazilian decisions' },  -- new
    ['bul'] = { page = 'Bulgarian decisions' },  -- new
    ['chl'] = { page = 'Chilean decisions' },
    ['cog'] = { page = 'Belgian Congolese decisions' },  -- new
    ['cze'] = { page = 'Czechoslovakian decisions' },
    ['den'] = { page = 'Danish decisions' },  -- new
    ['eng'] = { page = 'British decisions' },  -- new
    ['est'] = { page = 'Estonian decisions' },  -- new
    ['eth'] = { page = 'Ethiopian decisions' },  -- new
    ['fin'] = { page = 'Finnish decisions' },  -- new
    ['fra'] = { page = 'French decisions' },  -- new
    ['ger'] = { page = 'German decisions' },
    ['gre'] = { page = 'Greek decisions' },  -- new
    ['hol'] = { page = 'Netherlands decisions' },  -- new
    ['hun'] = { page = 'Hungarian decisions' },  -- new
    ['ice'] = { page = 'Icelandic decisions' },  -- new
    ['ins'] = { page = 'Dutch East Indies decisions' },  -- new
    ['irq'] = { page = 'Iraqi decisions' },
    ['ita'] = { page = 'Italian decisions' },
    ['jap'] = { page = 'Japanese decisions' },  -- new
    ['kor'] = { page = 'Korean decisions' },  -- new
    ['lat'] = { page = 'Latvian decisions' },  -- new
    ['lit'] = { page = 'Lithuanian decisions' },  -- new
    ['mal'] = { page = 'Malayan decisions' },  -- new
    ['men'] = { page = 'Mengkukuo decisions' },  -- new
    ['mex'] = { page = 'Mexican decisions' },  -- new
    ['mon'] = { page = 'Mongolian decisions' },  -- new
    ['nor'] = { page = 'Norwegian decisions' },  -- new
    ['nzl'] = { page = 'New Zealand decisions' },  -- new
    ['oma'] = { page = 'Omani decisions' },
    ['per'] = { page = 'Iranian decisions' },  -- new
    ['phi'] = { page = 'Philippine decisions' },  -- new
    ['pol'] = { page = 'Polish decisions' },  -- new
    ['por'] = { page = 'Portuguese decisions' },  -- new
    ['prc'] = { page = 'Communist Chinese decisions' },  -- new
    ['pru'] = { page = 'Peruvian decisions' },
    ['psr'] = { page = 'Second Philippine Republic decisions' },  -- new
    ['raj'] = { page = 'British Raj decisions' },  -- new
    ['rkh'] = { page = 'Böhmen-Mähren decisions' },
    ['rng'] = { page = 'Reorganized National Government decisions' },  -- new
    ['rom'] = { page = 'Romanian decisions' },  -- new
    ['saf'] = { page = 'South African decisions' },  -- new
    ['sau'] = { page = 'Saudi Arabian decisions' },  -- new
    ['sia'] = { page = 'Siamese decisions' },  -- new
    ['slo'] = { page = 'Slovak decisions' },  -- new
    ['sov'] = { page = 'Soviet decisions' },
    ['spr'] = { page = 'Spanish decisions' },  -- new
    ['swe'] = { page = 'Swedish decisions' },  -- new
    ['swi'] = { page = 'Swiss decisions' },  -- new
    ['tib'] = { page = 'Tibetan decisions' },  -- new
    ['tur'] = { page = 'Turkish decisions' },
    ['usa'] = { page = 'American decisions' },  -- new
    ['ven'] = { page = 'Venezuelan decisions' },
    ['wls'] = { page = 'Welsh decisions' },
    ['yug'] = { page = 'Yugoslavian decisions' },
    -- A country's decisions under another file name.
    ['anti_japan_infiltration'] = { page = 'Communist Chinese decisions' },  -- new
    ['chi_decisions'] = { page = 'Chinese decisions' },  -- new
    ['chi_warlord_decisions'] = { page = 'Chinese Warlord decisions' },  -- new
    ['dod_hungary'] = { page = 'Hungarian decisions' },  -- new
    ['man_decisions'] = { page = 'Manchukou decisions' },  -- new
    ['raj_goe'] = { page = 'British Raj decisions' },  -- new
    ['ss'] = { page = 'German decisions' }, -- maybe better as SS Recruitment decisions to match the events?
    -- Shared by a group of countries.
    ['african_union_decisions'] = { page = 'African union decisions' },  -- new
    ['baltic'] = { page = 'Baltic decisions' },  -- new
    ['wtt_politcal_power_struggle_decisions'] = { page = 'Chinese political power struggle decisions' },  -- new
    ['guay_decisions'] = { page = 'Guay decisions' },  -- new
    ['nato'] = { page = 'NATO decisions' },  -- new
    ['nordic'] = { page = 'Nordic decisions' },  -- new
    ['toa_shared_decisions'] = { page = 'Trial of Allegiance shared decisions' },
    -- One mechanic each.
    ['wtt_border_conflicts'] = { page = 'Border conflict decisions' },  -- new
    ['mtg_congress'] = { page = 'Congress decisions' }, -- I hate this separation and think we should condense to American decisions here
    ['_exiled_governments_decisions'] = { page = 'Exiled government decisions' },
    ['foreign_influence'] = { page = 'Foreign influence decisions' },
    ['formable_nation_decisions'] = { page = 'Formable nation decisions' },  -- new
    ['toa_formable_nation_decisions'] = { page = 'Formable nation decisions' },  -- new
    ['mtg_naval_treaty'] = { page = 'Naval treaty decisions' },  -- new
    ['political_decisions'] = { page = 'Political decisions' },
    ['resource_prospecting'] = { page = 'Resource prospecting decisions' },
    -- Any country's.
    ['_generic_decisions'] = { page = 'Generic decisions' },
    ['aat_mio_decisions'] = { page = 'Generic decisions' }, -- This could be AAT but maybe best joined up because there are less Generic decisions
    ['lar_agent_recruitment_decisions'] = { page = 'Generic decisions' }, -- Same as above except LAR
    ['stability_war_support'] = { page = 'Generic decisions' },
    -- Debug file
    ['_debug_decisions'] = { page = 'Generic decisions' },
}

return cfg
