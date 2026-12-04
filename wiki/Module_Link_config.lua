-------------------------------------------------------------------------------
--
-- Routing for links to the pages that list events and decisions.
--
-- pdxparse writes {{EventLink|<file>|<id>|<text>}} and
-- {{DecisionLink|<file>|<id>|<text>}}, where <file> is the name of the game
-- file the event or decision is written in, without its extension. This
-- module says which page each file's contents are listed on, so a new
-- expansion is a matter of adding its files here.
--
-- An entry is one of:
--   { tag = 'jap' }                   the country's page: "Japanese events"
--   { tag = 'jap', base_game = true } its older page: "Japanese events (base game)"
--   { shared = 'generic' }            a page named in cfg.shared
--   { page = 'Nuke events' }          a page named outright
--
-- DRAFT. A page marked "new" below does not exist on the wiki yet; the others
-- named outright were there on 2026-12-03.
--
-------------------------------------------------------------------------------

local cfg = {}

-- What a country's pages are named for.
cfg.adjectives = {
    afg = 'Afghan',
    arg = 'Argentinean',
    ast = 'Australian',
    aus = 'Austrian',
    bel = 'Belgian',
    bol = 'Bolivian',
    bra = 'Brazilian',
    bul = 'Bulgarian',
    can = 'Canadian',
    chi = 'Chinese',
    chl = 'Chilean',
    cog = 'Belgian Congolese',
    cze = 'Czechoslovakian',
    den = 'Danish',
    eng = 'British',
    est = 'Estonian',
    eth = 'Ethiopian',
    fin = 'Finnish',
    fra = 'French',
    fre = 'Free French',
    ger = 'German',
    gre = 'Greek',
    hol = 'Dutch',
    hun = 'Hungarian',
    ice = 'Icelandic',
    ins = 'Dutch East Indies',
    irq = 'Iraqi',
    ita = 'Italian',
    jap = 'Japanese',
    kor = 'Korean',
    lat = 'Latvian',
    lit = 'Lithuanian',
    mal = 'Malayan',
    man = 'Manchu',
    men = 'Mengkukuo',
    mex = 'Mexican',
    mon = 'Mongolian',
    nor = 'Norwegian',
    nzl = 'New Zealand',
    oma = 'Omani',
    par = 'Paraguayan',
    per = 'Iranian',
    phi = 'Philippine',
    pol = 'Polish',
    por = 'Portuguese',
    prc = 'Communist Chinese',
    pru = 'Peruvian',
    psr = 'Second Philippine Republic',
    raj = 'British Raj',
    rkh = 'Böhmen-Mähren',
    rng = 'Reorganized National Government',
    rom = 'Romanian',
    saf = 'South African',
    sau = 'Saudi Arabian',
    sia = 'Siamese',
    slo = 'Slovak',
    sov = 'Soviet',
    spa = 'Nationalist Spanish',
    spr = 'Republican Spanish',
    swe = 'Swedish',
    swi = 'Swiss',
    tib = 'Tibetan',
    tur = 'Turkish',
    urg = 'Uruguayan',
    usa = 'American',
    ven = 'Venezuelan',
    vic = 'Vichy French',
    wls = 'Welsh',
    yug = 'Yugoslavian',
}

-- Pages that belong to no one country.
cfg.shared = {
    baltic = 'Baltic',
    generic = 'Generic',
    news = 'News',
}

-- Event files. `tag` picks the adjective; `base_game = true` marks every file
-- of a country but its newest, which share the page that ends in
-- " (base game)".
cfg.events = {
    ['aat_denmark'] = { tag = 'den' },
    ['aat_finland'] = { tag = 'fin' },
    ['aat_iceland'] = { tag = 'ice' },
    ['aat_newsevents'] = { shared = 'news' },
    ['aat_norway'] = { tag = 'nor' },
    ['aat_sweden'] = { tag = 'swe' },
    ['bba_ethiopia'] = { tag = 'eth' },
    ['bba_italy'] = { tag = 'ita' },
    ['bba_newsevents'] = { shared = 'news' },
    ['bba_switzerland'] = { tag = 'swi' },
    ['bftb_bulgaria'] = { tag = 'bul' },
    ['bftb_greece'] = { tag = 'gre' },
    ['bftb_newsevents'] = { shared = 'news' },
    ['bftb_turkey'] = { tag = 'tur' },
    ['britain'] = { tag = 'eng', base_game = true },
    ['bulgaria'] = { tag = 'bul', base_game = true },
    ['china'] = { tag = 'chi', base_game = true },
    ['dod_czechoslovakia'] = { tag = 'cze', base_game = true },
    ['dod_hungary'] = { tag = 'hun', base_game = true },
    ['dod_newsevents'] = { shared = 'news' },
    ['dod_romania'] = { tag = 'rom', base_game = true },
    ['dod_yugoslavia'] = { tag = 'yug' },
    ['ethiopia'] = { tag = 'eth', base_game = true },
    ['finland'] = { tag = 'fin', base_game = true },
    ['france'] = { tag = 'fra', base_game = true },
    ['goe_afghanistan'] = { tag = 'afg' },
    ['goe_iraq'] = { tag = 'irq' },
    ['goe_persia'] = { tag = 'per' },
    ['goe_raj'] = { tag = 'raj' },
    ['germany'] = { tag = 'ger', base_game = true },
    ['greece'] = { tag = 'gre', base_game = true },
    ['hungary'] = { tag = 'hun', base_game = true },
    ['italy'] = { tag = 'ita', base_game = true },
    ['japan'] = { tag = 'jap', base_game = true },
    ['lar_newsevents'] = { shared = 'news' },
    ['lar_spain'] = { tag = 'spr' },
    ['lar_france'] = { tag = 'fra' },
    ['lar_portugal'] = { tag = 'por' },
    ['mtg_britain'] = { tag = 'eng' },
    ['mtg_germany'] = { tag = 'ger', base_game = true },
    ['mtg_netherlands'] = { tag = 'hol' },
    ['mtg_newsevents'] = { shared = 'news' },
    ['mtg_usa'] = { tag = 'usa' },
    ['mun_czechoslovakia'] = { tag = 'cze' },
    ['mexico'] = { tag = 'mex' },
    ['nsb_estonia'] = { tag = 'est' },
    ['nsb_latvia'] = { tag = 'lat' },
    ['nsb_lithuania'] = { tag = 'lit' },
    ['nsb_newsevents'] = { shared = 'news' },
    ['nsb_poland'] = { tag = 'pol' },
    ['nsb_soviet'] = { tag = 'sov' },
    ['newsevents'] = { shared = 'news' },
    ['paraguay'] = { tag = 'par' },
    ['poland'] = { tag = 'pol', base_game = true },
    ['romania'] = { tag = 'rom', base_game = true },
    ['sea_communist_china'] = { tag = 'prc' },
    ['sea_japan'] = { tag = 'jap' },
    ['sea_nat_china'] = { tag = 'chi' },
    ['sea_philippines'] = { tag = 'phi' },
    ['sovietunion'] = { tag = 'sov', base_game = true },
    ['spain'] = { tag = 'spr', base_game = true },
    ['taog_australia'] = { tag = 'ast' },
    ['taog_indonesia'] = { tag = 'ins' },
    ['taog_newsevents'] = { shared = 'news' },
    ['taog_siam'] = { tag = 'sia' },
    ['tfv_australia'] = { tag = 'ast', base_game = true },
    ['tfv_canada'] = { tag = 'can' },
    ['tfv_new_zealand'] = { tag = 'nzl' },
    ['tfv_raj'] = { tag = 'raj', base_game = true },
    ['tfv_south_africa'] = { tag = 'saf' },
    ['toa_argentina'] = { tag = 'arg' },
    ['toa_brazil'] = { tag = 'bra' },
    ['toa_chile'] = { tag = 'chl' },
    ['ttbe_romania'] = { tag = 'rom' },
    ['turkey'] = { tag = 'tur' },  -- one event, kept with the rest
    ['usa'] = { tag = 'usa', base_game = true },
    ['wtt_britain'] = { tag = 'eng', base_game = true },
    ['wtt_china'] = { tag = 'chi', base_game = true },
    ['wtt_germany'] = { tag = 'ger', base_game = true },
    ['wtt_japan'] = { tag = 'jap', base_game = true },
    ['wtt_newsevents'] = { shared = 'news' },
    ['wtt_soviet'] = { tag = 'sov', base_game = true },
    ['wuw_austria'] = { tag = 'aus' },
    ['wuw_belgium'] = { tag = 'bel' },
    ['wuw_congo'] = { tag = 'cog' },
    ['wuw_germany'] = { tag = 'ger' },
    ['wuw_hungary'] = { tag = 'hun' },
    ['yugoslavia'] = { tag = 'yug', base_game = true },
    -- Countries the first pass missed.
    ['mun_slovakia'] = { tag = 'slo' },  -- new
    ['tsr_manchukuo'] = { tag = 'man' },
    ['wtt_manchukou'] = { tag = 'man', base_game = true },
    ['wtt_prc'] = { tag = 'prc', base_game = true },
    -- Shared by a group of countries.
    ['aat_nordic'] = { page = 'Nordic events' },
    ['abda_events'] = { page = 'ABDA events' },  -- new
    ['bba_africanunion_events'] = { page = 'African union events' },
    ['bba_italoethiopianwar'] = { page = 'Italo-Ethiopian War events' },  -- new
    ['baltic'] = { shared = 'baltic', base_game = true },
    ['nsb_baltic'] = { shared = 'baltic' },
    ['sea_warlords'] = { page = 'Chinese warlord events' },  -- new
    ['toa_guay'] = { page = 'Guay events' },
    ['toa_generic_events'] = { page = 'South American events' },  -- new
    ['treaty_orgs'] = { page = 'NATO events' },
    ['wtt_china_political_power_struggle'] = { page = 'Chinese political power struggle events' },
    -- One mechanic each.
    ['aat_generic_events'] = { page = 'Generic events AAT' },
    ['acepilots'] = { page = 'Ace pilots events' },
    ['decisions_events'] = { page = 'Decision events' },
    ['electionevents'] = { page = 'Election events' },
    ['lar_agent_events'] = { page = 'Agent events' },
    ['lar_espionage_operations'] = { page = 'Espionage operation events' },
    ['lar_occupation'] = { page = 'Occupation events' },
    ['mtg_generic'] = { page = 'Exiled government events' },
    ['mtg_naval_treaty_events'] = { page = 'Naval treaty events' },
    ['nukeevents'] = { page = 'Nuke events' },
    ['politicalevents'] = { page = 'Political events' },
    ['ss_recruitment_event'] = { page = 'SS recruitment events' },
    ['stability_events'] = { page = 'Low Stability events' },
    ['warjustification'] = { page = 'War justification events' },
    ['wtt_border_conflict_events'] = { page = 'Border conflict events' },
    -- Single events the wiki keeps together.
    ['capitulationevents'] = { page = 'General events' },
    ['lowcountries'] = { page = 'General events' },
    ['wtt_denmark'] = { page = 'General events' },
    -- Everything else that any country can get.
    ['generic'] = { shared = 'generic' },
    ['goe_generic_events'] = { shared = 'generic' },
    ['got_generic_events'] = { shared = 'generic' },
    ['sea_generic_events'] = { shared = 'generic' },
    ['special_project_events'] = { shared = 'generic' },
    -- Test and debug files, which no page lists.
    ['debug_events'] = { shared = 'generic' },
    ['lar_testevents'] = { shared = 'generic' },
    ['testevents'] = { shared = 'generic' },
}

-- Decision files. A country's decisions are all listed on one page, whatever
-- expansion they came with.
cfg.decisions = {
    ['afg'] = { tag = 'afg' },
    ['arg'] = { tag = 'arg' },
    ['ast'] = { tag = 'ast' },
    ['aus'] = { tag = 'aus' },
    ['bel'] = { tag = 'bel' },
    ['bra'] = { tag = 'bra' },
    ['bul'] = { tag = 'bul' },
    ['chi_decisions'] = { tag = 'chi' },
    ['chi_warlord_decisions'] = { tag = 'chi' },
    ['chl'] = { tag = 'chl' },
    ['cog'] = { tag = 'cog' },
    ['cze'] = { tag = 'cze' },
    ['den'] = { tag = 'den' },
    ['eng'] = { tag = 'eng' },
    ['est'] = { tag = 'est' },
    ['eth'] = { tag = 'eth' },
    ['fin'] = { tag = 'fin' },
    ['fra'] = { tag = 'fra' },
    ['ger'] = { tag = 'ger' },
    ['gre'] = { tag = 'gre' },
    ['hol'] = { tag = 'hol' },
    ['hun'] = { tag = 'hun' },
    ['ice'] = { tag = 'ice' },
    ['ins'] = { tag = 'ins' },
    ['irq'] = { tag = 'irq' },
    ['ita'] = { tag = 'ita' },
    ['jap'] = { tag = 'jap' },
    ['lat'] = { tag = 'lat' },
    ['lit'] = { tag = 'lit' },
    ['man_decisions'] = { tag = 'man' },
    ['mex'] = { tag = 'mex' },
    ['nor'] = { tag = 'nor' },
    ['nzl'] = { tag = 'nzl' },
    ['per'] = { tag = 'per' },
    ['phi'] = { tag = 'phi' },
    ['pol'] = { tag = 'pol' },
    ['por'] = { tag = 'por' },
    ['prc'] = { tag = 'prc' },
    ['raj'] = { tag = 'raj' },
    ['raj_goe'] = { tag = 'raj' },
    ['rom'] = { tag = 'rom' },
    ['saf'] = { tag = 'saf' },
    ['sia'] = { tag = 'sia' },
    ['sov'] = { tag = 'sov' },
    ['spr'] = { tag = 'spr' },
    ['swe'] = { tag = 'swe' },
    ['swi'] = { tag = 'swi' },
    ['tur'] = { tag = 'tur' },
    ['usa'] = { tag = 'usa' },
    ['yug'] = { tag = 'yug' },
    -- Countries the first pass missed. One country's decisions stay on its page
    -- whatever the file is called.
    ['anti_japan_infiltration'] = { tag = 'prc' },
    ['bol'] = { tag = 'bol' },
    ['dod_hungary'] = { tag = 'hun' },
    ['kor'] = { tag = 'kor' },  -- new
    ['mal'] = { tag = 'mal' },  -- new
    ['men'] = { tag = 'men' },  -- new
    ['mon'] = { tag = 'mon' },  -- new
    ['mtg_congress'] = { tag = 'usa' },
    ['oma'] = { tag = 'oma' },
    ['pru'] = { tag = 'pru' },
    ['psr'] = { tag = 'psr' },  -- new
    ['rkh'] = { tag = 'rkh' },
    ['rng'] = { tag = 'rng' },  -- new
    ['sau'] = { tag = 'sau' },  -- new
    ['slo'] = { tag = 'slo' },  -- new
    ['ss'] = { tag = 'ger' },
    ['tib'] = { tag = 'tib' },  -- new
    ['ven'] = { tag = 'ven' },
    ['wls'] = { tag = 'wls' },
    -- Shared by a group of countries.
    ['african_union_decisions'] = { page = 'African union decisions' },  -- new
    ['baltic'] = { page = 'Baltic decisions' },  -- new
    ['guay_decisions'] = { page = 'Guay decisions' },  -- new
    ['nato'] = { page = 'NATO decisions' },  -- new
    ['nordic'] = { page = 'Nordic decisions' },  -- new
    ['toa_shared_decisions'] = { page = 'Trial of Allegiance shared decisions' },
    ['wtt_politcal_power_struggle_decisions'] = { page = 'Chinese political power struggle decisions' },  -- new
    -- One mechanic each.
    ['_exiled_governments_decisions'] = { page = 'Exiled government decisions' },
    ['foreign_influence'] = { page = 'Foreign influence decisions' },
    ['formable_nation_decisions'] = { page = 'Formable nation decisions' },  -- new
    ['toa_formable_nation_decisions'] = { page = 'Formable nation decisions' },  -- new
    ['mtg_naval_treaty'] = { page = 'Naval treaty decisions' },  -- new
    ['political_decisions'] = { page = 'Political decisions' },
    ['resource_prospecting'] = { page = 'Resource prospecting decisions' },
    ['wtt_border_conflicts'] = { page = 'Border conflict decisions' },  -- new
    -- Everything else that any country can take.
    ['_generic_decisions'] = { shared = 'generic' },
    ['aat_mio_decisions'] = { shared = 'generic' },
    ['lar_agent_recruitment_decisions'] = { shared = 'generic' },
    ['stability_war_support'] = { shared = 'generic' },
    -- The debug file, which no page lists.
    ['_debug_decisions'] = { shared = 'generic' },
}

return cfg
