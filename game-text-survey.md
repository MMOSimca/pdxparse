# Game text table survey, 2026-12-06

State of `src/HOI4/GameTextTable.hs` at commit c7d16cd: 440 statements tabled, 352 handlers in `HOI4.Common` still outside the table. 112 tabled statements carry wording of ours (99 wholly ours, 13 ours beside game keys).

How candidate keys were looked for: a search of every `localisation/english` key by words from the statement's name, limited to keys that look like trigger or effect wording. Every key listed in Part 1 is also present as a string in `hoi4.exe`; the keys in Part 2 were not checked against it. **None was checked in the running game**, so which statement the engine uses a key for is a guess from its name and text.

---

## Part 1. Wording of ours in the table

### 1a. No key found: the list to hunt

**Hunted again on 2026-12-06**, against 1.20.1 (every file under `localisation/english`, 131,811 keys, and the strings in `hoi4.exe`).

How the exe was read: a statement's name sits in a pool of names, nowhere near its keys, so the name's neighbours say nothing. The keys sit in a separate block, one cluster per trigger or effect class, each opening with a vtable fragment and holding that class's own literals: its error strings first, then its keys, the negated one first. The script documentation strings run in mostly the same order as the classes, which tells whose class is whose. Literals are pooled, so a key two classes use shows up only in the first, and a class with no strings of its own may be using the class before it's keys. A key in a class whose error strings name the statement is strong evidence; a key in the class the documentation order gives the statement is good; a sibling class with no strings, whose neighbour's key fits, is a guess.

**Switched:**

| Statement | Key | Evidence |
|---|---|---|
| `set_faction_military_unlocked` | `FACTION_ACCESS_TAB_UNLOCK` / `FACTION_ACCESS_TAB_LOCK`, with `FACTION_ACCESS_TAB_MILITARY` in `$NAME$` | its class holds only the tab's name, the lock keys being pooled into `set_faction_research_unlocked`'s class just before; documentation order matches one to one |
| `set_faction_research_unlocked` (new to the table) | the same, with `FACTION_ACCESS_TAB_REASEARCH` | as above |
| `has_faction_research_unlocked`, `has_faction_military_unlocked` (new to the table) | `TRIGGER_HAS_FACTION_TAB_UNLOCKED` / `TRIGGER_HAS_NOT_FACTION_TAB_UNLOCKED`, with the tab in `$TAB$` | the only keys of their class |
| `is_lend_leasing` | `TRIGGER_IS_LEND_LEASING` / `TRIGGER_IS_NOT_LEND_LEASING`, which have no text in any language (`Unworded`; our words stay) | its own class, between `is_ai`'s and `is_puppet`'s |
| `is_debug` | none: the game writes "Game is in debug mode" / "Game is not in debug mode", in English, from the exe | the only hard-coded pair of its kind in the trigger block; our words are now the game's |
| `leave_faction` | `EFFECT_REMOVE_FROM_FACTION` "$COUNTRY$ leaves faction.", without the name where the country is not known | its class is empty, just after `remove_from_faction`'s, which holds this key (a guess, but the only fit) |
| `create_faction_from_template` with a `name` | `EFFECT_CREATE_FACTION` "Create Faction: $NAME$." | its class holds only "Failed to find faction template", just after `create_faction`'s (a guess). With no name the line stays ours, since the faction's name is then the template's |
| `casualties_k` | `CASUALTIES_GREATER_THEN` / `CASUALTIES_LESS_THEN`, with "thousand" put in | one of two empty classes just after `casualties`'s (a guess) |

**A key exists, and ours stays:**

| Statement | Key | Why ours stays |
|---|---|---|
| `is_locked` | `EFFECT_DISABLE_TEMPLATE_EDITTING` / `EFFECT_ENABLE_TEMPLATE_EDITTING` (strong) | it is a field of `set_division_template_lock`, not a statement; that handler's message is already these keys' words by hand. Switching it belongs with `set_division_template_lock` (2d). `set_division_templates_lock` has `EFFECT_DISABLE_ALL_TEMPLATE_EDITING` / `EFFECT_ENABLE_ALL_TEMPLATE_EDITING` |
| `has_advisor_role` | `TRIGGER_HAS_CHARACTER_SLOT` / `TRIGGER_HAS_NOT_CHARACTER_SLOT` (strong; `is_character_slot` is its alias, and the string `has_character_slot` is not in the exe) | the line names the character, as `is_character_slot`'s does: belongs with 1c's "names a character" group |
| `force_enable_resistance` | `EFFECT_FORCE_ADD_RESISTANCE` "Adds resistance to $STATE$", `_CLEAR` "Removes resistance from $STATE$" (medium); `force_disable_resistance` is an empty sibling class (weak) | the game's line leaves out the occupier, which is what the statement turns on |
| `retire_ideology_leader`, `kill_ideology_leader` | perhaps `EFFECT_RETIRE_COUNTRY_LEADER` / `EFFECT_KILL_COUNTRY_LEADER` (weak; their classes could not be placed) | too weak to switch, and those keys name the leader |

**Nothing to find:** `captured_by` is no statement of the game's: it is only a field of `capture_operative` and `free_random_operative`, and the "captured_by effect" errors beside `EFFECT_CAPTURE_GENERAL` are `capture_by`'s, which the table already writes with that key. The game's own documentation says `set_country_leader_name` writes no tooltip. No key, and no class strings of their own beyond errors: `is_dynamic_country`, `is_tutorial`, `is_historical_focus_on` (the last two are two empty classes after `days_since_capitulated`'s), `has_cosmetic_tag`, `drop_cosmetic_tag`, `has_scientist_level`, `copy_tag` (a field of `create_dynamic_country`, which has no key either), `reserve_dynamic_country`, `random_select_amount`, `set_occupation_law` and `set_occupation_law_where_available` (errors only), `transfer_ship`, `teleport_railway_guns_to_deploy_province`.

Single forms: no "exactly" key for `has_army_manpower`, `divisions_in_state` or `strength_ratio` (their classes hold at-least/at-most or more/less keys only); no key for `has_license` without `from`; none for `remove_wargoal` with `type = all`; `transfer_navy`'s class has an error about exile but only the one key. All stay ours.

Script internals: no key-like string in the exe has VARIABLE, ARRAY, SCORED or ROUND in it, and the only EVENT_TARGET one is `has_event_target`'s. Nothing to find.

Seen on the way, keys the engine names that the English localisation lacks: `TRIGGER_IS_FEMALE` / NOT, `TRIGGER_AVERAGE_UNIT_LEADER_STAT`, `TRIGGER_ATTACK_LEVEL`, `TRIGGER_DEFENSE_LEVEL`, `TRIGGER_PLANNING_LEVEL`, `TRIGGER_LOGISTICS_LEVEL`, `TRIGGER_STATE_STRATEGIC_VALUE`, `TRIGGER_IS_OUTSIDE_INFLUENCE_RANGE`, `TRIGGER_EQ_IDEOLOGY_SUPPORT`, `EFFECT_REMOVE_OPERATIVE_LEADER`, `EFFECT_FREE_OPERATIVE`, `EFFECT_SWAP_IDEAS_MODIFY_AND_CLEAR_DURATION`, `EFFECT_RAID_DAMAGE`, `ADD_UNIT_MEDAL_DIV_EFFECT`.

### 1b. A key turned up that seems to fit, and nothing says why it is not used

**Switched to the game's keys on 2026-12-06**, all but `has_template_majority_unit`, which stays ours: the key went to `division_has_majority_template`, since the game's errors beside it in `hoi4.exe` speak of an army and the key is named like `division_has_battalion_in_template`'s. `set_nationality` keeps our wording where a character is named. Evidence for the others: each key sits in `hoi4.exe` beside its statement's own error strings or its twin key.

| Statement | What we write | Key found |
|---|---|---|
| `add_mines` | Lay N mines in R | `ADD_MINES_EFFECT` "Add $NUM$ mines to $REGION$"; `REMOVE_MINES_EFFECT` "Clear $NUM$ mines from $REGION$" |
| `set_capital` | Change capital to S | `EFFECT_SET_CAPITAL` "Moves capital to $STATE$." |
| `change_tag_from` | Country becomes X | `CHANGE_TAG_EFFECT` "Country changes to $COUNTRY$." |
| `set_border_war` | Starts a border war / Ends the border war | `EFFECT_BORDER_WAR` "starts a border war"; `EFFECT_END_BORDER_WAR` "ends the border war" (our words already, with a capital) |
| `has_subdoctrine_in_track` | Has a sub-doctrine assigned in the X track | `TRACK_HAS_SUBDOCTRINE_TRIGGER` "Has any subdoctrine in track: $NAME$" and `TRACK_HAS_NOT_SUBDOCTRINE_TRIGGER` |
| `has_wargoal_against`, denied, with a type | Does not have a T war goal against X | `TRIGGER_HAS_NOT_WARGOAL_OF_TYPE_AGAINST`; the table's comment says the game has no words for this |
| `destroy_ships` with `count = all` | Destroy all Xs | `EFFECT_DESTROY_SHIPS_ALL` "All", presumably what the game puts in `$COUNT$` |
| `set_nationality` | Set nationality to X | `EFFECT_SET_LEADER_NATIONALITY` "Joins $COUNTRYDEF$" (not sure it is this statement's) |
| `has_template_majority_unit`, `division_has_majority_template` | Has a division template mostly made up of X / The division is mostly made up of X | `TRIGGER_UNIT_HAS_TEMPLATE_MAJORITY` "Template is majority $TYPE$" and its NOT twin; which of the two statements owns it was never settled |

### 1c. A key exists, and ours stands for a reason

No hunting needed. Listed so the reason is on record, since the table mostly gives it only in a comment over a whole group.

**The game's line names the country or state the statement stands in.** **Switched to the game's keys on 2026-12-06.** Where one country or state is known to stand there (`SlotScopeCountry`, `SlotScopeState`) the line is the game's as it is; where it could be any of several, it is the game's line without the name ("Is AI controlled"). `puppet` still says which wars end, after the game's words. A faction template and a cosmetic tag are still named by their script names.

| Statement | Key |
|---|---|
| `is_ai` | `TRIGGER_IS_AI` "$COUNTRY$ is AI controlled." |
| `set_major` | `EFFECT_SET_MAJOR_YES` / `EFFECT_SET_MAJOR_NO` |
| `end_puppet` | `EFFECT_END_PUPPET` "$NAME$ removes puppet from $COUNTRY$." |
| `puppet` | `EFFECT_MAKE_PUPPET` "$TARGET$ becomes a puppet of $COUNTRY$." |
| `remove_ideas_with_trait` | `EFFECT_REMOVE_IDEAS_WITH_TRAIT` "Remove all $TRAIT$ ideas from $COUNTRY$." |
| `add_to_tech_sharing_group`, `remove_from_tech_sharing_group` | `EFFECT_ADD_COUNTRY_TO_TECH_SHARING_GROUP`, `EFFECT_REMOVE_COUNTRY_FROM_TECH_SHARING_GROUP` |
| `has_annex_war_goal` | `TRIGGER_HAVE_ANNEX_WAR_GOAL` / `TRIGGER_NOT_HAVE_ANNEX_WAR_GOAL` |
| `has_border_war_with` | `TRIGGER_HAS_BORDER_WAR_WITH` |
| `is_demilitarized_zone` | `TRIGGER_IS_DEMILITARIZED` / `TRIGGER_IS_NOT_DEMILITARIZED` |
| `is_border_conflict` | `TRIGGER_IS_BORDER_CONFLICT` / `TRIGGER_IS_NOT_BORDER_CONFLICT` |
| `has_faction_template` | `TRIGGER_HAS_FACTION_TEMPLATE` / NOT |
| `set_cosmetic_tag` | `EFFECT_SET_COSMETIC_TAG` |

**The game's line names a character, leader or faction the script does not.** The table's usual answer is the game's key with the name dropped:

| Statement | Key |
|---|---|
| `kill_country_leader`, `retire_country_leader` | `EFFECT_KILL_COUNTRY_LEADER` "$NAME$ dies.", `EFFECT_RETIRE_COUNTRY_LEADER` "$NAME$ retires." |
| `remove_unit_leader_role` | `EFFECT_REMOVE_UNIT_LEADER_ROLE` "$NAME$ stops being a $TYPE$." |
| the six commander-role effects | `EFFECT_CREATE_FM_LEADER` "becomes a Field Marshal", `EFFECT_CREATE_CC_LEADER` "becomes a General", `EFFECT_CREATE_NAVY_LEADER` "becomes an Admiral" |
| `add_nationality` | `EFFECT_ADD_NATIONALITY_TO_OPERATIVE` |
| `harm_operative_leader` | `EFFECT_HARM_OPERATIVE` (also gives days, which script does not) |
| `is_country_leader` | `TRIGGER_IS_COUNTRY_LEADER` |
| `has_country_leader_with_trait` | `TRIGGER_HAS_COUNTRY_LEADER_WITH_TRAIT` |
| `has_country_leader_ideology`, `has_ideology`, `has_ideology_group` | `TRIGGER_LEADER_HAS_IDEOLOGY`, `TRIGGER_HAS_IDEOLOGY`, `TRIGGER_HAS_IDEOLOGY_GROUP` |
| `is_character_slot` | `TRIGGER_HAS_CHARACTER_SLOT` / NOT |
| `is_character` | `TRIGGER_IS_CHARACTER` (opens in lower case) |
| `has_completed_faction_goal` | `TRIGGER_HAS_COMPLETED_FACTION_GOAL` |
| `set_faction_name`, `set_faction_rule`, `add_faction_goal`, `set_faction_manifest` | `EFFECT_SET_FACTION_NAME`, `SET_FACTION_RULE_EFFECT`, `ADD_FACTION_GOAL_EFFECT`, `SET_FACTION_MANIFEST_EFFECT` |
| `add_faction_influence_ratio` | `ADD_FACTION_INFLUENCE_EFFECT` |

**The game's line says less than ours, or something a wiki page cannot show:** `is_leading_army`, `is_political_advisor`, `is_army_chief`, `is_air_chief`, `advisor_can_be_fired`, `is_in_home_area`, `is_island_state`, `is_in_tech_sharing_group`, `has_opinion_modifier`, `has_focus_tree`, `has_event_target`, `become_exiled_in` (no legitimacy), `set_truce` (a date), `set_power_balance` (a trending side), `set_border_war_data` (whose modifier), `start_border_war` (winner and event lines), `add_named_threat`, `add_offsite_building` with a negative level, `is_on_same_continent_as`, `faction_influence_ratio`, `num_of_civilian_factories_available_for_projects`, `has_border_war`.

---

## Part 2. Handlers still outside the table (352)

Numbers in brackets are uses in vanilla script.

### 2a. Not candidates (about 235)

- **Structure, 144:** the 111 compound scopes and 33 ignored statements.
- **Script machinery, about 90:** variables and arrays, the set/clear/modify flag effects, tooltips, the event triggers, modifier blocks (`modifier`, `targeted_modifier`, `equipment_bonus`, `research_bonus`...), `random`, `random_list`, `date`, `division_template`, `create_unit`, `add_ai_strategy`, portraits.

### 2b. Good candidates: a game key exists and an existing reader would do

| Statement | Key | Reader |
|---|---|---|
| `has_active_mission` (326) | `TRIGGER_HAS_ACTIVE_MISSION` / NOT | decision name, as `has_decision` |
| `activate_mission` (587) | `EFFECT_ACTIVATES_MISSION` (unverified last time; it sits by the tooltip statement) | decision name |
| `activate_targeted_decision` (196), `remove_targeted_decision` (35) | `EFFECT_ACTIVATE_TARGETED_DECISION`, `EFFECT_REMOVE_TARGETED_DECISION` | block; needs a decision-link field kind |
| `has_character_flag` (602) | `TRIGGER_CHARACTER_FLAG_SET` / NOT_SET | prefix, as the country flag; the key names the character |
| `load_focus_tree` (80) | `EFFECT_LOAD_FOCUS_TREE` | block |
| `create_ship` (443) | `EFFECT_CREATE_SHIP` | block |
| `release_autonomy` (36) | `EFFECT_RELEASE_AUTONOMY` | block |
| `delete_unit` (67), `delete_units` (27), `delete_unit_template_and_units` (281) | `EFFECT_DELETE_UNITS`, `EFFECT_DELETE_UNIT_TEMPLATE_AND_UNITS` | block |
| `add_resource` (755) | `EFFECT_ADD_RESOURCE[_NO_STATE]`, `EFFECT_REMOVE_RESOURCE[_NO_STATE]`, and the `TEMPORARY` four | block, by sign |
| `has_resources_in_country` (195) | `TRIGGER_{AT_LEAST,AT_MOST,MORE_THAN,LESS_THAN}_RESOURCES_IN_COUNTRY` | block with a comparison (all four keys) |
| `has_resources_rights` (15) | `TRIGGER_HAS_RESOURCES_RIGHT` / NOT | block; names the country |
| `has_relation_modifier` (4), `add_relation_modifier` (61), `remove_relation_modifier` (4) | `TRIGGER_HAS_RELATION_MODIFIER` / NOT, `EFFECT_ADD_RELATION_MODIFIER`, `EFFECT_REMOVE_RELATION_MODIFIER` | block; the effect lines end in the modifier's own effects |
| `has_railway_connection` (3), `create_railway_gun` (11) | `TRIGGER_HAS_RAILWAY_CONNECTION`, `EFFECT_CREATE_RAILWAY_GUN[_LOCATION]` | block |
| `add_contested_owner` (53) | `EFFECT_ADD_CONTESTED_OWNER` (written with `[State.GetName]` brackets) | country; needs an override |
| `power_balance_value` (272) | `TRIGGER_POWER_BALANCE_VALUE_MORE_THAN` / `LESS_THAN` | block with a comparison; the key wants the side |
| `modify_building_resources` (9) | `EFFECT_MODIFY_BUILDING_RESOURCES` | block |
| `promote_character` (398) | `EFFECT_PROMOTE_CHARACTER` | character |
| `create_operative_leader` (122) | `EFFECT_CREATE_OPERATIVE_LEADER` | block with `*` |

### 2c. A key exists, but the statement needs something the table does not have yet

| Statement | Key | What is missing |
|---|---|---|
| `add_building_construction` (5,307) | `EFFECT_ADD_BUILDING_CONSTRUCTION[_INSTANT][_PROVINCE]` | province lists and "all provinces" forms; the biggest single prize |
| `add_opinion_modifier` (2,276), `reverse_add_opinion_modifier` (94), `remove_opinion_modifier` (155) | `EFFECT_ADD_OPINION`, `EFFECT_REVERSE_ADD_OPINION`, `EFFECT_REMOVE_OPINION` | `$TRUST$` is the modifier's value, which the wiki's opinion template supplies today |
| `add_tech_bonus` (1,988), `add_doctrine_cost_reduction` (500) | `EFFECT_ADD_TECH_BONUS*`, `EFFECT_ADD_DOCTRINE_COST_REDUCTION` | `$USES$` prefix and a list of categories and technologies |
| `set_politics` (1,067), `set_popularities` (519), `set_rule` (521) | `EFFECT_SET_POLITICS` + four line keys, `EFFECT_SET_POPULARITIES`, `EFFECT_SET_RULE` | a heading with one line per field; `Listed` does this for fixed fields, these have open-ended ones |
| `create_equipment_variant` (1,452) | eight `EFFECT_CREATE_EQUIPMENT_VARIANT*` keys | module lists under the line |
| `add_equipment_to_stockpile` (1,504), `add_equipment_production` (1,176), `send_equipment` (111) | `EFFECT_ADD_EQUIPMENT_TO_STOCKPILE[_FOREIGN_PRODUCER]`, `EFFECT_ADD_EQUIPMENT_PRODUCTION`, `EFFECT_SEND_EQUIPMENT_*` | equipment variant naming |
| `add_timed_idea` (1,783), `modify_timed_idea` (29), `swap_ideas` (2,333) | `EFFECT_ADD_TIMED_IDEA`, `EFFECT_MODIFY_TIMED_IDEA_*`, eight `EFFECT_SWAP_IDEAS_*` | the idea's effects written under the line; dates |
| `add_country_leader_role` (914), `add_advisor_role` (19), `activate_advisor` / `deactivate_advisor` (65) | `EFFECT_ADD_COUNTRY_LEADER_ROLE[_PROMOTE]`, `EFFECT_ADD_ADVISOR_ROLE[_APPOINT]`, `EFFECT_DEACTIVATE_ADVISOR` | they define the role as well as announce it |
| `swap_ruler_traits` (58), `swap_country_leader_traits` (84) | `EFFECT_SWAP_RULER_TRAITS_REPLACE` / `_MODIFY` | "is it the same trait" logic |
| `has_equipment` (473) | `TRIGGER_AT_LEAST_HAS_EQUIPMENT` / `AT_MOST` | the field's name is the equipment |
| `has_resources_in_collection` (88), `collection_size` (122) | `TRIGGER_HAVE_RESOURCES_IN_COLLECTION`, `TRIGGER_COLLECTION_SIZE[_INLINE]` | collections described in words |
| `build_railway` (228) | `EFFECT_BUILD_RAILWAY[_IN_STATE]` | province paths |
| `add_mastery` (58), `add_daily_mastery` (25), `add_mastery_bonus` (279) | `ADD_MASTERY_EFFECT`, `ADD_DAILY_MASTERY_EFFECT`, `ADD_MASTERY_BONUS_EFFECT` | which part of the doctrine tree is meant |
| `add_power_balance_value` (196), `has_power_balance` (189), `remove_power_balance` (21) | `EFFECT_ADD_POWER_BALANCE_VALUE`, `TRIGGER_HAS_POWER_BALANCE`, `EFFECT_REMOVE_POWER_BALANCE` | the keys carry `[root.GetName]` and predicted values |
| `add_intel` (11), `add_resistance_target` (37), `damage_building` (316), `add_equipment_subsidy` (300), `generate_scientist_character` (3) | keys exist | looked at on 2026-12-01 and left on their handlers |

Looked at before and left because the game's line says less than ours: `create_wargoal` (1,817), `declare_war_on` (349), `start_civil_war` (355), `set_autonomy` (585), `num_divisions_in_states` (9), `has_country_leader` (2,359), `can_be_country_leader` (37), `has_resources_amount` (172), `construct_building_in_random_province` (41).

### 2d. No key found by name: wording stays ours, and a shared reader could still take them

These would enter the table as wording of ours, and belong on the hunt list too.

- **Most used:** `free_building_slots` (2,300; `TRIGGER_HAS_OPEN_BUILDING_SLOTS` "Can build $TARGET$ more $TYPE$" may be it), `set_technology` (2,268; `EFFECT_GIVE_TECHNOLOGY` "Add technology: $NAME$." and `EFFECT_REMOVE_TECHNOLOGY` may be it), `add_popularity` (1,903), `complete_national_focus` (3,216), `unlock_national_focus` (364), `uncomplete_national_focus` (102), `focus_progress` (195).
- **Decisions:** `unlock_decision_tooltip` (713; `EFFECT_UNLOCK_DECISION` exists, with an `$EFFECT$` tail), `add_days_mission_timeout` (188), `add_days_remove` (1), `remove_decision_on_cooldown` (11).
- **Politics and autonomy:** `set_party_name` (366), `set_political_party` (26), `set_country_leader_ideology` (3), `add_autonomy_score` (252), `add_autonomy_ratio` (74; `EFFECT_ADD_AUTONOMY` "Adds autonomy to $COUNTRY$." says less), `compare_autonomy_state` (32), `diplomatic_relation` (369; `EFFECT_ENACT_RELATION` / `EFFECT_CANCEL_RELATION` may be it).
- **Doctrines and ideas:** `has_doctrine` (281), `amount_taken_ideas` (140), `complete_mio_trait` (24).
- **States and buildings:** `set_building_level` (81), `any_province_building_level` (141), `add_victory_points` (72), `set_victory_points` (10), `set_state_province_controller` (2), `add_province_modifier` (21), `remove_province_modifier` (7), `can_build_railway` (8), `start_resistance` (51).
- **Units:** `transfer_units_fraction` (63), `teleport_armies` (45), `damage_units` (30), `naval_strength_comparison` (46), `num_planes_stationed_in_regions` (2), `set_division_template_lock` (27), `country_lock_all_division_template` (19), `set_division_force_allow_recruiting` (4), `change_division_template` (4), `add_units_to_division_template` (67), `create_production_license` (190).
- **Characters:** `create_country_leader` (176), `set_character_name` (12), `add_random_trait` (9), `set_can_be_fired_in_advisor_role` (25).
- **Power balance:** `is_power_balance_in_range` (184), `power_balance_weekly_change` (1), `add_power_balance_modifier` (38), `has_power_balance_modifier` (86), `remove_power_balance_modifier` (61).
- **Other:** `has_start_date` (327), `has_unit_leader_flag` (89), `add_relation_rule_override` (49; `EFFECT_ADD_RELATION_RULE_OVERRIDE` is a heading only), `add_history_entry` (5).
