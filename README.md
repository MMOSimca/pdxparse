# pdxparse
A parser for scripts used in Paradox Development Studios games, written in Haskell. It reads the game files and outputs text formatted into wiki tables and templates.

This branch only supports HoI4.

Examples of what it currently outputs on the HoI4 wiki
* https://hoi4.paradoxwikis.com/Ethiopian_national_focus_tree/scriptoutput for national focuses
* https://hoi4.paradoxwikis.com/Swiss_events/scriptoutput for events

## Building

The easiest way to get it running is to use [GHCup](https://www.haskell.org/ghcup/). Install GHC 9.10 and `cabal` with it, then `cd` to the directory where you cloned `pdxparse`, copy `settings_example.yml` to `settings.yml` and type:

    $ cabal build

To install the program somewhere of your choosing:

    $ cabal install --install-method=copy --installdir=/path/to/install

## Usage

Rename settings_example.yml to settings.yml and optionally change game, version and the steam_ folders if you don't use HoI4 in the default steam location.

`pdxparse` should be run from the command line. It will create a directory `output` in the current directory. Its structure is similar to that of the game directory, except that the `.txt` files are directories.

For national focuses, inside the directories is only one text file, but for events and decisions, each file in these directories is one "object": one event, one decision, etc. However, there is also a file in each folder with "_all.txt" tacked on the end which includes all of the events or decisions from that folder, using proper separators when possible (decisions use decision categories and events use ID blocks of 10).

Normally it will wait for a user input at the end so that it can be used in a command window which closes automatically (use `--nowait` to change that).

The following command line options are supported:

    -h, --help      show a help about the command line options
    -p, --paths     show location of configuration files and exit
    -v, --version   show version information and exit
    -n, --nowait    don't wait for the user to press a key before exiting
    -s, --settings FILE  read settings from FILE instead of the usual settings.yml

Without command line options, pdxparse just processes everything it finds and puts the results in the directory `output`.

## Testing

`cabal test` (or `stack test`) runs `pdxparse` over the small hand-written game tree in `test/fixture` and compares every file it writes with the copy in `test/golden/expected`. No installed game is needed.

When a change to the output is intended, record it with `cabal test --test-options=--accept` (or `stack test --test-arguments=--accept`) and review the diff of `test/golden/expected` before committing it. To put a new statement or feature under test, add script that uses it to the fixture and record the output the same way.

## Known Issues

* HoI4
    * RHS scope parsing could be improved in a couple contexts
    * A tiny amount of lines don't have custom messages yet
    * The localization for the `anti_tank_frontline` doctrine does not resolve due to a Paradox typo
    * Focuses of the Austro-Hungarian shared tree (`austro_hungarian_releasable_shared.txt`, filed under the tag `slo`) are written as a plain picture and name, not as `{{Focus|slo|...}}`. The wiki's `Module:Focus/config` lists no `slo` tag, so the template would only print its "unrecognized tag" error. To link them, add `slo` to the wiki's `cfg.tags.tagset` and `cfg.pages`, and to `focusModules` in `src/HOI4/WikiTables.hs`.

## To do
Feel extremely free to help with any of these or the issues.

* Clean up/optimize code
* Find out how hostility_reason affects add_to_war ?
* Maybe load history/units for load_OOB
* Maybe load technology for has_tech
* Find cleaner solution for missing closing brackets in files
* Wiki links need to be added for the following:
    * Technology bonuses (needs mapping)
    * National Spirits/Dynamic Modifiers (verify source)
    * Events and decisions (possibly needs mapping or unified page renames)

## Thanks
* Thanks the functional programming discord community for helping me out and in specific:
    * Edmundnoble
    * skykanin سكايكانن
    * Cyrus T
    * let morrow = fix error
