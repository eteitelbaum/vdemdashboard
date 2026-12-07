# Direction draft: which way is better, for every V-Dem codebook entry

A record, not a pipeline. These files pre-fill the `higher_is_better` column of the
indicator list (`indicators.csv`, vdemdashboard#10). Every indicator the app offers is
then set by hand.

## How it was made (December 6, 2026)

- **Drafted** with `draft.R`: Claude Opus 5.5 read each of the 695 V-Dem Codebook entries
  in the vdemlite mirror (v14–v16) and answered `better` (higher values mean a more
  democratic situation), `worse` (less democratic) or `neutral` (neither), with a short
  reason. The model saw the entry's name, question, clarification, responses, scale and
  aggregation. Result: 297 better, 44 worse, 354 neutral.
- **Checked** with `verify.R`: Claude Sonnet 5.5 checked every answer against the codebook
  entry. It saw the label, not the drafting model's reason. To test the check, 10 wrong
  answers were planted (6 with better and worse swapped, 4 neutral entries given a
  direction). It caught all 10 (`verify-planted.csv`). It flagged 41 of the 695 real
  answers (`verify.csv`). Most were close calls, where V-Dem itself doesn't say which
  end is better.

## Why it isn't in vdemlite

This was drafted for vdemlite (vdemlite#20) and then dropped there. vdemlite's
descriptions already say which way is higher ("higher means less censorship"). Where
V-Dem doesn't say which end is more democratic, labelling it better or worse is a
judgment, and vdemlite ships V-Dem's data, not our judgments. An app that colours maps
or calls a change an improvement still needs that judgment, so it is made here, by hand,
for the indicators the app offers.

## Running the scripts

They ran in the vdemlite repository (`data-raw/direction/`, never committed there) and
won't run here as they are. They need vdemlite's mirror build
(`data-raw/mirror/build/`), `data-raw/descriptions/entry.R`, vdemdata 16, ellmer and an
Anthropic API key.
