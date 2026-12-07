#!/usr/bin/env Rscript
# Draft which way is better for every V-Dem codebook entry in the mirror (GitHub #20):
# `better` if higher values mean a more democratic situation, `worse` if less, `neutral`
# if neither. Drafted with Claude from the codebook entry, as the descriptions were
# (data-raw/descriptions/), and checked by a second model (verify.R). The direction goes
# into the mirror's codebook.parquet (build.R); every version of a variable (_osp, _ord,
# _mean, the grouped versions) shares its entry's direction.
#
# Usage (from the package root, after building the mirror versions with build.R):
#   Rscript data-raw/direction/draft.R trial   # 15 varied entries, answered at once,
#                                              # nothing saved
#   Rscript data-raw/direction/draft.R         # every entry still without a direction,
#                                              # through the Batch API; rerun to collect
#
# direction.csv is the record: entries that already have a direction are never redrafted,
# so edits made by hand stay. To redraft one, delete its row.
#
# Needs ellmer (0.4 or later), data.table, nanoparquet, vdemdata at the latest release's
# version (its codebook is the source), and an Anthropic API key in ANTHROPIC_API_KEY.

library(data.table)

root <- "data-raw/direction"
source("data-raw/descriptions/entry.R")  # prompt_for(), read_csv()
csv <- file.path(root, "direction.csv")
model <- "claude-opus-5-5"
trial <- "trial" %in% commandArgs(trailingOnly = TRUE)

# Codebook entries the mirror uses, in any version built
built <- list.files("data-raw/mirror/build", pattern = "^codebook.parquet$", recursive = TRUE,
                    full.names = TRUE)
if (!length(built)) stop("Build the mirror first (data-raw/mirror/build.R).")
used <- unique(unlist(lapply(built, function(f) nanoparquet::read_parquet(f)$cb_tag)))
cb <- as.data.table(vdemdata::codebook)
missing_cb <- setdiff(used, cb$tag)
if (length(missing_cb)) {
  stop("Not in vdemdata ", packageVersion("vdemdata"), "'s codebook: ",
       paste(missing_cb, collapse = ", "), ". Use the latest release's vdemdata.")
}
cb <- cb[tag %in% used]

done <- if (file.exists(csv)) read_csv(csv) else
  data.table(tag = character(), name = character(), direction = character(),
             reason = character(), reviewed = character())
todo <- cb[!tag %in% done$tag]
if (trial) {
  # Clear cases and hard ones: low response = worst case (censorship, vote buying);
  # indices where higher is worse (corruption, exclusion, military, polarization);
  # descriptive or debated measures (legitimation by ideology, compulsory voting); and
  # values with no order for democracy (text, counts, thresholds, multiple selection)
  pick <- c("v2x_polyarchy", "v2x_regime", "v2mecenefm", "v2elvotbuy", "v2x_corr",
            "v2xpe_exlgeo", "v2x_ex_military", "v2cacamps", "v2xpas_exclusion",
            "v2exl_legitideol", "v2elcomvot", "v2exnamhos", "v2lgbicam", "v2ddthreci",
            "v2elsnlfc")
  todo <- cb[tag %in% pick]
}
if (!nrow(todo)) {
  message("Every entry has a direction: nothing to draft.")
  quit(save = "no")
}
message(nrow(todo), " entries to draft with ", model)

system_prompt <- "
You are given a variable's entry in the V-Dem (Varieties of Democracy) Codebook. Say
which way is better for democracy, as the codebook frames it: whether higher values
mean a more democratic situation, a less democratic one, or neither. A dashboard uses
the answer to colour maps and to call a change an improvement or a deterioration.

- better: higher values mean more of what V-Dem treats as democratic, or as protecting
  rights and clean government: freer, fairer, more equal, more accountable, less
  repression, less corruption. Check the responses: in many expert-coded variables the
  lowest response is the worst case (\"0: Attempts to censor are direct and routine\"),
  so higher is better even when the name mentions something bad.
- worse: higher values mean less democratic: more corruption, exclusion, repression or
  military control. Some indices are scaled so that higher is worse; the entry often
  says so (\"lower scores indicate a normatively better situation\").
- neutral: higher is neither better nor worse for democracy. Names, dates, text and
  nominal codes; counts, percentages and thresholds that describe institutions (number
  of chambers, signature requirements); multiple-selection questions; rules whose value
  for democracy is debated (compulsory voting); measures that describe rather than judge
  (how far a government justifies itself by ideology); and any variable whose codebook
  entry doesn't order the values from less to more democratic.

When in doubt, choose neutral: a wrong better or worse misleads a reader, a neutral
just reports a change.

Reply with one line: better, worse or neutral, then a colon and a reason of at most 20
words that points to the scale, responses or definition.
"

# Plain text, not ellmer's structured output (see data-raw/descriptions/draft.R)
chat <- ellmer::chat_anthropic(system_prompt = system_prompt, model = model, echo = "none")
prompts <- lapply(split(todo, seq_len(nrow(todo))), prompt_for)
chats <- if (trial) ellmer::parallel_chat(chat, prompts) else
  ellmer::batch_chat(chat, prompts, path = file.path(root, "batch.json"))

reply <- vapply(chats, function(ch) {
  if (!inherits(ch, "Chat")) return(NA_character_)  # a request that failed
  t <- ch$last_turn()
  if (is.null(t)) NA_character_ else trimws(gsub("\\s+", " ", t@text))
}, "")
tokens <- do.call(rbind, lapply(chats[vapply(chats, inherits, TRUE, "Chat")],
                                function(ch) ch$get_tokens()))
message("Tokens used: ", sum(tokens$input), " input, ", sum(tokens$output), " output",
        " (output includes the model's reasoning)")

reply[is.na(reply)] <- ""
m <- regmatches(reply, regexec("^\\**(better|worse|neutral)\\**\\s*:\\s*(.*)$", reply,
                               ignore.case = TRUE))
direction <- vapply(m, function(x) if (length(x)) tolower(x[2]) else NA_character_, "")
reason <- vapply(m, function(x) if (length(x)) x[3] else NA_character_, "")
new <- data.table(tag = todo$tag, name = todo$name, direction = direction, reason = reason,
                  reviewed = "")
failed <- new[is.na(direction), tag]
if (length(failed)) {
  message("No direction for ", length(failed), ": ", paste(failed, collapse = ", "),
          " (run again to retry)")
  print(data.table(tag = todo$tag, reply = reply)[tag %in% failed])
}
new <- new[!tag %in% failed]

if (trial) {
  options(width = 200)
  print(new[, .(tag, direction, reason)])
  quit(save = "no")
}
out <- rbind(done, new)
setorder(out, tag)
fwrite(out, csv)
message("Wrote ", nrow(new), " directions to ", csv, " (", nrow(out), " in all): ",
        paste(names(table(out$direction)), table(out$direction), collapse = ", "))
