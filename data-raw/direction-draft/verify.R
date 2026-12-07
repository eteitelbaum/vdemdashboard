#!/usr/bin/env Rscript
# Check every drafted direction (GitHub #20) against its full codebook entry with a second
# model, as data-raw/descriptions/verify.R does for the descriptions: a different model
# from the one that drafted them (draft.R), shown the direction but not the drafting
# model's reason, so it judges for itself. It answers OK, or PROBLEM with a reason; the
# flagged ones are read by hand and corrected in direction.csv.
#
# Usage (from the package root, after draft.R):
#   Rscript data-raw/direction/verify.R trial   # 4 entries and 2 planted errors, nothing saved
#   Rscript data-raw/direction/verify.R
#
# Writes verify.csv (tag, direction, verdict, reason), the record of the check, and
# verify-planted.csv, how it did on the planted errors. Through the Batch API; rerun to
# collect an unfinished batch. Needs ellmer, data.table, vdemdata at the latest release's
# version, and ANTHROPIC_API_KEY.

library(data.table)

root <- "data-raw/direction"
model <- "claude-sonnet-5-5"
source("data-raw/descriptions/entry.R")  # prompt_for(), read_csv()

d <- read_csv(file.path(root, "direction.csv"))
cb <- as.data.table(vdemdata::codebook)
d <- d[cb, on = "tag", nomatch = NULL]
# Planted errors, to measure how many the check catches: 6 with better and worse swapped,
# and 4 neutral entries given a direction. Scored separately.
set.seed(20)
flip <- d[direction %in% c("better", "worse")][sample(.N, 6)]
flip[, direction := ifelse(direction == "better", "worse", "better")]
lean <- d[direction == "neutral"][sample(.N, 4)]
lean[, direction := rep(c("better", "worse"), 2)]
planted <- rbind(flip[, planted := "reversed"], lean[, planted := "neutral given a direction"])
d <- rbind(d[, planted := NA_character_], planted)

trial <- "trial" %in% commandArgs(trailingOnly = TRUE)
if (trial) d <- rbind(d[tag %in% c("v2mecenefm", "v2x_corr", "v2elcomvot", "v2xpas_exclusion")],
                      planted[c(1, 7)])
message(nrow(d), " directions to check with ", model)

system_prompt <- "
You check, for variables in the V-Dem (Varieties of Democracy) dataset, which way is
better for democracy, against the variable's entry in the V-Dem Codebook. Each variable
has been labelled:
- better: higher values mean a more democratic situation (freer, fairer, more equal,
  more accountable, less repression or corruption)
- worse: higher values mean a less democratic one (more corruption, exclusion,
  repression or military control)
- neutral: higher is neither: names, dates, text and nominal codes; counts and
  thresholds that describe institutions; multiple-selection questions; rules whose
  value for democracy is debated; measures that describe rather than judge; anything
  whose codebook entry doesn't order the values from less to more democratic

Read the responses carefully: in many expert-coded variables the lowest response is the
worst case (\"0: Attempts to censor are direct and routine\"), so higher is better even
when the name mentions something bad. Some indices are scaled so that higher is worse,
and the entry often says so. For an index on a 0-1 scale from low to high, higher means
more of what the index is named for.

Flag the label only if it is wrong: better and worse are the wrong way round; a
direction is given where the values aren't ordered from less to more democratic; or
neutral is given where the entry clearly orders them. Don't flag a reasonable call on a
close case.

Reply with one line: either OK, or PROBLEM: followed by a short reason.
"

chat <- ellmer::chat_anthropic(system_prompt = system_prompt, model = model, echo = "none",
                               params = ellmer::params(reasoning_effort = "medium"))
prompts <- lapply(seq_len(nrow(d)), function(i) {
  paste0(prompt_for(d[i]), "\n\nLabel to check: ", d$direction[i])
})
chats <- if (trial) ellmer::parallel_chat(chat, prompts) else
  ellmer::batch_chat(chat, prompts, path = file.path(root, "verify-batch.json"))

reply <- vapply(chats, function(ch) {
  if (!inherits(ch, "Chat")) return(NA_character_)
  t <- ch$last_turn()
  if (is.null(t)) return(NA_character_)
  # The verdict is the last line (the model sometimes reasons first)
  lines <- trimws(strsplit(t@text, "\n")[[1]])
  lines <- lines[nzchar(lines)]
  verdict <- grep("^(\\*\\*)?(OK|PROBLEM)", lines, value = TRUE)
  gsub("\\*\\*", "", if (length(verdict)) verdict[[length(verdict)]] else paste(lines, collapse = " "))
}, "")
tokens <- do.call(rbind, lapply(chats[vapply(chats, inherits, TRUE, "Chat")],
                                function(ch) ch$get_tokens()))
message("Tokens used: ", sum(tokens$input), " input, ", sum(tokens$output), " output")

if (trial) {
  options(width = 200)
  print(data.table(tag = d$tag, direction = d$direction, planted = d$planted, reply = reply))
  quit(save = "no")
}

verdict <- ifelse(grepl("^OK\\b", reply), "OK",
                  ifelse(grepl("^PROBLEM", reply), "PROBLEM", "UNCLEAR"))
verdict[is.na(reply)] <- "UNCLEAR"
res <- data.table(tag = d$tag, planted = d$planted, direction = d$direction,
                  verdict = verdict, reason = trimws(sub("^(OK|PROBLEM)\\s*:?\\s*", "", reply)))
caught <- res[!is.na(planted)]
message("Planted errors caught: ", caught[verdict == "PROBLEM", .N], " of ", nrow(caught),
        " (reversed ", caught[planted == "reversed" & verdict == "PROBLEM", .N],
        "/6, neutral given a direction ",
        caught[planted != "reversed" & verdict == "PROBLEM", .N], "/4)")
fwrite(caught, file.path(root, "verify-planted.csv"))
out <- res[is.na(planted), .(tag, direction, verdict, reason)]
setorder(out, tag)
fwrite(out, file.path(root, "verify.csv"))
message("Real directions: OK ", out[verdict == "OK", .N], "; PROBLEM ", out[verdict == "PROBLEM", .N],
        "; unclear or failed ", out[verdict == "UNCLEAR", .N])
