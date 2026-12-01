# Indicator metadata ---------------------------------------------------------
# One row per indicator: used for the dropdown, labels, legends and About page.

indicator_info <- data.frame(
  id = c(
    "v2x_polyarchy", "v2x_libdem", "v2x_partipdem", "v2x_delibdem",
    "v2x_egaldem", "v2x_civlib", "v2x_rule", "v2xnp_client",
    "v2xnp_regcorr", "v2x_gender"
  ),
  label = c(
    "Electoral Democracy", "Liberal Democracy", "Participatory Democracy",
    "Deliberative Democracy", "Egalitarian Democracy", "Civil Liberties",
    "Rule of Law", "Clientelism", "Corruption", "Women's Empowerment"
  ),
  group = c(rep("Democracy indices", 5), rep("Components & related", 5)),
  higher_is_worse = c(rep(FALSE, 7), TRUE, TRUE, FALSE),
  description = c(
    "V-Dem's Polyarchy index: the extent to which rulers are responsive to citizens through electoral competition under broad suffrage, with freedom of expression and association and sources of information independent of government.",
    "Adds the protection of individual and minority rights against state and majority tyranny: constitutionally protected civil liberties, the rule of law, an independent judiciary, and effective checks and balances on the executive.",
    "Adds active citizen participation in electoral and non-electoral processes, including civil society organisations, direct democracy, and elected subnational bodies.",
    "Adds the requirement that political decisions be reached through public reasoning focused on the common good, rather than emotional appeals, solidary attachments, parochial interests, or coercion.",
    "Adds the requirement that material and immaterial inequalities do not prevent social groups from exercising their formal rights: rights are equally protected, resources equitably distributed, and access to power equal across groups.",
    "The extent to which civil liberties are respected: the absence of physical violence by government agents and of government constraints on private and political liberties.",
    "The extent to which laws are transparently, independently, predictably, impartially and equally enforced, and government officials' actions comply with the law.",
    "The extent to which politics is based on clientelistic relationships: the targeted, contingent distribution of goods, services, jobs and money in exchange for political support. Higher scores mean more clientelism.",
    "V-Dem's Regime Corruption index: the degree to which political actors use their office for personal or political gain, focusing on the corrupt practices associated with neopatrimonial rule. Higher scores mean more corruption.",
    "Women's choice, agency and participation in societal decision-making, combining fundamental civil liberties, open discussion and civil-society participation, and descriptive representation in formal political positions."
  )
)

# Grouped choices for selectInput (named list -> <optgroup>)
indicator_choices <- lapply(
  split(indicator_info, factor(indicator_info$group, unique(indicator_info$group))),
  function(d) setNames(d$id, d$label)
)

indicator_label <- function(id) indicator_info$label[match(id, indicator_info$id)]
indicator_worse <- function(id) indicator_info$higher_is_worse[match(id, indicator_info$id)]

region_choices <- c(
  "Global",
  "Eastern Europe & Central Asia",
  "Latin America & Caribbean",
  "Middle East & North Africa",
  "Sub-Saharan Africa",
  "Western Europe & North America",
  "Asia & Pacific"
)

fmt_score <- function(x, digits = 2) {
  ifelse(is.na(x), "No data", formatC(x, format = "f", digits = digits))
}

fmt_dollars <- function(x) {
  ifelse(is.na(x), "No data", paste0("$", formatC(round(x), format = "d", big.mark = ",")))
}
