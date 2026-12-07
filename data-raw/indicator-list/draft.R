# Draft of indicators.csv (vdemdashboard#10), December 6, 2026.
# A record, not a pipeline: indicators.csv is edited by hand from here on.
# Reads the drafted vdemlite codebook fields (local build, vdemlite#17 and #21)
# and the direction draft (data-raw/direction-draft/). Run from the repo root
# outside renv (needs vdemlite and nanoparquet).

cb <- as.data.frame(nanoparquet::read_parquet(
  "~/Documents/vdemlite/data-raw/mirror/build/v16/codebook.parquet"))
dir_draft <- read.csv("data-raw/direction-draft/direction.csv")

five  <- c("v2x_polyarchy_all", "v2x_libdem_all", "v2x_partipdem_all",
           "v2x_delibdem_all", "v2x_egaldem_all")
trees <- unique(unlist(lapply(five, vdemlite:::expand_indicators, version = "v16")))
other <- vdemlite:::expand_indicators("other_indices", "v16")

m <- cb[cb$kind == "main" & cb$tag %in% c(trees, other), ]
m$expert <- grepl("measurement model", m$scale)
osp_tag  <- setNames(cb$tag[cb$kind == "osp"], cb$cb_tag[cb$kind == "osp"])
m$fetch_tag <- ifelse(m$expert, osp_tag[m$tag], m$tag)

# Continuous only: expert-coded variables with an _osp version, and indices with a range
cont <- (m$expert & !is.na(m$fetch_tag)) |
  (grepl("^v2x", m$tag) & !is.na(m$scale_min) & !grepl("Dichotomous", m$scale) &
     m$tag != "v2x_regime")
m <- m[cont, ]

# Topics: vdemlite's section, with the indices moved out of "Indices" into
# the topic they measure, and a few app-specific topics
topic_of_index <- c(
  v2x_polyarchy = "Democracy indices", v2x_libdem = "Democracy indices",
  v2x_partipdem = "Democracy indices", v2x_delibdem = "Democracy indices",
  v2x_egaldem = "Democracy indices", v2x_liberal = "Democracy indices",
  v2x_partip = "Democracy indices", v2xdl_delib = "Democracy indices",
  v2x_egal = "Democracy indices",
  v2xel_frefair = "Elections", v2x_electoral_integrity = "Elections",
  v2xps_party = "Political parties",
  v2xlg_legcon = "The legislature", v2x_jucon = "The judiciary",
  v2x_rule = "Rule of law and corruption", v2x_corr = "Rule of law and corruption",
  v2x_execorr = "Rule of law and corruption", v2x_pubcorr = "Rule of law and corruption",
  v2xnp_regcorr = "Rule of law and corruption", v2xnp_client = "Rule of law and corruption",
  v2x_neopat = "Rule of law and corruption",
  v2x_civlib = "Civil liberties", v2x_clphy = "Civil liberties",
  v2x_clpol = "Civil liberties", v2x_clpriv = "Civil liberties",
  v2xcl_acjst = "Civil liberties", v2xcl_disc = "Civil liberties",
  v2xcl_dmove = "Civil liberties", v2xcl_prpty = "Civil liberties",
  v2xcl_rol = "Civil liberties", v2xcl_slave = "Civil liberties",
  v2xca_academ = "Civil liberties",
  v2x_gender = "Women's empowerment", v2x_gencl = "Women's empowerment",
  v2x_gencs = "Women's empowerment", v2x_genpp = "Women's empowerment",
  v2x_freexp_altinf = "The media", v2x_freexp = "The media", v2xme_altinf = "The media",
  v2x_cspart = "Civil society", v2xcs_ccsi = "Civil society",
  v2x_frassoc_thick = "Civil society",
  v2xeg_eqaccess = "Political equality", v2xeg_eqdr = "Political equality",
  v2xeg_eqprotec = "Political equality", v2xpe_exlecon = "Political equality",
  v2xpe_exlgender = "Political equality", v2xpe_exlgeo = "Political equality",
  v2xpe_exlpol = "Political equality", v2xpe_exlsocgr = "Political equality",
  v2xdd_dd = "Local government and direct democracy",
  v2xel_locelec = "Local government and direct democracy",
  v2xel_regelec = "Local government and direct democracy"
)
topic_of_tag <- c(
  v2exrescon = "Rule of law and corruption",
  v2ellocpwr = "Local government and direct democracy",
  v2elrgpwr  = "Local government and direct democracy"
)
m$topic <- ifelse(m$tag %in% names(topic_of_index), topic_of_index[m$tag],
           ifelse(m$tag %in% names(topic_of_tag), topic_of_tag[m$tag], m$section))

# Left out, with the reason (the rest of the continuous candidates are in)
out <- c(
  v2x_api = "Technical variant of the electoral democracy index",
  v2x_mpi = "Technical variant of the electoral democracy index",
  v2x_EDcomp_thick = "Same concept as the electoral democracy index",
  v2x_suffr = "Close to 1 everywhere since 1990",
  v2exdfcbhs = "Technical: who appoints the cabinet",
  v2exdfdmhs = "Technical: who dismisses ministers",
  v2exdfdshg = "Technical: who dismisses ministers",
  v2exdjcbhg = "Technical: who appoints the cabinet",
  v2pscnslnl = "Technical: national or local candidate selection; no better end",
  v2x_feduni = "Division of power: no better end",
  v2xnp_pres = "Presidentialism: a component of neopatrimonial rule",
  v2xdd_cic = "Technical component of the direct popular vote index",
  v2xdd_toc = "Technical component of the direct popular vote index",
  v2xdd_i_ci = "Direct democracy detail, on 0-2",
  v2xdd_i_or = "Direct democracy detail, on 0-2",
  v2xdd_i_pl = "Direct democracy detail, on 0-2",
  v2xdd_i_rf = "Direct democracy detail, on 0-2"
)
stock  <- grepl("_stock$", m$tag)
regdim <- grepl("^v2x_ex_", m$tag)
indoc  <- grepl("^v2xed", m$tag)
m$include <- !(m$tag %in% names(out) | stock | regdim | indoc)
m$note <- ifelse(m$tag %in% names(out), out[m$tag],
          ifelse(stock, "Stock measure (accumulated over time)",
          ifelse(regdim, "Regime-dimension index",
          ifelse(indoc, "Indoctrination index; data end in 2021", ""))))
m$note[m$include & m$last_year < 2025] <- paste("Data end in", m$last_year[m$include & m$last_year < 2025])

# Which way is better, pre-filled from the draft: better TRUE, worse FALSE, neutral blank
d <- dir_draft$direction[match(m$tag, dir_draft$tag)]
m$higher_is_better <- ifelse(d == "better", "TRUE", ifelse(d == "worse", "FALSE", ""))

topic_order <- c("Democracy indices", "Elections", "Political parties", "The legislature",
  "The judiciary", "Rule of law and corruption", "Civil liberties", "Women's empowerment",
  "The media", "Civil society", "Deliberation", "Political equality",
  "Local government and direct democracy")
stopifnot(all(m$topic[m$include] %in% topic_order))
m$topic_rank <- match(m$topic, topic_order)
m <- m[order(!m$include, m$topic_rank, m$expert, m$tag), ]

out_df <- data.frame(tag = m$tag, fetch_tag = m$fetch_tag, name = m$name, topic = m$topic,
                     include = m$include, higher_is_better = m$higher_is_better, note = m$note)
write.csv(out_df, "indicators.csv", row.names = FALSE, na = "")
