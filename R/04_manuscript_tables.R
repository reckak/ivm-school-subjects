# Step 4: all tables of the revised manuscript and its Supplement (APA 7), and the Word document of
# the main-text tables and figures
#
# Run from the package root:  Rscript R/04_manuscript_tables.R
#
# - Reads only output/tables.rds and output/numbers.rds (written by R/03_outputs.R; if they do not
#   exist, the bundled summaries/tables.rds and summaries/numbers.rds) and the PNG copies of the
#   figures in output/figures/png/ (written by save_fig() in R/03_outputs.R).
# - Every table is built here once, as a flextable (apa_table()), and registered with add_table() in
#   the list `registry` (number, title, notes, orientation, part, the flextable, and the plain data
#   for HTML and CSV). Figures are registered in `figures` (add_figure(), add_supp_figure()).
# - Writes output/tables_and_figures.docx: Tables 1-5 of the main text and Figures 2-4
#   with their titles and notes. The supplementary Tables S1-S13 and Figures S1-S6 are NOT written to
#   Word: R/supplement.qmd sources this file to build the registry and renders them into
#   R/supplement.html (and R/08_supplement_pdf.R prints that to output/supplement.pdf).
# - Build-only mode: with options(tables.build_only = TRUE) the file only builds `registry` and
#   `figures` and writes nothing (used by R/supplement.qmd).
# - No number is typed by hand: rerun the script after 03_outputs.R to update the document.
#   Models that are not available yet (status other than "available") are shown as "pending".

suppressPackageStartupMessages({
  library(officer)
  library(flextable)
})

tabs <- readRDS(if (file.exists("output/tables.rds")) "output/tables.rds" else "summaries/tables.rds")
numbers <- readRDS(if (file.exists("output/numbers.rds")) "output/numbers.rds" else "summaries/numbers.rds")
dir.create("output", showWarnings = FALSE)
out_file <- "output/tables_and_figures.docx"   # Tables 1-5 and Figures 2-4 of the main text

# ---- Settings ---------------------------------------------------------------------------------
ff <- "Times New Roman"                       # font of the whole document
size_text <- 12                               # body text, table numbers and titles
size_table <- 10                              # inside tables
size_note <- 10                               # table and figure notes
page_w <- 21 / 2.54; page_h <- 29.7 / 2.54    # A4 (as Manuscript.docx)
margin <- 2.5 / 2.54                          # 2.5 cm margins (as Manuscript.docx)
text_width <- c(portrait = page_w - 2 * margin, landscape = page_h - 2 * margin) - 0.05
set_flextable_defaults(font.family = ff, font.size = size_table, background.color = "transparent")

primary_grades <- tabs$primary_grades
alternative_grades <- setdiff(c("main_grades", "s8_grades"), primary_grades)
rating_outcomes <- c("liking", "teacher", "importance", "difficulty")
outcomes <- c("grades", rating_outcomes)
primary_models <- c(primary_grades, paste0("main_", rating_outcomes))
covars <- c("fem", "grd", "ext", "agr", "con", "est", "int")

# ---- Formatting helpers -----------------------------------------------------------------------
minus <- "−"
fnum <- function(x, digits = 2) {
  out <- formatC(round(x, digits), format = "f", digits = digits)
  out <- sub("^-", minus, out)
  zero <- grepl(paste0("^", minus, "0\\.0+$"), out)
  out[zero] <- sub(minus, "", out[zero])
  ifelse(is.na(x), "", out)
}
fci <- function(lo, hi, digits = 2) ifelse(is.na(lo) | is.na(hi), "", paste0("[", fnum(lo, digits), ", ", fnum(hi, digits), "]"))
fest <- function(m, lo, hi, digits = 2) ifelse(is.na(m), "", paste(fnum(m, digits), fci(lo, hi, digits)))
fbf <- function(bf) ifelse(is.na(bf), "", ifelse(bf > 100, "> 100", fnum(bf)))
# correlations and proportions: two decimals without the leading zero
fr <- function(x, digits = 2) {
  out <- formatC(round(x, digits), format = "f", digits = digits)
  out <- sub("^(-?)0\\.", "\\1.", out)
  out <- sub("^-", minus, out)
  out[out == paste0(minus, ".", strrep("0", digits))] <- paste0(".", strrep("0", digits))
  ifelse(is.na(x), "", out)
}
frci <- function(m, lo, hi) ifelse(is.na(m), "", paste0(fr(m), " [", fr(lo), ", ", fr(hi), "]"))
fint <- function(x) ifelse(is.na(x), "", formatC(round(x), format = "d", big.mark = ","))
fpct <- function(x, digits = 1) ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
n_word <- function(n) if (n <= 12) c("no", "one", "two", "three", "four", "five", "six", "seven", "eight",
                                     "nine", "ten", "eleven", "twelve")[n + 1] else as.character(n)
val <- function(id) {
  v <- numbers$value[numbers$id == id]
  if (length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[1]))
}
fmt <- function(id) {
  v <- numbers$formatted[numbers$id == id]
  if (length(v) == 0 || is.na(v[1])) "pending" else v[1]
}
# "BF10" in texts taken from the summaries -> BF with subscript 10
bf_md <- function(x) gsub("BF10", "BF~10~", x, fixed = TRUE)

# Labels
predictor_labels <- c(fem = "Gender (girls − boys)", grd = "Grade level", ext = "Extraversion",
                      agr = "Agreeableness", con = "Conscientiousness", est = "Emotional stability",
                      int = "Intellect")
outcome_labels <- c(grades = "Course grades", liking = "Liking", teacher = "Teacher relationship",
                    importance = "Importance", difficulty = "Difficulty")
subjects_all <- c("Czech", "Eng", "Hist", "Civ", "Geo", "Math", "NatSci", "Phys", "Mus", "Art", "PE", "ICT", "Chem")
subject_labels <- c(Czech = "Czech Language", Eng = "English", Hist = "History", Civ = "Civic Education",
                    Geo = "Geography", Math = "Mathematics", NatSci = "Natural Sciences", Phys = "Physics",
                    Mus = "Music", Art = "Art", PE = "Physical Education",
                    ICT = "Information and Computer Technology", Chem = "Chemistry", Total = "Total")
rating_labels <- c(liking = "Liking", teacher = "Teacher relationship", importance = "Importance",
                   difficulty = "Difficulty")
# Decision label; an inconclusive effect whose 95% HPDI excludes zero carries the mark a
dec_label <- function(decision, lo, hi, codes = FALSE) {
  ex <- !is.na(lo) & !is.na(hi) & (lo > 0 | hi < 0)
  lab <- if (codes) c(supported = "S", inconclusive = "I", "evidence for no effect" = "N")[decision] else decision
  lab <- ifelse(is.na(lab), "", lab)
  ifelse(!is.na(decision) & decision == "inconclusive" & ex, paste0(lab, "^a^"), lab)
}
mark_a_note <- "^a^ The 95% HPDI excludes zero, but BF~10~ does not exceed 3."
ev_rule <- "Evidence labels: supported = the 95% HPDI excludes zero and BF~10~ > 3; evidence for no effect = BF~10~ < 1/3; inconclusive = all other cases."
# Model variants, named descriptively (no internal model names in the document)
variant_labels <- c(main = "Main model", s1 = "Linear model for grades",
                    s2 = "Wider prior for differences between subjects",
                    s3 = "Added student × subject-domain intercept",
                    s4 = "Ratings at 1 and 5 treated as censored",
                    s5 = "Gender difference varying across class × subject",
                    s7 = "School added as predictor",
                    s9a = "Ratings at the starting value of their control excluded",
                    s9b = "As above, and liking excluded at distance 0",
                    s8 = "Main model", s8s2 = "Wider prior for differences between subjects",
                    s8s3 = "Added student × subject-domain intercept", s8s7 = "School added as predictor",
                    validity = "Main model",
                    s9a_validity = "Ratings at the starting value of their control excluded",
                    s9b_validity = "As above, and liking excluded at distance 0")
rescaled_variants <- c("s8", "s8s2", "s8s3", "s8s7")
grade_block <- function(variant) ifelse(variant %in% rescaled_variants, "rescaled", "ratings")
grade_block_label <- c(rescaled = "Course grades: priors rescaled to the latent scale",
                       ratings = "Course grades: priors as for the ratings")
primary_block <- if (primary_grades == "s8_grades") "rescaled" else "ratings"
grade_block_label[primary_block] <- paste(grade_block_label[primary_block], "(primary)")
block_order <- c(primary_block, setdiff(c("rescaled", "ratings"), primary_block))
status_of <- function(model) {
  s <- tabs$model_status$status[tabs$model_status$name == model]
  if (length(s) == 0) "unknown" else s
}

# ---- Minimal markup: *italic*, ^superscript^, ~subscript~ -------------------------------------
parse_md <- function(s) {
  s <- as.character(s)
  if (is.na(s) || !nzchar(s)) return(data.frame(txt = "", type = "plain"))
  rx <- "\\*[^*]+\\*|\\^[^^]+\\^|~[^~]+~"
  mt <- regmatches(s, gregexpr(rx, s))[[1]]
  pl <- regmatches(s, gregexpr(rx, s), invert = TRUE)[[1]]
  txt <- character(); type <- character()
  for (k in seq_along(pl)) {
    if (nzchar(pl[k])) { txt <- c(txt, pl[k]); type <- c(type, "plain") }
    if (k <= length(mt)) {
      m <- mt[k]
      txt <- c(txt, substr(m, 2, nchar(m) - 1))
      type <- c(type, switch(substr(m, 1, 1), "*" = "italic", "^" = "sup", "~" = "sub"))
    }
  }
  data.frame(txt = txt, type = type)
}
valign_of <- function(type) switch(type, sup = "superscript", sub = "subscript", "baseline")
# officer paragraph
md_fpar <- function(s, size = size_text, bold = FALSE, italic = FALSE, align = "left",
                    keep_with_next = FALSE, before = 0, after = 0, line = 1) {
  seg <- parse_md(s)
  runs <- lapply(seq_len(nrow(seg)), function(k) {
    ftext(seg$txt[k], fp_text(font.family = ff, font.size = size, bold = bold,
                              italic = italic || seg$type[k] == "italic",
                              vertical.align = valign_of(seg$type[k])))
  })
  do.call(fpar, c(runs, list(fp_p = fp_par(text.align = align, padding.top = before, padding.bottom = after,
                                           line_spacing = line, keep_with_next = keep_with_next))))
}
# flextable paragraph
md_par <- function(s, size = size_table) {
  seg <- parse_md(s)
  chunks <- lapply(seq_len(nrow(seg)), function(k) {
    as_chunk(seg$txt[k], props = fp_text_default(font.family = ff, font.size = size,
                                                 italic = seg$type[k] == "italic",
                                                 vertical.align = valign_of(seg$type[k])))
  })
  do.call(as_paragraph, chunks)
}
md_cells <- function(ft, part, size) {
  ds <- ft[[part]]$dataset
  for (key in ft$col_keys) {
    v <- as.character(ds[[key]])
    for (i in which(grepl("[*^~]", v))) ft <- compose(ft, i = i, j = key, part = part, value = md_par(v[i], size))
  }
  ft
}

# ---- APA table ---------------------------------------------------------------------------------
# df: data frame of character columns; header: column heads (markup allowed); span: optional
# spanner label per column (equal consecutive labels are merged, "" = no spanner); rowtype:
# "item" (normal), "group" (label row over all columns, italic), "sub" (label row, plain),
# "wide" (text over all columns but the first); indent: indentation level of the first column.
b_thick <- fp_border(color = "black", width = 1)
b_thin <- fp_border(color = "black", width = 0.5)
apa_table <- function(df, header, widths, orient = "portrait", span = NULL, rowtype = NULL, indent = NULL,
                      size = size_table, rule_above = integer(), pad = 3) {
  df <- as.data.frame(lapply(df, as.character), stringsAsFactors = FALSE)
  df[is.na(df)] <- ""
  keys <- paste0("c", seq_along(df)); names(df) <- keys
  n <- nrow(df); k <- ncol(df)
  if (is.null(rowtype)) rowtype <- rep("item", n)
  if (is.null(indent)) indent <- ifelse(rowtype == "item" & any(rowtype %in% c("group", "sub")), 1, 0)
  ft <- flextable(df)
  ft <- set_header_labels(ft, values = setNames(as.list(header), keys))
  # span: one vector of spanner labels, or a list of them (top row first)
  spans <- if (is.null(span)) list() else if (is.list(span)) span else list(span)
  for (sp in rev(spans)) {
    r <- rle(sp)
    ft <- add_header_row(ft, values = r$values, colwidths = r$lengths, top = TRUE)
  }
  ft <- border_remove(ft)
  ft <- font(ft, fontname = ff, part = "all")
  ft <- fontsize(ft, size = size, part = "all")
  ft <- align(ft, align = "center", part = "all")
  ft <- align(ft, j = 1, align = "left", part = "all")
  ft <- valign(ft, valign = "bottom", part = "header")
  ft <- valign(ft, valign = "top", part = "body")
  ft <- padding(ft, padding.top = 1.5, padding.bottom = 1.5, padding.left = pad, padding.right = pad, part = "all")
  ft <- line_spacing(ft, space = 1, part = "all")
  for (i in which(rowtype %in% c("group", "sub"))) ft <- merge_at(ft, i = i, j = seq_len(k), part = "body")
  for (i in which(rowtype == "wide")) ft <- merge_at(ft, i = i, j = 2:k, part = "body")
  if (any(rowtype == "group")) ft <- italic(ft, i = which(rowtype == "group"), j = 1, part = "body")
  if (any(rowtype == "wide")) ft <- align(ft, i = which(rowtype == "wide"), j = 2:k, align = "left", part = "body")
  for (lev in setdiff(unique(indent), 0)) {
    ft <- padding(ft, i = which(indent == lev), j = 1, padding.left = 3 + 10 * lev, part = "body")
  }
  # rules: above and below the header, under spanners, at the bottom of the table
  for (si in seq_along(spans)) {
    r <- rle(spans[[si]]); end <- cumsum(r$lengths); start <- end - r$lengths + 1
    for (s in which(nzchar(r$values))) ft <- hline(ft, i = si, j = start[s]:end[s], border = b_thin, part = "header")
  }
  ft <- hline_top(ft, border = b_thick, part = "header")
  ft <- hline_bottom(ft, border = b_thin, part = "header")
  ft <- hline_bottom(ft, border = b_thick, part = "body")
  for (i in rule_above) if (i > 1) ft <- hline(ft, i = i - 1, border = b_thin, part = "body")
  # markup in the column heads (the header dataset keeps the column keys, so compose from the labels)
  hr <- nrow_part(ft, "header")
  for (j in which(grepl("[*^~]", header))) ft <- compose(ft, i = hr, j = j, part = "header", value = md_par(header[j], size))
  for (si in seq_along(spans)) {
    r <- rle(spans[[si]]); start <- cumsum(r$lengths) - r$lengths + 1
    for (s in which(grepl("[*^~]", r$values))) ft <- compose(ft, i = si, j = start[s], part = "header", value = md_par(r$values[s], size))
  }
  ft <- md_cells(ft, "body", size)
  ft <- bg(ft, bg = "transparent", part = "all")
  ft <- width(ft, j = seq_len(k), width = widths / sum(widths) * text_width[[orient]])
  # the plain data of the table, picked up by the next add_table() call (registry, HTML, CSV)
  apa_last <<- list(df = unname(as.list(df)), header = header, spans = spans, rowtype = rowtype)
  set_table_properties(ft, layout = "fixed",
                       opts_word = list(split = FALSE, keep_with_next = FALSE, repeat_headers = TRUE))
}
apa_last <- NULL

# ---- Plain text of cells with markup (registry, CSV) --------------------------------------------
# strip_md(): markup characters removed ("BF~10~" -> "BF10"; identical to the text of the flextable
# cell). csv_md(): the same, but superscripts as Unicode superscript characters ("^a^" -> "ᵃ").
sup_chars <- c("0" = "⁰", "1" = "¹", "2" = "²", "3" = "³", "4" = "⁴", "5" = "⁵", "6" = "⁶", "7" = "⁷",
               "8" = "⁸", "9" = "⁹", a = "ᵃ", b = "ᵇ", c = "ᶜ", "+" = "⁺", "−" = "⁻", "-" = "⁻")
to_sup <- function(x) {
  ch <- strsplit(x, "")[[1]]
  if (all(ch %in% names(sup_chars))) paste(sup_chars[ch], collapse = "") else paste0("^", x)
}
strip_md <- function(s, sup = FALSE) {
  vapply(as.character(s), function(x) {
    seg <- parse_md(x)
    if (sup) seg$txt[seg$type == "sup"] <- vapply(seg$txt[seg$type == "sup"], to_sup, "")
    paste(seg$txt, collapse = "")
  }, "", USE.NAMES = FALSE)
}
csv_md <- function(s) strip_md(s, sup = TRUE)

# ---- Document assembly -------------------------------------------------------------------------
section_props <- function(orient) {
  prop_section(page_size = page_size(width = page_w, height = page_h, orient = orient),
               page_margins = page_mar(top = margin, bottom = margin, left = margin, right = margin,
                                       header = 0.5, footer = 0.5, gutter = 0),
               type = "nextPage")
}
blocks <- list()      # each block: list(orient, add = function(doc) doc, label)
add_block <- function(label, orient, add) blocks[[length(blocks) + 1]] <<- list(label = label, orient = orient, add = add)
heading <- function(doc, text) {
  body_add_fpar(doc, md_fpar(text, size = 14, bold = TRUE, after = 18, keep_with_next = TRUE))
}
add_notes <- function(doc, notes) {
  for (k in seq_along(notes)) doc <- body_add_fpar(doc, md_fpar(notes[k], size = size_note, before = if (k == 1) 6 else 2))
  doc
}
table_log <- data.frame(number = character(), title = character(), orientation = character(), rows = integer(),
                        part = character())
registry <- list()    # one entry per table, named by its number ("Table 1", ..., "Table S13")
# plain data of a registered table: cells, column heads and spanner labels without markup; cells
# hidden by a merge are emptied; csv = the table as written to the CSV file (the spanner label is
# merged into the column name, superscripts as Unicode characters, group-label rows kept as rows)
table_data <- function(ft, d) {
  k <- length(d$header)
  raw <- as.data.frame(setNames(d$df, paste0("c", seq_len(k))), stringsAsFactors = FALSE)
  hidden <- ft$body$spans$rows == 0 | ft$body$spans$columns == 0
  raw[hidden] <- ""
  span_lab <- if (length(d$spans)) d$spans[[length(d$spans)]] else rep("", k)
  if (length(d$spans) > 1) for (sp in rev(d$spans[-length(d$spans)])) {
    span_lab <- ifelse(nzchar(sp) & nzchar(span_lab), paste(sp, span_lab, sep = ": "), ifelse(nzchar(sp), sp, span_lab))
  }
  csv_head <- ifelse(nzchar(span_lab), paste0(csv_md(span_lab), ": ", csv_md(d$header)), csv_md(d$header))
  csv <- as.data.frame(lapply(raw, csv_md), stringsAsFactors = FALSE)
  names(csv) <- csv_head
  list(df = as.data.frame(lapply(raw, strip_md), stringsAsFactors = FALSE),
       header = strip_md(d$header), spans = lapply(d$spans, strip_md), rowtype = d$rowtype,
       bold = ft$body$styles$text$bold$data, csv = csv)
}
add_table <- function(number, title, ft, notes, orient = "portrait", part_heading = NULL) {
  part <- if (grepl("^Table S", number)) "supplement" else "main"
  table_log[nrow(table_log) + 1, ] <<- list(number, title, orient, nrow_part(ft, "body"), part)
  if (is.null(apa_last) || length(apa_last$header) != length(ft$col_keys)) stop("no apa_table() data for ", number)
  notes <- trimws(notes[nzchar(trimws(notes))])
  registry[[number]] <<- list(number = number, title = title, notes = notes, orient = orient, part = part,
                              ft = ft, data = table_data(ft, apa_last))
  apa_last <<- NULL
  if (part == "supplement") return(invisible(NULL))   # supplementary tables: supplement.qmd only
  add_block(number, orient, function(doc) {
    if (!is.null(part_heading)) doc <- heading(doc, part_heading)
    doc <- body_add_fpar(doc, md_fpar(number, bold = TRUE, after = 6, keep_with_next = TRUE))
    doc <- body_add_fpar(doc, md_fpar(title, italic = TRUE, after = 8, keep_with_next = TRUE))
    doc <- body_add_flextable(doc, ft, align = "left")
    add_notes(doc, notes)
  })
}
general_note <- function(...) paste0("*Note.* ", paste(...))
pending_note <- "Pending = the model was still being estimated when this document was generated."

# =====================================================================================
# Part 1: tables of the main text
# =====================================================================================

# ---- Table 1 ----------------------------------------------------------------------------------
# format of the submitted manuscript: grade levels in rows, boys and girls (n, % of the grade level,
# % of all boys or girls) and the total (n, % of the sample) in columns
t1 <- as.data.frame(tabs$descriptives$table1)
grade_cols <- setdiff(names(t1), "sex")
boys <- unlist(t1[as.character(t1$sex) == "boys", grade_cols])
girls <- unlist(t1[as.character(t1$sex) == "girls", grade_cols])
tot <- boys + girls
N <- sum(tot)
stopifnot(N == val("sample.students"), sum(boys) == val("sample.boys"), sum(girls) == val("sample.girls"))
t1_df <- data.frame(
  g = c(paste0(grade_cols, "^th^"), "Total"),
  bn = fint(c(boys, sum(boys))), bg = c(fpct(100 * boys / tot), fpct(100 * sum(boys) / N)), bb = c(fpct(100 * boys / sum(boys)), ""),
  gn = fint(c(girls, sum(girls))), gg = c(fpct(100 * girls / tot), fpct(100 * sum(girls) / N)), gi = c(fpct(100 * girls / sum(girls)), ""),
  tn = fint(c(tot, N)), tp = c(fpct(100 * tot / N), ""))
ft <- apa_table(t1_df, header = c("Grade level", "*n*", "% grade", "% boys", "*n*", "% grade", "% girls", "*n*", "% total"),
                widths = c(2.6, rep(1.5, 8)),
                span = list(c("", rep("Gender", 6), "", ""),
                            c("", rep("Boys", 3), rep("Girls", 3), rep("Total", 2))),
                rule_above = nrow(t1_df))
add_table("Table 1", "Sample Characteristics", ft,
          general_note(paste0("The analytic sample comprised *N* = ", fmt("sample.students"), " students in ",
                              fmt("sample.classes"), " classes of ", n_word(val("sample.schools")),
                              " schools. Grade levels 6 to 9 are the four grades of Czech lower-secondary school. ",
                              "% grade = percentage of boys or of girls among the students of the grade level; % boys and ",
                              "% girls = percentage of all boys or of all girls who were in the grade level; % total = ",
                              "percentage of the sample in the grade level. In the Total row, % grade is the percentage of ",
                              "boys or of girls in the sample.")),
          part_heading = "Part 1. Tables of the Main Text")

# ---- Table 2 ----------------------------------------------------------------------------------
var_labels <- c(grade_num = "Course grade", liking = "Liking", teacher = "Teacher relationship",
                importance = "Importance", difficulty = "Difficulty", bfi_ext = "Extraversion",
                bfi_agr = "Agreeableness", bfi_con = "Conscientiousness", bfi_est = "Emotional stability",
                bfi_int = "Intellect")
t2 <- as.data.frame(tabs$descriptives$table2)
t2$variable <- as.character(t2$variable)
t2_rows <- list(); t2_type <- character()
for (lv in c("student x subject", "student")) {
  d <- t2[t2$level == lv, ]
  t2_rows[[length(t2_rows) + 1]] <- data.frame(v = if (lv == "student") "Big Five scales (students)" else "Course grades and ratings (student-by-subject observations)",
                                               n = "", M = "", SD = "", sk = "")
  t2_type <- c(t2_type, "group")
  t2_rows[[length(t2_rows) + 1]] <- data.frame(v = unname(var_labels[d$variable]), n = fint(d$n), M = fnum(d$M),
                                               SD = fnum(d$SD), sk = fnum(d$skewness))
  t2_type <- c(t2_type, rep("item", nrow(d)))
}
t2_df <- do.call(rbind, t2_rows)
ft <- apa_table(t2_df, header = c("Variable", "*n*", "*M*", "*SD*", "Skewness"), widths = c(6.5, 1.5, 1.4, 1.4, 1.8),
                rowtype = t2_type)
add_table("Table 2", "Descriptive Statistics of the Study Variables", ft,
          general_note(paste0("For course grades and the four ratings, *n* is the number of student-by-subject ",
                              "observations in the 13 subjects; for the Big Five scales, *n* is the number of students. ",
                              "Course grades were reversed so that higher values indicate better achievement (1 = fail, 5 = best). ",
                              "The software recorded the ratings on a scale from 0 to 1; distance was reversed so that higher ",
                              "values indicate greater liking, size was square-root transformed, and all four ratings were ",
                              "linearly rescaled to the range from 1 to 5. The Big Five scale scores are the means of their ",
                              "items (possible range 1 to 5). *n* is lower for importance because a rating dimension on which ",
                              "a student gave the same value to every subject was treated as missing; this applied to the ",
                              "importance ratings of ", n_word(val("sample.students_no_importance")), " students (",
                              fmt("sample.rows_no_importance"), " observations).")))

# ---- Table 3 ----------------------------------------------------------------------------------
sc <- tabs$student_correlations
sv <- colnames(sc$r)
slab <- c(fem = "Gender", grd = "Grade level", ext = "Extraversion", agr = "Agreeableness",
          con = "Conscientiousness", est = "Emotional stability", int = "Intellect",
          grade = "Mean course grade", liking = "Mean liking", teacher = "Mean teacher relationship",
          importance = "Mean importance", difficulty = "Mean difficulty")
m3 <- matrix("", length(sv), length(sv))
for (i in seq_along(sv)) for (j in seq_len(i)) m3[i, j] <- if (i == j) "—" else fr(sc$r[i, j])
t3_df <- data.frame(Variable = paste0(seq_along(sv), ". ", slab[sv]), m3)
n_min <- min(sc$n)
n_imp <- if (n_min < sc$n_students) {
  low <- sv[diag(sc$n) < sc$n_students]
  paste0(" Correlations with ", paste(tolower(slab[low]), collapse = " and "), " are based on *n* = ", n_min,
         " students (pairwise deletion; see the note to Table 2).")
} else ""
ft <- apa_table(t3_df, header = c("Variable", as.character(seq_along(sv))),
                widths = c(4.6, rep(0.95, length(sv))))
add_table("Table 3", "Correlations Among Gender, Grade Level, the Big Five Traits, and Students' Mean Grades and Mean Ratings", ft,
          general_note(paste0("Pearson correlations among students, *N* = ", sc$n_students, ".", n_imp,
                              " Gender is coded 0.5 for girls and ", minus, "0.5 for boys, so that positive correlations ",
                              "indicate higher values for girls. Mean course grade = the student's mean, over the nine academic ",
                              "subjects, of the course grade (1 to 5, 5 = best) minus the mean of the subject. Mean ratings = the ",
                              "student's mean, over all rated subjects, of the rating minus the mean of the subject.")))

# ---- Table 4 (within-student and between-student correlations) --------------------------------
vca <- tabs$validity_correlations$academic
v5 <- c("Liking", "Teacher relationship", "Importance", "Difficulty", "Course grade")
m5 <- matrix("", 5, 5)
for (i in 1:5) for (j in 1:5) {
  m5[i, j] <- if (i > j) fr(vca$within[i, j]) else if (i < j) fr(vca$between[i, j]) else "—"
}
t5_df <- data.frame(Variable = paste0(1:5, ". ", v5), m5)
ft <- apa_table(t5_df, header = c("Variable", as.character(1:5)), widths = c(4.6, rep(1.6, 5)))
add_table("Table 4", "Within-Student and Between-Student Correlations Among the Ratings and Course Grades", ft,
          general_note(paste0("Correlations in the nine academic subjects (", fmt("sample.rows_grades"),
                              " student-by-subject observations of ", fmt("sample.students"), " students). ",
                              "The mean of each subject was subtracted from every variable first. Below the diagonal: ",
                              "within-student correlations of the deviations of each observation from the student's own mean. ",
                              "Above the diagonal: between-student correlations of the student means. Course grades on the ",
                              "1 to 5 scale (5 = best). Missing importance ratings were excluded pairwise.")))

# ---- Table 5 (average effects): compact layout ------------------------------------------------
# Predictors in rows (two lines each), outcomes as column spanners; under each outcome an estimate
# column (B [HPDI] over the standardized effect [HPDI]) and a Bayes-factor column (BF10 over BF01).
# Evidence is shown by bold type: BF10 bold = supported, BF01 bold = evidence for no effect.
mt <- as.data.frame(tabs$main_table_all)
mt <- mt[mt$model %in% primary_models & mt$scope == "average_all", ]
r2 <- as.data.frame(tabs$r2)
r2 <- r2[r2$subject == "Mean over subjects" & r2$model %in% primary_models, ]
fbf01 <- function(bf10) ifelse(is.na(bf10), "", ifelse(bf10 > 100, "< 0.01", fbf(1 / bf10)))
model_of <- function(o) if (o == "grades") primary_grades else paste0("main_", o)
t5_main <- data.frame(p = rep("", 2 * length(covars)))
t5_main$p[seq(1, by = 2, length.out = length(covars))] <- unname(predictor_labels[covars])
bold10 <- list(); bold01 <- list()     # row indices (body) of bold BF cells, by outcome
for (o in outcomes) {
  d <- mt[mt$model == model_of(o), ]
  d <- d[match(covars, d$predictor), ]
  ok <- !is.na(d$median)
  est <- bf <- character(2 * length(covars))
  l1 <- seq(1, by = 2, length.out = length(covars)); l2 <- l1 + 1
  est[l1] <- ifelse(ok, fest(d$median, d$lower95, d$upper95), "pending")
  est[l2] <- ifelse(ok, fest(d$es_median, d$es_lower, d$es_upper), "pending")
  bf[l1] <- ifelse(ok, fbf(d$bf10), "pending")
  bf[l2] <- ifelse(ok, fbf01(d$bf10), "pending")
  t5_main[[paste0(o, "_e")]] <- est
  t5_main[[paste0(o, "_b")]] <- bf
  bold10[[o]] <- l1[ok & d$decision == "supported"]
  bold01[[o]] <- l2[ok & d$decision == "evidence for no effect"]
}
r2_cell <- function(o, measure) {
  x <- r2[r2$model == model_of(o) & r2$measure == measure, ]
  if (nrow(x)) frci(x$median, x$lower95, x$upper95) else "pending"
}
t5_r2 <- data.frame(p = c("*R*², predictors", "*R*², predictors and clustering"))
for (o in outcomes) {
  t5_r2[[paste0(o, "_e")]] <- c(r2_cell(o, "R2_predictors"), r2_cell(o, "R2_with_clusters"))
  t5_r2[[paste0(o, "_b")]] <- t5_r2[[paste0(o, "_e")]]
}
t5_df <- rbind(t5_main, t5_r2)
n_main <- nrow(t5_main)
size_t5 <- 8.5
ft <- apa_table(t5_df, orient = "landscape",
                header = c("Predictor", rep(c("*B* [95% HPDI]\nStd. [95% HPDI]", "BF~10~\nBF~01~"), length(outcomes))),
                span = c("", rep(unname(outcome_labels[outcomes]), each = 2)),
                widths = c(4.4, rep(c(3.05, 1.0), length(outcomes))),
                size = size_t5, pad = 1.5, rule_above = n_main + 1)
for (k in seq_along(outcomes)) {
  j <- 2 * k
  for (i in n_main + 1:2) ft <- merge_at(ft, i = i, j = j:(j + 1), part = "body")
  if (length(bold10[[outcomes[k]]])) ft <- bold(ft, i = bold10[[outcomes[k]]], j = j + 1, part = "body")
  if (length(bold01[[outcomes[k]]])) ft <- bold(ft, i = bold01[[outcomes[k]]], j = j + 1, part = "body")
}
# the two lines of a predictor belong together: extra space above line 1, none above line 2
ft <- padding(ft, i = seq(1, by = 2, length.out = length(covars)), padding.top = 4, part = "body")
ft <- padding(ft, i = seq(2, by = 2, length.out = length(covars)), padding.top = 0, part = "body")
ft <- padding(ft, i = n_main + 1, padding.top = 4, part = "body")
grade_prior_text <- if (primary_grades == "s8_grades") {
  "The model for course grades uses priors rescaled to the latent scale (Supplementary Table S11 gives the model with the priors of the ratings)."
} else {
  "The model for course grades uses the priors of the ratings (Supplementary Table S11 gives the model with priors rescaled to the latent scale)."
}
add_table("Table 5", "Average Effects of Gender, Grade Level, and the Big Five Traits on Course Grades and the Four Ratings", ft,
          general_note(
            "For each predictor, the first line gives *B*, the posterior median of the average effect, that is, the unweighted",
            "mean of the subject-specific effects over the 13 subjects (nine academic subjects for course grades), with its 95%",
            "highest posterior density interval (HPDI), and BF~10~; the second line gives the standardized effect (Std.) with its",
            "95% HPDI, and BF~01~. Gender is coded so that *B* is the difference between girls and boys; grade level is the change",
            "per school year, and each personality trait the change per standard deviation of the trait. The ratings are on their",
            "1 to 5 scale. Course grades were analysed with a cumulative probit model; their coefficients are on the latent scale,",
            "whose residual standard deviation is fixed at 1.", grade_prior_text,
            "BF~10~ = Savage–Dickey Bayes factor of the average effect against zero; values above 100 are shown as > 100.",
            "BF~01~ = 1/BF~10~, the evidence for no effect; values below 0.01 are shown as < 0.01.",
            "A bold BF~10~ marks a supported effect (the 95% HPDI excludes zero and BF~10~ > 3), and a bold BF~01~ marks evidence",
            "for no effect (BF~10~ < 1/3); results with neither Bayes factor in bold are inconclusive.",
            "Standardized effect = for the ratings, *B* divided by the pooled within-subject standard deviation of the rating",
            "(for gender, a standardized mean difference); for course grades, *B* in standard deviations of the latent variable",
            "(*B* divided by the square root of 1 plus the variances of the student, class, and class × subject intercepts).",
            "*R*² = proportion of variance explained by the seven predictors, and by the predictors together with the student,",
            "class, and class × subject intercepts (clustering), computed for each subject and averaged over subjects; posterior",
            "median [95% HPDI].",
            "The standard deviations of the effects across subjects are in Supplementary Table S10 and the effects on the",
            "probability of the top grade in Supplementary Table S11."),
          orient = "landscape")

# =====================================================================================
# Part 2: figures
# =====================================================================================
fn <- as.data.frame(tabs$figure_notes)
fig_title <- function(name) fn$title[fn$figure == name]
fig_note <- function(name) bf_md(fn$note[fn$figure == name])
png_dim <- function(file) {   # width and height in pixels from the PNG header
  con <- file(file, "rb"); on.exit(close(con))
  h <- readBin(con, "raw", 24)
  c(w = sum(as.integer(h[17:20]) * 256^(3:0)), h = sum(as.integer(h[21:24]) * 256^(3:0)))
}
figures <- list()    # one entry per figure, named by its number ("Figure 2", ..., "Figure S6")
register_figure <- function(number, name, title, note) {
  figures[[number]] <<- list(number = number, name = name, title = title, note = note,
                             part = if (grepl("^Figure S", number)) "supplement" else "main")
}
add_figure <- function(number, name, width_in, part_heading = NULL) {
  file <- file.path("output/figures/png", paste0(name, ".png"))
  register_figure(number, name, fig_title(name), general_note(fig_note(name)))
  add_block(number, "portrait", function(doc) {
    if (!is.null(part_heading)) doc <- heading(doc, part_heading)
    doc <- body_add_fpar(doc, md_fpar(number, bold = TRUE, after = 6, keep_with_next = TRUE))
    doc <- body_add_fpar(doc, md_fpar(fig_title(name), italic = TRUE, after = 8, keep_with_next = TRUE))
    if (file.exists(file)) {
      d <- png_dim(file)
      doc <- body_add_fpar(doc, fpar(external_img(file, width = width_in, height = width_in * d[["h"]] / d[["w"]]),
                                     fp_p = fp_par(keep_with_next = TRUE)))
    } else {
      doc <- body_add_fpar(doc, md_fpar(paste0("[Figure file ", file, " not found: run R/03_outputs.R.]")))
    }
    add_notes(doc, general_note(fig_note(name)))
  })
}
add_figure("Figure 2", "variance_decomposition", text_width[["portrait"]], part_heading = "Part 2. Figure Titles and Notes")
add_figure("Figure 3", "avg", text_width[["portrait"]])
add_figure("Figure 4", "hpd", 5.2)
fig_number_remark <- paste("Figure 1 (the IVM tool) is unchanged. If the conceptual figure proposed for the",
                           "Introduction is adopted, it becomes Figure 2 and Figures 2 to 4 of this document become Figures 3 to 5.")

# ---- Supplementary figures (supplement.qmd only; SVG files in output/figures/) ----------------
register_figure("Figure S1", "sd_prior_posterior", fig_title("sd_prior_posterior"),
                general_note(fig_note("sd_prior_posterior")))
ppc_files <- c(grades = "course grades", liking = "liking", teacher = "teacher relationship",
               importance = "importance", difficulty = "difficulty")
for (k in seq_along(ppc_files)) {
  o <- names(ppc_files)[k]
  note <- if (o == "grades") {
    general_note(
      "The observed distribution of course grades in each of the nine academic subjects is compared with distributions",
      "replicated from the posterior of the model. Bars (y) show the observed proportions of the four grade categories (Czech",
      "grades 4 and 5 merged); points and vertical lines (y~rep~) show the median and the 95% interval of the proportions",
      "in 100 replications.")
  } else {
    general_note(paste0(
      "The observed distribution of the ", ppc_files[[k]], " ratings in each subject is compared with distributions ",
      "replicated from the posterior of the model: densities on the 1 to 5 range from 40 replications. ",
      "Replicated values outside this range, which the linear model can produce, are not shown."))
  }
  register_figure(paste0("Figure S", k + 1), paste0("ppc_", o),
                  paste("Posterior Predictive Check of the Model for", tools::toTitleCase(ppc_files[[k]])), note)
}

# =====================================================================================
# Part 3: supplementary tables
# =====================================================================================

# ---- S1 ---------------------------------------------------------------------------------------
dbs <- as.data.frame(tabs$desc_by_subject)
cell_dbs <- function(o, s, what) { d <- dbs[dbs$outcome == o & dbs$subject == s, ]; if (nrow(d)) d[[what]] else NA }
n_same <- all(sapply(subjects_all, function(s) length(unique(sapply(c("grades", "liking", "teacher", "difficulty"),
                                                                    cell_dbs, s = s, what = "n"))) == 1))
s1_df <- data.frame(Subject = unname(subject_labels[subjects_all]))
for (o in outcomes) {
  if (o == "grades" || !n_same) s1_df[[paste0(o, "_n")]] <- fint(sapply(subjects_all, cell_dbs, o = o, what = "n"))
  if (o == "importance" && n_same) s1_df[["importance_n"]] <- fint(sapply(subjects_all, cell_dbs, o = o, what = "n"))
  s1_df[[paste0(o, "_m")]] <- fnum(sapply(subjects_all, cell_dbs, o = o, what = "mean"))
  s1_df[[paste0(o, "_sd")]] <- fnum(sapply(subjects_all, cell_dbs, o = o, what = "sd"))
  if (o == "grades") s1_df[["grades_top"]] <- fpct(100 * sapply(subjects_all, cell_dbs, o = "grades", what = "top"))
}
s1_head <- sub("^.*_(n|m|sd|top)$", "\\1", names(s1_df)[-1])
s1_head <- c("Subject", c(n = "*n*", m = "*M*", sd = "*SD*", top = "% top")[s1_head])
s1_span <- c("", unname(outcome_labels[sub("_(n|m|sd|top)$", "", names(s1_df)[-1])]))
if (n_same) s1_span[2] <- ""   # the n column serves grades, liking, teacher relationship and difficulty
ft <- apa_table(s1_df, orient = "landscape", header = s1_head, span = s1_span,
                widths = c(5.2, ifelse(s1_head[-1] == "*n*", 1.2, ifelse(s1_head[-1] == "% top", 1.3, 1.1))))
add_table("Table S1", "Descriptive Statistics of Course Grades and the Four Ratings by Subject", ft,
          general_note(paste0(
            "*n* = number of student-by-subject observations",
            if (n_same) " (the same for course grades, liking, teacher relationship, and difficulty; importance has its own column)" else "",
            ". Course grades on the 1 to 5 scale with higher values indicating better achievement (5 = best); % top = percentage of ",
            "students with the top grade (Czech grade 1). Ratings on the 1 to 5 scale. *n* is lower for importance because ",
            "importance ratings without any variation across a student's subjects were treated as missing. Course grades in ",
            "Music, Art, Physical Education, and Information and Computer Technology were not modelled because nearly all ",
            "students received the top grade.")),
          orient = "landscape")

# ---- S2 ---------------------------------------------------------------------------------------
ms <- as.data.frame(tabs$model_status)
dg <- as.data.frame(tabs$diagnostics)
fmt_iter <- function(chains, it) {
  x <- as.numeric(regmatches(it, gregexpr("[0-9]+", it))[[1]])
  if (length(x) != 2 || is.na(chains)) return("")
  paste0(chains, " × (", fint(x[1]), " + ", fint(x[2]), ")")
}
diag_row <- function(name, label) {
  d <- dg[dg$model == name, ]
  if (nrow(d) == 0) return(data.frame(m = label, it = "pending", rh = "pending", eb = "pending", et = "pending",
                                      ec = "pending", dv = "pending", ok = "pending"))
  data.frame(m = label, it = fmt_iter(d$chains, d$iterations), rh = fnum(d$max_rhat, 3),
             eb = fint(d$min_ess_bulk_reported), et = fint(d$min_ess_tail_reported),
             ec = paste0(fint(d$sd_class_ess_bulk), " / ", fint(d$sd_class_ess_tail)),
             dv = fint(d$divergences), ok = d$accepted)
}
# model list per outcome group, in the order of the sensitivity table
model_groups <- function(include_validity = FALSE) {
  g <- list()
  gm <- ms[ms$outcome == "grades" & !grepl("validity", ms$variant), ]
  for (b in block_order) {
    d <- gm[grade_block(gm$variant) == b, ]
    d <- d[order(match(d$variant, c("main", "s8", "s1", "s2", "s8s2", "s3", "s8s3", "s7", "s8s7"))), ]
    g[[grade_block_label[[b]]]] <- d
  }
  for (o in rating_outcomes) {
    d <- ms[ms$outcome == o, ]
    g[[outcome_labels[[o]]]] <- d[order(match(d$variant, c("main", "s2", "s3", "s4", "s5", "s7", "s9a", "s9b"))), ]
  }
  if (include_validity) {
    d <- ms[grepl("validity", ms$variant), ]
    g[["Validity model of course grades"]] <- d[order(match(d$variant, c("validity", "s9a_validity", "s9b_validity"))), ]
  }
  g
}
s2_rows <- list(); s2_type <- character()
for (gname in names(mg <- model_groups(TRUE))) {
  s2_rows[[length(s2_rows) + 1]] <- data.frame(m = gname, it = "", rh = "", eb = "", et = "", ec = "", dv = "", ok = "")
  s2_type <- c(s2_type, "group")
  for (k in seq_len(nrow(mg[[gname]]))) {
    s2_rows[[length(s2_rows) + 1]] <- diag_row(mg[[gname]]$name[k], unname(variant_labels[mg[[gname]]$variant[k]]))
    s2_type <- c(s2_type, "item")
  }
}
s2_df <- do.call(rbind, s2_rows)
s2_pending <- any(s2_df$it == "pending")
ft <- apa_table(s2_df, orient = "landscape",
                header = c("Model", "Chains × (warm-up + sampling iterations)", "Maximum R-hat", "Minimum bulk ESS",
                           "Minimum tail ESS", "ESS of the *SD* of class intercepts (bulk / tail)", "Divergent transitions",
                           "Criteria met"),
                widths = c(7.2, 3.2, 1.7, 1.7, 1.7, 2.6, 1.8, 1.5), rowtype = s2_type)
add_table("Table S2", "Convergence Diagnostics of the Models", ft,
          general_note(
            "Each model was sampled with the number of chains shown, each with the stated numbers of warm-up and sampling",
            "iterations. Maximum R-hat over all parameters of the model; minimum bulk and tail effective sample size (ESS) over",
            "the reported quantities (average effects, subject-specific effects, standard deviations of the effects across subjects,",
            "and standard deviations of the student and class × subject intercepts). A model met the convergence criteria",
            "when the maximum R-hat was below 1.01, there were no divergent transitions, the bulk and tail ESS of every reported",
            "quantity were at least 1,000, and those of the standard deviation of the class intercepts, a nuisance parameter close",
            "to zero, were at least 400. A model with divergent transitions was re-estimated once with a higher target acceptance",
            "rate (0.99 instead of 0.95); a model that missed the criteria was re-estimated once with longer chains and is otherwise",
            "reported and marked in Table S5. The model variants are described in the note to Table S5.",
            if (s2_pending) pending_note else ""),
          orient = "landscape")

# ---- S3 ---------------------------------------------------------------------------------------
vt <- as.data.frame(tabs$validity)
s3_avail <- !is.null(tabs$validity) && nrow(vt) > 0
vw <- paste0(rating_outcomes, "_w"); vb <- paste0(rating_outcomes, "_b")
s3_cell <- function(p) {
  d <- vt[vt$predictor == p & vt$scope != "subject", ]
  if (!s3_avail || nrow(d) == 0) return(data.frame(B = "pending", BF = "pending", Ev = "pending", R = ""))
  sub_d <- vt[vt$predictor == p & vt$scope == "subject", ]
  data.frame(B = fest(d$median, d$lower95, d$upper95), BF = fbf(d$bf10), Ev = dec_label(d$decision, d$lower95, d$upper95),
             R = if (nrow(sub_d)) paste(fnum(min(sub_d$median)), "to", fnum(max(sub_d$median))) else "")
}
s3_rows <- list(); s3_type <- character()
for (grp in list(list("Within-student components (average over the nine subjects)", vw, rating_labels),
                 list("Between-student components", vb, rating_labels),
                 list("Covariates", covars, predictor_labels))) {
  s3_rows[[length(s3_rows) + 1]] <- data.frame(t = grp[[1]], B = "", BF = "", Ev = "", R = ""); s3_type <- c(s3_type, "group")
  for (p in grp[[2]]) {
    lab <- grp[[3]][[sub("_[wb]$", "", p)]]
    s3_rows[[length(s3_rows) + 1]] <- cbind(data.frame(t = lab), s3_cell(p)); s3_type <- c(s3_type, "item")
  }
}
s3_df <- do.call(rbind, s3_rows)
n_val <- tabs$s9_validity$n_obs[tabs$s9_validity$model == "main_validity"][1]
ft <- apa_table(s3_df, header = c("Term", "*B* [95% HPDI]", "BF~10~", "Evidence", "Range of subject-specific *B*"),
                widths = c(4.4, 3.2, 1.3, 3.6, 2.6), rowtype = s3_type, size = 10)
add_table("Table S3", "Course Grades Regressed on the Within-Student and Between-Student Components of the Ratings", ft,
          c(general_note(paste0(
            "Cumulative probit model of course grades in the nine academic subjects (", fint(n_val), " student-by-subject ",
            "observations with all four ratings); coefficients are on the latent scale, per rating point (ratings on the 1 to 5 ",
            "scale). The model also contains the seven predictors of the main models and random intercepts for students, ",
            "classes, and class × subject. Within-student component = the rating minus the student's mean rating, after the ",
            "subject means were removed; its coefficient varies across subjects, and *B* is the unweighted mean of the ",
            "subject-specific coefficients over the nine subjects. Range of subject-specific *B* = smallest and largest ",
            "posterior median of the subject-specific coefficients. Between-student component = the student's mean rating; ",
            "the coefficients of the between-student components and of the covariates do not vary across subjects, and their ",
            "Bayes factors use their normal(0, 0.5) prior. *B* = posterior median with 95% highest posterior density interval ",
            "(HPDI); BF~10~ = Savage–Dickey Bayes factor against zero. ", ev_rule)),
            mark_a_note))

# ---- S4 ---------------------------------------------------------------------------------------
gg <- as.data.frame(tabs$gender_gap)
gg$subject <- as.character(gg$subject)
schools <- sort(unique(gg$school))
s4_rows <- list(); s4_type <- character()
for (o in c("liking", "importance")) {
  s4_rows[[length(s4_rows) + 1]] <- as.data.frame(as.list(setNames(c(outcome_labels[[o]], rep("", length(schools))), c("s", schools))),
                                                  check.names = FALSE)
  s4_type <- c(s4_type, "group")
  d <- gg[gg$outcome == o, ]
  rows <- data.frame(s = unname(subject_labels[subjects_all]), check.names = FALSE)
  for (sc_ in schools) {
    x <- d[d$school == sc_, ]
    x <- x[match(subjects_all, x$subject), ]
    rows[[sc_]] <- ifelse(is.na(x$gap), "—", paste0(fnum(x$gap), " (", x$n_girls, "/", x$n_boys, ")"))
  }
  s4_rows[[length(s4_rows) + 1]] <- rows; s4_type <- c(s4_type, rep("item", nrow(rows)))
}
s4_df <- do.call(rbind, s4_rows)
ft <- apa_table(s4_df, header = c("Subject", schools), widths = c(6, rep(3, length(schools))), rowtype = s4_type)
add_table("Table S4", "Differences Between Girls and Boys in Liking and Importance by School and Subject", ft,
          general_note(
            "Difference between the raw means of girls and boys (girls minus boys) on the 1 to 5 scale; in parentheses the",
            "numbers of girls and boys. Dashes indicate that the subject was not taught or not rated in that school.",
            "Descriptive values; differences based on small groups are unstable."))

# ---- S5 ---------------------------------------------------------------------------------------
sens <- as.data.frame(tabs$sensitivity)
not_accepted <- dg$model[dg$accepted == "no"]
s5_cell <- function(name) {
  d <- sens[sens$name == name, ]
  d <- d[match(covars, d$predictor), ]
  if (status_of(name) != "available" || all(is.na(d$median))) return(rep("pending", 7))
  paste0(fest(d$median, d$lower95, d$upper95), "\n", fbf(d$bf10), ", ", dec_label(d$decision, d$lower95, d$upper95, codes = TRUE))
}
s5_rows <- list(); s5_type <- character(); s5_dagger <- FALSE; s5_pending <- FALSE
for (gname in names(mg <- model_groups(FALSE))) {
  s5_rows[[length(s5_rows) + 1]] <- as.data.frame(as.list(setNames(c(gname, rep("", 7)), c("v", covars))))
  s5_type <- c(s5_type, "group")
  for (k in seq_len(nrow(mg[[gname]]))) {
    nm <- mg[[gname]]$name[k]
    if (!nm %in% sens$name) next
    lab <- unname(variant_labels[mg[[gname]]$variant[k]])
    if (nm %in% not_accepted && status_of(nm) == "available") { lab <- paste0(lab, "†"); s5_dagger <- TRUE }
    cells <- s5_cell(nm)
    if (all(cells == "pending")) s5_pending <- TRUE
    s5_rows[[length(s5_rows) + 1]] <- as.data.frame(as.list(setNames(c(lab, cells), c("v", covars))))
    s5_type <- c(s5_type, "item")
  }
}
s5_df <- do.call(rbind, s5_rows)
ft <- apa_table(s5_df, orient = "landscape", header = c("Model", unname(predictor_labels[covars])),
                widths = c(4.1, rep(2.95, 7)), rowtype = s5_type, size = 9, pad = 1.5)
add_table("Table S5", "Average Effects in the Sensitivity Analyses", ft,
          c(general_note(
            "First line of each cell: posterior median of the average effect (unweighted mean of the subject-specific effects)",
            "with its 95% highest posterior density interval (HPDI). Second line: BF~10~ and evidence label (S = supported,",
            "I = inconclusive, N = evidence for no effect).", ev_rule, "Each variant changes one assumption of the main model",
            "of the same outcome. Course grades are shown in two blocks: priors as for the ratings (slopes normal(0, 0.5), standard",
            "deviations of the effects across subjects half-normal(0, 0.3), other standard deviations half-normal(0, 1)) and priors",
            "rescaled to the latent scale (every scale prior doubled: slopes normal(0, 1), standard deviations of the effects across",
            "subjects half-normal(0, 0.6), other standard deviations half-normal(0, 2)). Linear model for grades = course grades on",
            "the 1 to 5 scale analysed with a Gaussian model in the nine academic subjects. Wider prior for differences between",
            "subjects = prior of the standard deviations of the effects across subjects widened to half-normal(0, 0.5) (with the",
            "rescaled priors: half-normal(0, 1.0)); the Bayes factors use this prior. Added student × subject-domain intercept =",
            "an additional random intercept for each student in each of four subject domains (languages; mathematics, science, and information technology;",
            "humanities; arts and physical education). Ratings at 1 and 5 treated as censored = censored Gaussian model.",
            "Gender difference varying across class × subject = the gender effect also varies across combinations of class",
            "and subject. School added as predictor = school as a fixed effect. Ratings at the starting value of their control",
            "excluded = importance, teacher relationship, and difficulty ratings stored at the starting value of their control set",
            "to missing, and liking only where none of the four controls of the subject had been moved (Table S7); as above, and",
            "liking excluded at distance 0 = additionally every liking rating at distance 0, which is also the highest possible",
            "liking. The two analyses of ratings at the starting value were added after the results had been seen.",
            if (s5_pending) pending_note else ""),
            mark_a_note,
            if (s5_dagger) "† The model narrowly missed the convergence criteria (Table S2); its estimates are shown for completeness." else NULL),
          orient = "landscape")

# ---- S6 ---------------------------------------------------------------------------------------
s6 <- as.data.frame(tabs$s6)
s6 <- s6[s6$scope == "average_all" & s6$model %in% primary_models, ]
s6_rows <- list(); s6_type <- character()
for (o in outcomes) {
  model <- if (o == "grades") primary_grades else paste0("main_", o)
  d <- s6[s6$model == model, ]
  sb <- sapply(c("half", "same", "double"), function(l) d$s_b_alt[d$s6_level == l][1])
  s6_rows[[length(s6_rows) + 1]] <- data.frame(p = paste0(outcome_labels[[o]], " (prior SDs ", paste(as.character(sb), collapse = ", "), ")"),
                                               h = "", s = "", d = "")
  s6_type <- c(s6_type, "group")
  cell <- function(p, l) { x <- d$bf10[d$predictor == p & d$s6_level == l]; if (length(x)) fbf(x[1]) else "pending" }
  s6_rows[[length(s6_rows) + 1]] <- data.frame(p = unname(predictor_labels[covars]), h = sapply(covars, cell, l = "half"),
                                               s = sapply(covars, cell, l = "same"), d = sapply(covars, cell, l = "double"))
  s6_type <- c(s6_type, rep("item", 7))
}
s6_df <- do.call(rbind, s6_rows)
sb_r <- format(unique(s6$s_b_alt[s6$model != primary_grades & s6$s6_level == "same"]), trim = TRUE)
sb_g <- format(unique(s6$s_b_alt[s6$model == primary_grades & s6$s6_level == "same"]), trim = TRUE)
ft <- apa_table(s6_df, header = c("Predictor", "Half", "Same", "Double"), widths = c(6.4, 2.2, 2.2, 2.2),
                span = c("", rep("Prior *SD* of the slopes", 3)), rowtype = s6_type)
add_table("Table S6", "Bayes Factors of the Average Effects Under Three Prior Standard Deviations", ft,
          general_note(paste0(
            "BF~10~ of the average effects in the main models under a normal prior on the slopes whose standard deviation (SD) ",
            "is half, equal to, and double the SD of the prior used in the model (", sb_r, " for the ratings and ", sb_g,
            " for course grades; the three SDs are given for each outcome). The Bayes factors were computed analytically ",
            "without refitting: the prior of the average effect was approximated by a normal distribution with variance ",
            "*s*~b~² + *s*~τ~²/*K* (*s*~b~ = prior SD of the slopes, *s*~τ~ = SD of the effects across subjects, ",
            "*K* = number of subjects) and the posterior by a normal distribution; the likelihood was recovered by removing the ",
            "prior precision and combined with each alternative prior. The column Same approximately reproduces BF~10~ in ",
            "Table 5. Values above 100 are shown as > 100.")))

# ---- S7 ---------------------------------------------------------------------------------------
rm9 <- as.data.frame(tabs$s9_removed)
rm9 <- rm9[match(c(subjects_all, "Total"), rm9$subject), ]
cnt <- function(k) paste0(fint(rm9[[k]]), " (", fpct(rm9[[paste0("pct_", k)]]), ")")
s7_df <- data.frame(s = unname(subject_labels[rm9$subject]), n = fint(rm9$n_rows), imp = cnt("importance"),
                    tea = cnt("teacher"), dif = cnt("difficulty"), l1 = cnt("liking_s9a"), l2 = cnt("liking_s9b"))
ft <- apa_table(s7_df, header = c("Subject", "*n*", "Importance", "Teacher relationship", "Difficulty",
                                  "Subject not touched", "Distance 0"),
                span = c("", "", rep("", 3), "Liking", "Liking"),
                widths = c(4.4, 1.3, 2.1, 2.1, 2.1, 2.1, 2.1), rule_above = nrow(s7_df))
add_table("Table S7", "Ratings Stored at the Starting Value of a Control, by Subject", ft,
          general_note(
            "Number of ratings stored at the starting value of the control that records them, with the percentage of the",
            "non-missing ratings of that outcome in the subject in parentheses. *n* = student-by-subject observations. Controls",
            "and their starting values on the 0 to 1 scale recorded by the software: size 0.189 (importance), temperature 0.5",
            "(teacher relationship), weight 0.5 (difficulty), and distance 0 (liking). The software stores the starting value of a",
            "control that the student did not move, so a stored starting value may be a non-response. Liking, subject not touched",
            "= distance at 0 and all three other controls at their starting values. Liking, distance 0 = every liking rating at",
            "distance 0, which is also the highest possible liking."))

# ---- S8 ---------------------------------------------------------------------------------------
dm <- as.data.frame(tabs$s9_default_models)
dm_models <- c("def_importance", "def_importance_excl5", "def_teacher", "def_difficulty", "dist0")
dm_models <- dm_models[dm_models %in% dm$model]
dm_head <- c(def_importance = "Size (importance)", def_importance_excl5 = "Size (importance), five students excluded",
             def_teacher = "Temperature (teacher relationship)", def_difficulty = "Weight (difficulty)",
             dist0 = "Distance 0 (liking)")[dm_models]
singular <- sapply(dm_models, function(m) any(dm$singular[dm$model == m]))
dm_head[singular] <- paste0(dm_head[singular], "^a^")
s8_df <- data.frame(p = c(unname(predictor_labels[covars]), "*n* observations", "*n* at the starting value",
                          "*N* students", "*SD* of student intercepts", "*SD* of subject intercepts"))
for (m in dm_models) {
  d <- dm[dm$model == m, ]
  x <- d[match(covars, d$term), ]
  s8_df[[m]] <- c(fest(x$OR, x$OR_lower, x$OR_upper), fint(d$n_rows[1]), fint(d$n_events[1]), fint(d$n_students[1]),
                  fnum(d$sd_student[1]), fnum(d$sd_subject[1]))
}
ft <- apa_table(s8_df, orient = "landscape", header = c("Predictor", unname(dm_head)),
                widths = c(4.6, rep(3.3, length(dm_models))), rule_above = 8)
add_table("Table S8", "Predictors of Leaving a Control at Its Starting Value", ft,
          c(general_note(
            "Odds ratios with 95% Wald confidence intervals from logistic mixed models of whether the control was left at its",
            "starting value, with random intercepts for students and subjects, fitted to the student-by-subject observations of",
            "the analytic sample. Predictors coded as in Table 5: gender as girls minus boys, grade level per school year, and each",
            "personality trait per standard deviation. The second column repeats the model for size without the five students",
            "whose importance ratings did not vary across subjects (see the note to Table 2). The standard deviations of the",
            "intercepts are on the logit scale. Starting values as in Table S7."),
            if (any(singular)) "^a^ Singular fit: the standard deviation of the subject intercepts was estimated at zero." else NULL),
          orient = "landscape")

# ---- S9 ---------------------------------------------------------------------------------------
s9v <- as.data.frame(tabs$s9_validity)
s9n <- as.data.frame(tabs$s9_n)
s9_models <- c("main_validity", "s9a_validity", "s9b_validity")
s9_lab <- c(main_validity = "Main model", s9a_validity = "Ratings at the starting value of their control excluded",
            s9b_validity = "As above, and liking excluded at distance 0")
s9_nobs <- sapply(s9_models, function(m) {
  x <- s9v$n_obs[s9v$model == m]
  if (length(x) == 0) x <- s9n$n_obs[s9n$model == m]
  if (length(x) == 0 || is.na(x[1])) NA else x[1]
})
s9_head <- paste0(s9_lab, ifelse(is.na(s9_nobs), " (*n* pending)", paste0(" (*n* = ", fint(s9_nobs), ")")))
s9_rows <- list(); s9_type <- character(); s9_pending <- FALSE
for (grp in list(list("Within-student components (average over the nine subjects)", vw),
                 list("Between-student components", vb))) {
  s9_rows[[length(s9_rows) + 1]] <- data.frame(t = grp[[1]], a = "", b = "", c = ""); s9_type <- c(s9_type, "group")
  for (p in grp[[2]]) {
    cells <- sapply(s9_models, function(m) {
      x <- s9v[s9v$model == m & s9v$predictor == p, ]
      if (nrow(x) == 0 || status_of(m) != "available") { s9_pending <<- TRUE; "pending" } else fest(x$median, x$lower95, x$upper95)
    })
    s9_rows[[length(s9_rows) + 1]] <- data.frame(t = rating_labels[[sub("_[wb]$", "", p)]], a = cells[1], b = cells[2], c = cells[3])
    s9_type <- c(s9_type, "item")
  }
}
s9_df <- do.call(rbind, s9_rows)
ft <- apa_table(s9_df, header = c("Component", s9_head), widths = c(4.3, 3.9, 3.9, 3.9), rowtype = s9_type)
add_table("Table S9", "Validity Model After Excluding Ratings at the Starting Value of a Control", ft,
          general_note(
            "Posterior median [95% highest posterior density interval] of the coefficients of the within-student and",
            "between-student components of the four ratings in the model of course grades of Table S3 (latent probit scale, per",
            "rating point). Main model = Table S3. In the two other models the ratings were set to missing as described in the",
            "note to Table S5 and the within-student and between-student components were recomputed from the remaining ratings;",
            "an observation drops out when any of its four ratings is missing. *n* = student-by-subject observations.",
            if (s9_pending) pending_note else ""))

# ---- S10 --------------------------------------------------------------------------------------
pp <- as.data.frame(tabs$prior_posterior)
pp <- pp[pp$model %in% primary_models, ]
type_labels <- c("slope SD across subjects" = "*SD* of the effect across subjects",
                 "intercept SD" = "*SD* of the intercepts", "residual SD" = "Residual *SD* by subject")
term_labels <- c(student = "Student", class = "Class", class_subject = "Class × subject")
s10_rows <- list(); s10_type <- character(); s10_indent <- numeric()
for (o in outcomes) {
  model <- if (o == "grades") primary_grades else paste0("main_", o)
  d <- pp[pp$model == model, ]
  s10_rows[[length(s10_rows) + 1]] <- data.frame(p = outcome_labels[[o]], a = "", b = "")
  s10_type <- c(s10_type, "group"); s10_indent <- c(s10_indent, 0)
  for (ty in names(type_labels)) {
    x <- d[d$type == ty, ]
    if (nrow(x) == 0) next
    x <- switch(ty, "slope SD across subjects" = x[order(match(x$term, covars)), ],
                "intercept SD" = x[order(match(x$term, names(term_labels))), ],
                x[order(match(x$term, subjects_all)), ])
    lab <- switch(ty, "slope SD across subjects" = predictor_labels[x$term], "intercept SD" = term_labels[x$term],
                  subject_labels[x$term])
    s10_rows[[length(s10_rows) + 1]] <- data.frame(p = type_labels[[ty]], a = "", b = "")
    s10_type <- c(s10_type, "sub"); s10_indent <- c(s10_indent, 1)
    s10_rows[[length(s10_rows) + 1]] <- data.frame(p = unname(lab), a = fest(x$median, x$lower95, x$upper95),
                                                   b = fest(x$prior_median, x$prior_lower, x$prior_upper))
    s10_type <- c(s10_type, rep("item", nrow(x))); s10_indent <- c(s10_indent, rep(2, nrow(x)))
  }
}
s10_df <- do.call(rbind, s10_rows)
ft <- apa_table(s10_df, header = c("Parameter", "Posterior: median [95% HPDI]", "Prior: median [central 95% range]"),
                widths = c(6.6, 4.2, 4.2), rowtype = s10_type, indent = s10_indent)
grade_sd_prior <- if (primary_grades == "s8_grades") {
  "for course grades (priors rescaled to the latent scale), half-normal(0, 0.6) for the SDs of the effects and half-normal(0, 2) for the SDs of the intercepts"
} else "the same for course grades"
add_table("Table S10", "Standard Deviations of the Effects Across Subjects and of the Intercepts: Posterior and Prior", ft,
          general_note(paste0(
            "Main models. HPDI = highest posterior density interval. Priors: for the ratings, half-normal(0, 0.3) for the ",
            "standard deviations (SDs) of the effects across subjects, half-normal(0, 1) for the SDs of the student, class, and ",
            "class × subject intercepts, and normal(0, 1) for the coefficients of the log residual SD, which gives each ",
            "residual SD a lognormal(0, 1) prior; ", grade_sd_prior, ". Course grades have no residual SD because the ",
            "residual SD of the latent variable is fixed at 1.")))

# ---- S11 --------------------------------------------------------------------------------------
gc <- as.data.frame(tabs$grades_comparison)
gc_cells <- function(m, ptop = FALSE) {
  d <- gc[gc$model == m, ]
  d <- d[match(covars, d$predictor), ]
  if (status_of(m) != "available" || all(is.na(d$median))) {
    out <- data.frame(B = rep("pending", 7), BF = "pending", Ev = "pending")
    if (ptop) out$Pt <- "pending"
    return(out)
  }
  out <- data.frame(B = fest(d$median, d$lower95, d$upper95), BF = fbf(d$bf10), Ev = dec_label(d$decision, d$lower95, d$upper95))
  if (ptop) out$Pt <- fest(100 * d$ptop_median, 100 * d$ptop_lower, 100 * d$ptop_upper, 1)
  out
}
gfreq <- gc[match(covars, gc$predictor), ]
s11_df <- cbind(data.frame(p = unname(predictor_labels[covars])), gc_cells(primary_grades, ptop = TRUE),
                gc_cells(alternative_grades), data.frame(f = paste0(fnum(gfreq$clmm_estimate), " (", fnum(gfreq$clmm_z), ")")))
block_name <- c(s8_grades = "Priors rescaled to the latent scale", main_grades = "Priors as for the ratings")
ft <- apa_table(s11_df, orient = "landscape",
                header = c("Predictor", "*B* [95% HPDI]", "BF~10~", "Evidence", "Change in probability of the top grade, pp [95% HPDI]",
                           "*B* [95% HPDI]", "BF~10~", "Evidence", "Estimate (*z*)"),
                span = c("", rep(paste(block_name[[primary_grades]], "(primary)"), 4), rep(block_name[[alternative_grades]], 3),
                         "Frequentist model"),
                widths = c(3.3, 3.15, 1.15, 3.6, 3.0, 3.15, 1.15, 3.6, 2.4), size = 9.5)
add_table("Table S11", "Average Effects on Course Grades Under Two Prior Specifications and on the Probability Scale", ft,
          c(general_note(
            "Cumulative probit models of course grades in the nine academic subjects; coefficients on the latent scale.",
            "*B* = posterior median of the average effect (unweighted mean of the subject-specific effects over the nine subjects)",
            "with its 95% highest posterior density interval (HPDI); BF~10~ = Savage–Dickey Bayes factor, computed with",
            "the prior of its own model.", ev_rule,
            "Change in probability of the top grade (primary model only) = for every student-by-subject observation, the",
            "model-implied probability of the top grade with the predictor 0.5 units above versus 0.5 units below its observed",
            "value (gender: girl versus boy), keeping the other predictors and the estimated student, class, and class × subject",
            "intercepts, averaged over the observations within a subject and then over the nine subjects, in percentage points (pp).",
            "Priors as for the ratings: slopes normal(0, 0.5), standard deviations of the effects across",
            "subjects half-normal(0, 0.3), other standard deviations half-normal(0, 1). Priors rescaled to the latent scale: every",
            "scale prior doubled (slopes normal(0, 1), standard deviations of the effects across subjects half-normal(0, 0.6), other",
            "standard deviations half-normal(0, 2), thresholds normal(0, 4)), because the latent scale has a larger total standard",
            "deviation than the ratings; this rescaling was decided after the first model had been estimated. Frequentist model =",
            "cumulative probit mixed model with the same predictors and random intercepts, estimated by maximum likelihood with",
            "sum contrasts so that the coefficient is the unweighted mean over the nine subjects; estimate (*z*)."),
            mark_a_note),
          orient = "landscape")

# ---- S12 --------------------------------------------------------------------------------------
av <- as.data.frame(tabs$descriptives$availability)
av$subject <- as.character(av$subject)
av <- av[match(subjects_all, av$subject), ]
av_cols <- setdiff(names(av), "subject")
if (!all(grepl("^School [A-C]_[6-9]$", av_cols))) stop("availability is not anonymised")
s12_df <- data.frame(s = unname(subject_labels[av$subject]))
for (cc in av_cols) s12_df[[cc]] <- fint(av[[cc]])
ft <- apa_table(s12_df, header = c("Subject", sub("^.*_", "", av_cols)), span = c("", sub("_.*$", "", av_cols)),
                widths = c(5.2, rep(1, length(av_cols))))
c_grades <- sub("^.*_", "", av_cols)
missing_g6 <- setdiff(unique(sub("_.*$", "", av_cols)), sub("_6$", "", av_cols[grepl("_6$", av_cols)]))
add_table("Table S12", "Number of Students With Ratings and Grades by Subject, School, and Grade Level", ft,
          general_note(paste0(
            "Number of students with both ratings and a course grade in the subject, by school and grade level (column heads). ",
            "Zero = the subject was not taught or not rated in that school and grade level.",
            if (length(missing_g6)) paste0(" ", paste(missing_g6, collapse = " and "), " had no Grade 6 students in the analytic sample.") else "")))

# ---- S13: comparison of the submitted and the revised analysis ----------------------------------
ovn <- as.data.frame(tabs$old_vs_new)
ovn <- ovn[ovn$new_model %in% primary_models, ]
s13_rows <- list(); s13_type <- character()
for (o in outcomes) {
  s13_rows[[length(s13_rows) + 1]] <- data.frame(p = outcome_labels[[o]], a = "", b = "", c = "", d = "", e = "")
  s13_type <- c(s13_type, "group")
  d <- ovn[ovn$outcome == o, ]
  d <- d[match(covars, d$predictor), ]
  ok <- !is.na(d$new_median)
  s13_rows[[length(s13_rows) + 1]] <- data.frame(
    p = unname(predictor_labels[covars]),
    a = fest(d$pub_b, d$pub_lower, d$pub_upper),
    b = sub("^>\\s*", "> ", ifelse(is.na(d$pub_bf), "", d$pub_bf)),
    c = ifelse(ok, fest(d$new_median, d$new_lower95, d$new_upper95), "pending"),
    d = ifelse(ok, fbf(d$new_bf10), "pending"),
    e = ifelse(ok, dec_label(d$new_decision, d$new_lower95, d$new_upper95), "pending"))
  s13_type <- c(s13_type, rep("item", 7))
}
s13_df <- do.call(rbind, s13_rows)
s13_df$a <- gsub("-", minus, s13_df$a)
ft <- apa_table(s13_df, orient = "landscape",
                header = c("Predictor", "*B* [95% HPDI]", "BF~10~", "*B* [95% HPDI]", "BF~10~", "Evidence"),
                span = c("", "Submitted analysis", "Submitted analysis", "Revised analysis", "Revised analysis", "Revised analysis"),
                widths = c(5, 3.6, 1.8, 3.6, 1.8, 3.6), rowtype = s13_type)
add_table("Table S13", "Average Effects in the Submitted and in the Revised Analysis", ft,
          c(general_note(
            "Submitted analysis: *B* [95% HPDI] and BF~10~ as printed in the submitted manuscript (posterior mode of the mean",
            "of the 13 subject-specific coefficients). Revised analysis: posterior median [95% HPDI], BF~10~, and evidence label",
            "of the revised models (Table 5 of the revised manuscript).", ev_rule, "The coefficients of the personality traits are per scale",
            "point in the submitted analysis and per standard deviation of the trait in the revised analysis. For course grades the",
            "submitted model was linear (1 to 5 scale, 13 subjects), whereas the revised model is a cumulative probit model in the",
            "nine academic subjects with coefficients on the latent scale, so the two coefficients are not on the same scale;",
            "their direction and the evidence can be compared. The Bayes factors above 1,000 in the submitted analysis resulted",
            "from treating the repeated ratings of the same students as independent."),
            mark_a_note),
          orient = "landscape")

# =====================================================================================
# Write the Word document of the main text (skipped with options(tables.build_only = TRUE))
# =====================================================================================
generated <- paste0("Generated on ", format(Sys.Date(), "%Y-%m-%d"), " by R/04_manuscript_tables.R from the ",
                    "fitted models; do not edit numbers by hand.")
write_doc <- function(blocks, file, cover) {
  doc <- read_docx()
  doc <- body_add_fpar(doc, md_fpar(cover, size = size_note, after = 12))
  for (k in seq_along(blocks)) {
    doc <- blocks[[k]]$add(doc)
    if (k < length(blocks)) {
      doc <- body_end_block_section(doc, block_section(section_props(blocks[[k]]$orient)))
    } else {
      doc <- body_set_default_section(doc, section_props(blocks[[k]]$orient))
    }
  }
  # no cell shading (flextable writes a white fill into every cell)
  xml2::xml_remove(xml2::xml_find_all(doc$doc_obj$get(), "//w:tc/w:tcPr/w:shd"))
  print(doc, target = file)
  cat("Wrote", file, "\n")
}
if (!isTRUE(getOption("tables.build_only"))) {
  write_doc(blocks, out_file,
            paste("Tables 1 to 5 and Figures 2 to 4 of the revised manuscript, with their titles and notes.",
                  "The supplementary tables (Tables S1 to S13) and figures (Figures S1 to S6) are in supplement.html",
                  "(rendered from R/supplement.qmd).", fig_number_remark, generated))
  table_log$file <- ifelse(table_log$part == "main", basename(out_file), "supplement.html")
  cat("\n")
  op <- options(width = 250)
  print(table_log, row.names = FALSE, right = FALSE)
  options(op)
  pend <- tabs$model_status$name[tabs$model_status$status != "available"]
  if (length(pend)) cat("\nModels shown as pending:", length(pend), "\n")
  cat("\n04_manuscript_tables.R | finished", format(Sys.time()), "\n")
}
