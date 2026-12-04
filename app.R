# ============================================================================
# Trait Evaluation Summary App
# ----------------------------------------------------------------------------
# Upload a field-study Excel file (protein expression), optionally a second
# file (bioassay), and merge them by user-chosen key columns with a chosen
# join type (left / inner / full). QC-filter the rows (e.g. selected == "Yes"),
# group by experimental factors, and compute mean / sd / min / max / median
# for protein expression (IC3001, Bt51 / Cry9Ca, Cry1Ab, ...) and phenotypic
# variables (mortality, defoliation, ...). Non-numeric protein calls "ND" are
# recoded to 0. Results are shown as a table and a bar chart with SE (or SD)
# error bars.
#
# Optional "split by" step: if a factor column (e.g. insect with levels
# ACB / FAW) repeats the same plants once per level, ticked variables are
# pivoted into one set of columns per level ("FAW: defoliation",
# "ACB: defoliation") BEFORE the statistics are computed. Expression
# variables are summarised once per group — no more duplicated rows per
# insect.
#
# Chart builder logic (Bar plot tab):
#   1. Filter      — add one or more filters, each filter(column %in% values),
#                    combined with AND; plot-specific, independent of the main QC
#   2. X-axis      — choose the primary factor (the split column, e.g. insect,
#                    is offered and internally matched to "FAW: var" columns)
#   3. Fill colour — interaction factor(s) (bars dodge side by side)
#   4. Facet       — split the chart into panels (row count adjustable)
#   5. Jitter      — optionally overlay the raw per-row data points
#
# Required packages:
#   install.packages(c("shiny", "bslib", "readxl", "dplyr", "tidyr",
#                      "ggplot2", "DT"))
# Run with:  shiny::runApp("app.R")  (or click "Run App" in RStudio)
# ============================================================================

library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)


# ---- Namespace guard: pin dplyr/tidyselect verbs so masking by other
# ---- packages (e.g. MASS::select) cannot break the summary pipeline.
select    <- dplyr::select
across    <- dplyr::across
group_by  <- dplyr::group_by
ungroup   <- dplyr::ungroup
summarise <- dplyr::summarise
summarize <- dplyr::summarize
mutate    <- dplyr::mutate
filter    <- dplyr::filter
arrange   <- dplyr::arrange
distinct  <- dplyr::distinct
rename    <- dplyr::rename
relocate  <- dplyr::relocate
count     <- dplyr::count
slice     <- dplyr::slice
all_of    <- tidyselect::all_of
any_of    <- tidyselect::any_of
matches   <- tidyselect::matches

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# Return a length-1 character vector with the value if non-empty, else
# character(0) — handy for all_of(nzchar2(x)) so an empty obs_id selects
# nothing instead of erroring.
nzchar2 <- function(x) if (length(x) == 1 && nzchar(x)) x else character(0)

# Recode "ND" as 0 and coerce to numeric (other codes such as "NP" become NA)
nd_to_zero <- function(x) {
  x <- trimws(as.character(x))
  suppressWarnings(as.numeric(ifelse(toupper(x) == "ND", "0", x)))
}

# Coerce a merge key to character so "32088" (numeric) and "32088" (text)
# match across files. NA keys never match rows in the other file.
norm_key <- function(x) {
  if (is.numeric(x)) x <- format(x, scientific = FALSE, trim = TRUE)
  out <- trimws(as.character(x))
  out[out %in% c("", "NA")] <- NA_character_
  out
}

# Read one uploaded Excel file (given sheet), trim column names, and tag
# duplicate names (e.g. "Tissue", "Tissue") so no column name appears twice.
read_upload <- function(path, sheet) {
  df <- as.data.frame(read_excel(path, sheet = sheet))
  nms <- trimws(names(df))
  dup <- nms %in% nms[duplicated(nms)]
  nms[dup] <- paste0(nms[dup], ".", ave(seq_along(nms)[dup], nms[dup],
                                        FUN = seq_along))
  names(df) <- nms
  # Construct is a categorical code even when it looks numeric: storing it as
  # a factor makes the Data-preview filter a value picker instead of a range
  # slider. Match the usual spellings ("construct", "Construct", "construct
  # ID", "Construct ID", also with . _ - or no separator) without touching
  # longer names such as "construct name" (kept in case it ever holds text).
  is_construct <- grepl("^construct([\\s._-]?id)?$", nms, ignore.case = TRUE)
  df[is_construct] <- lapply(df[is_construct], function(x) {
    if (is.factor(x)) return(x)
    if (is.numeric(x)) x <- format(x, scientific = FALSE, trim = TRUE)
    factor(trimws(as.character(x)))
  })
  df
}

# ----------------------------------------------------------------------------
# UI
# ----------------------------------------------------------------------------
ui <- page_sidebar(
  title = "Descriptive Statistics Calculator",
  theme  = bs_theme(bootswatch = "flatly", base_font = font_google("Inter")),

  sidebar = sidebar(
    width = 340,
    accordion(
      open = c("step1", "step2", "step3", "step4"),

      # ---- Step 1: import --------------------------------------------------
      accordion_panel(
        "1. Import Excel file(s)", value = "step1",
        fileInput("file1", "Expression data (.xlsx / .xls)",
                  accept = c(".xlsx", ".xls")),
        uiOutput("sheet1_ui"),
        hr(class = "my-2"),
        fileInput("file2", "Bioassay data (optional, .xlsx / .xls)",
                  accept = c(".xlsx", ".xls")),
        uiOutput("sheet2_ui"),
        uiOutput("merge_ui")
      ),

      # ---- Step 2: data QC filter ------------------------------------------
      accordion_panel(
        "2. Data QC filter", value = "step2",
        radioButtons(
          "qc_mode", NULL,
          choices = c(
            "One QC column for all data (whole-row filter)" = "whole",
            "Expression & bioassay use their own flags"     = "pervar"
          ),
          selected = "whole"
        ),
        helpText(
          "Whole-row: a single flag filters every row, so a bioassay value",
          " is lost when its row's flag is blank. Separate flags: pick the",
          " QC column from each dataset and the value(s) to keep for each",
          " — every value is judged by its own file's flag, a failed value",
          " is set to NA and the row is kept. Use this when a bioassay (e.g.",
          " silk) sits on a row whose expression flag is blank."
        ),
        uiOutput("qc_col_ui"),
        uiOutput("qc_val_ui")
      ),

      # ---- Step 3: grouping factors ----------------------------------------
      accordion_panel(
        "3. Group by factors", value = "step3",
        uiOutput("group_ui"),
        helpText("The summary table is computed within these groups. The bar
                 plot has its own factor pickers and does not depend on this."),
        uiOutput("split_ui")
      ),

      # ---- Step 4: variables ------------------------------------------------
      accordion_panel(
        "4. Variables to analyse", value = "step4",
        uiOutput("vars_ui"),
        checkboxGroupInput(
          "stats", "Statistics to compute",
          choices = c("n" = "n", "Mean" = "mean", "SD" = "sd",
                      "SE" = "se", "Min" = "min", "Max" = "max",
                      "Median" = "median"),
          selected = c("n", "mean", "sd", "min", "max", "median"),
          inline = TRUE
        ),
        checkboxInput(
          "nd_zero",
          'Treat "ND" as 0 in selected variables (protein expression)',
          value = TRUE
        )
      )
    )
  ),

  # ---- Main panel -----------------------------------------------------------
  navset_card_tab(
    id = "main_tabs",
    nav_panel(
      "Summary table",
      downloadButton("dl_table", "Download CSV", class = "btn-sm mb-2"),
      uiOutput("summary_info"),
      DTOutput("summary_table")
    ),
    nav_panel(
      "Bar plot",

      # Filter, chart design, and export live in an input sidebar so the plot
      # itself gets the full content width.
      layout_sidebar(
        fillable = TRUE,

        sidebar = sidebar(
          title = "Chart controls", width = 330, open = "desktop",
          gap = "0.75rem",

          # -- 1. plot-specific filters (add as many as needed) ---------------
          h6(class = "text-muted text-uppercase mb-1", "1. Filter rows"),
          uiOutput("plt_filter_col_ui"),
          uiOutput("plt_filter_val_ui"),
          div(class = "d-grid mb-2",
              actionButton("plt_add_filter", "Add filter",
                           icon = icon("plus"),
                           class = "btn-outline-primary btn-sm")),
          uiOutput("plt_filter_chips_ui"),
          helpText(class = "small mt-0",
                   "Each filter keeps rows matching its column values,",
                   tags$code("filter(column %in% values)"),
                   "; several filters are combined with AND."),

          hr(class = "my-2"),

          # -- 2-4. chart structure --------------------------------------------
          h6(class = "text-muted text-uppercase mb-1", "2. Chart structure"),
          uiOutput("plot_y_ui"),
          uiOutput("plot_x_ui"),
          uiOutput("plot_fill_ui"),
          uiOutput("plot_facet_ui"),
          uiOutput("plot_facet_nrow_ui"),

          hr(class = "my-2"),

          # -- 5. display options ----------------------------------------------
          h6(class = "text-muted text-uppercase mb-1", "3. Display"),
          radioButtons("error_type", "Error bars",
                       choices = c("Standard error" = "se",
                                   "Standard deviation" = "sd")),
          checkboxInput("plot_jitter", "Show raw data points (jitter)",
                        value = FALSE),
          checkboxInput("plot_show_n", "Show n on bars", value = TRUE),

          hr(class = "my-2"),

          # -- export -----------------------------------------------------------
          h6(class = "text-muted text-uppercase mb-1", "4. Export"),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("plot_width",  "Width (in)",  8, min = 3, max = 20),
            numericInput("plot_height", "Height (in)", 5, min = 3, max = 20)
          ),
          downloadButton("dl_plot", "Download PNG", class = "btn-primary w-100")
        ),

        plotOutput("bar_plot", height = "640px")
      )
    ),
    nav_panel(
      "Data preview",
      downloadButton("dl_preview", "Download CSV", class = "btn-sm mb-2"),
      uiOutput("preview_info"),
      DTOutput("raw_table")
    )
  )
)

# ----------------------------------------------------------------------------
# Server
# ----------------------------------------------------------------------------
server <- function(input, output, session) {

  # ---- 1. Import + optional merge -------------------------------------------
  raw1 <- reactive({
    req(input$file1)
    validate(need(tolower(tools::file_ext(input$file1$name)) %in% c("xlsx", "xls"),
                  "Expression data: please upload an .xlsx or .xls file."))
    read_upload(input$file1$datapath, input$sheet1 %||% 1)
  })

  raw2 <- reactive({
    req(input$file2)
    validate(need(tolower(tools::file_ext(input$file2$name)) %in% c("xlsx", "xls"),
                  "Bioassay data: please upload an .xlsx or .xls file."))
    read_upload(input$file2$datapath, input$sheet2 %||% 1)
  })

  output$sheet1_ui <- renderUI({
    req(input$file1)
    sheets <- tryCatch(excel_sheets(input$file1$datapath),
                       error = function(e) "1")
    selectInput("sheet1", "Sheet (expression)", choices = sheets,
                selected = sheets[1])
  })

  output$sheet2_ui <- renderUI({
    req(input$file2)
    sheets <- tryCatch(excel_sheets(input$file2$datapath),
                       error = function(e) "1")
    selectInput("sheet2", "Sheet (bioassay)", choices = sheets,
                selected = sheets[1])
  })

  # Merge controls: how to join, plus add-as-you-like key column pairs.
  # The list of key pairs lives in key_rows (starts with one row); each row
  # keeps the columns the user picked so they survive re-renders.
  key_rows <- reactiveVal(list(list(e = NULL, b = NULL)))

  output$merge_ui <- renderUI({
    req(input$file2)
    ch1 <- names(req(raw1()))
    ch2 <- names(req(raw2()))

    # Heuristic default key for the very first row: prefer "Plant ID
    # (ABBRC)" on the expression side and "Plant ID" on the bioassay side;
    # fall back to an identity column likely present in both files, then to
    # no pre-selection. Matching is case-insensitive and tolerant of . _ -
    # separators (e.g. "plant_id (ABBRC)"), so a slightly different spelling
    # still wins. This is only the initial selection — every column remains
    # available in the dropdowns.
    # norm_nm(): "\n" belongs inside [\r\n] — in TRE, "\n" outside a
    # bracket expression is a literal "n" (R extended regex has no escape
    # sequences), so a header containing a real line break such as
    # "Plant ID\r\n(ABBRC)" would never match otherwise.
    prefer <- intersect(c("PSS:BARCD", "event", "Batch"),
                        intersect(ch1, ch2))[1] %||% ""
    norm_nm <- function(x) tolower(gsub("[\\s._-]+", " ",
                                        gsub("[\r\n]+", " ", x)))
    pick_default <- function(choices, pattern, fallback) {
      hit <- which(grepl(pattern, norm_nm(choices)))[1]
      if (!is.na(hit)) choices[hit] else fallback
    }
    def_e <- pick_default(ch1, "^plant id \\(abbrc\\)$", prefer)
    def_b <- pick_default(ch2, "^plant id$", prefer)

    rows <- key_rows()
    if (length(rows) == 1 && is.null(rows[[1]]$e)) {
      rows[[1]] <- list(e = def_e, b = def_b)
    }

    tagList(
      hr(class = "my-2"),
      h6(class = "text-muted text-uppercase mb-1", "Merge the two files"),
      radioButtons("join_type", NULL,
                   choices = c("Keep all expression rows (left join)" = "left",
                               "Only rows present in both (inner join)" = "inner",
                               "Keep all rows from both (full join)" = "full"),
                   selected = "left"),
      helpText(class = "small mt-0",
               "Match columns: rows match when every pair agrees (keys are",
               "compared as trimmed text, so a numeric construct code matches",
               "the same code stored as text). One pair is usually enough;",
               "add more only to tell rows with the same key apart."),
      lapply(seq_along(rows), function(i) {
        stored <- rows[[i]]
        e_ok <- !is.null(stored$e) && stored$e %in% ch1
        b_ok <- !is.null(stored$b) && stored$b %in% ch2
        sel_e <- if (e_ok) stored$e else ""
        sel_b <- if (b_ok) stored$b else ""
        layout_columns(
          col_widths = c(6, 6),
          selectInput(paste0("key1_", i), paste0("Match column ", i, " (expression)"),
                      choices = c("(choose)" = "", ch1), selected = sel_e),
          selectInput(paste0("key2_", i), paste0("Match column ", i, " (bioassay)"),
                      choices = c("(choose)" = "", ch2), selected = sel_b)
        )
      }),
      actionButton("key_add", "Add another match column",
                   icon = icon("plus"),
                   class = "btn-outline-primary btn-sm")
    )
  })

  # Reset the key rows whenever a new file is uploaded in either slot
  observeEvent(list(input$file1, input$file2),
               key_rows(list(list(e = NULL, b = NULL))),
               ignoreInit = TRUE)

  # "+ Add another match column": remember current picks, then append one row
  observeEvent(input$key_add, {
    rows <- key_rows()
    cur <- lapply(seq_along(rows), function(i) {
      list(e = input[[paste0("key1_", i)]], b = input[[paste0("key2_", i)]])
    })
    # Keep only rows with a non-empty value on at least one side
    cur <- Filter(function(r) {
      (!is.null(r$e) && nzchar(r$e)) || (!is.null(r$b) && nzchar(r$b))
    }, cur)
    if (length(cur) == 0) cur <- list(list(e = NULL, b = NULL))
    cur[[length(cur) + 1]] <- list(e = NULL, b = NULL)
    key_rows(cur)
  }, ignoreInit = TRUE)

  # Names of every column that came from the bioassay file (file 2), captured
  # at merge time. This includes bioassay-only columns such as 'defoliation'
  # that keep no .bio suffix, so the QC/source logic can tell a variable's
  # origin without relying on the suffix alone.
  bio_cols <- reactiveVal(character(0))

  # Working dataset: file 1 alone, or the merge of file 1 and file 2
  raw_data <- reactive({
    df1 <- req(raw1())
    if (is.null(input$file2)) { bio_cols(character(0)); return(df1) }
    df2 <- req(raw2())

    # Collect the chosen key pairs (expression column -> bioassay column)
    by <- c()
    for (i in seq_along(key_rows())) {
      k1 <- input[[paste0("key1_", i)]]
      k2 <- input[[paste0("key2_", i)]]
      if (!is.null(k1) && !is.null(k2) &&
          length(k1) == 1 && length(k2) == 1 &&
          nzchar(k1) && nzchar(k2)) {
        by[k1] <- k2
      }
    }
    validate(need(length(by) > 0,
                  "Choose at least one match column pair (or remove the second file)."))

    # Non-key columns that exist in both files get a .bio suffix on the
    # bioassay side so nothing is silently overwritten. (Keys never collide:
    # dplyr keeps only the left-hand copy of a join key.)
    overlap <- setdiff(intersect(names(df1), names(df2)), c(names(by), by))
    if (length(overlap) > 0) {
      names(df2)[match(overlap, names(df2))] <- paste0(overlap, ".bio")
    }

    # Record the bioassay-side column names (after any .bio renaming) so a
    # variable's origin is known downstream, whether or not it kept a suffix.
    bio_cols(setdiff(names(df2), by))

    # Normalise keys on both sides (numeric codes match text codes)
    for (k in names(by)) df1[[k]] <- norm_key(df1[[k]])
    for (k in by)        df2[[k]] <- norm_key(df2[[k]])

    join_fn <- switch(input$join_type %||% "left",
                      left = left_join, inner = inner_join, full = full_join)

    # Named character vector: names = expression columns, values = bioassay
    # columns. dplyr accepts this form directly, so no dynamic-dots needed.
    by_chr <- setNames(unname(by), names(by))

    # relationship = "many-to-many" silences dplyr's warning; a one-to-many
    # merge (typical here: one plant row vs several insect rows) expands rows,
    # which is exactly what we want. Duplicated keys in BOTH files would
    # create a many-to-many expansion — check Data preview row count if unsure.
    out <- tryCatch(
      suppressMessages(
        join_fn(df1, df2, by = by_chr, relationship = "many-to-many")
      ),
      error = function(e) {
        validate(need(FALSE,
          paste("The merge failed:", conditionMessage(e),
                "— check that the chosen match columns exist in both files.")))
      }
    )

    validate(need(nrow(out) > 0,
                  "The merge produced no rows — no key values matched. Check the
                  chosen key columns and the join type."))
    as.data.frame(out)
  })

  # Grouping: any column may be used as a factor (numeric codes such as
  # construct are coerced to factor before summarising).
  # Variables: numeric or protein-expression columns (numeric with ND/NP codes)
  group_choices <- reactive({
    names(req(raw_data()))
  })

  var_choices <- reactive({
    df <- req(raw_data())
    nms <- names(df)
    is_num <- vapply(df, function(x) {
      if (is.numeric(x)) return(TRUE)
      if (!is.character(x)) return(FALSE)
      vals <- unique(na.omit(x))
      if (length(vals) == 0) return(FALSE)
      mean(grepl("^(ND|NP|-?\\d*\\.?\\d+)$", trimws(vals), ignore.case = TRUE)) > 0.8
    }, logical(1))
    nms[is_num]
  })

  # ---- 2. QC filter ---------------------------------------------------------
  # Two modes:
  #   whole  — one QC column filters every row (original behaviour).
  #   pervar — each value is judged by its own dataset's flag: the user picks
  #            a flag column from the expression side and one from the
  #            bioassay side (defaulting to 'selected' / 'selected.bio'),
  #            plus the keep-values for each. A value whose own flag fails is
  #            set to NA but its row is kept, so a bioassay measurement is not
  #            discarded just because the expression flag on its row is blank
  #            (typical for silk). Implemented in clean_data(), after variable
  #            selection.

  # Which side of the merge a variable came from: "bio" if it is one of the
  # bioassay-file columns recorded at merge time (bio_cols), otherwise "expr".
  # This catches bioassay-only columns like 'defoliation' that keep no .bio
  # suffix, as well as renamed .bio columns.
  var_source <- function(v) if (v %in% bio_cols()) "bio" else "expr"

  # The QC flag chosen for a source: the user's pick, falling back to the
  # usual names ('selected' / 'selected.bio') only when the picker has not
  # rendered yet. "(none)" — or a column absent from the data — means the
  # source is not QC-filtered and its variables are left untouched.
  qc_col_for_source <- function(source, df_names) {
    chosen <- if (source == "expr") input$qc_col_expr else input$qc_col_bio
    if (!is.null(chosen)) {
      if (chosen != "(none)" && chosen %in% df_names) return(chosen)
      return("")
    }
    pref <- c(expr = "selected", bio = "selected.bio")[[source]]
    hit  <- intersect(c(pref, "selected"), df_names)
    if (length(hit) > 0) hit[1] else ""
  }

  output$qc_col_ui <- renderUI({
    ch <- names(req(raw_data()))
    if (identical(input$qc_mode, "pervar")) {
      # Choose a flag column from each dataset; defaults are the usual names
      # ('selected' for expression, 'selected.bio' for bioassay).
      sel_e <- if ("selected"     %in% ch) "selected"     else "(none)"
      sel_b <- if ("selected.bio" %in% ch) "selected.bio" else "(none)"
      tagList(
        selectInput("qc_col_expr", "Expression QC column",
                    choices = c("(none)", ch), selected = sel_e),
        selectInput("qc_col_bio", "Bioassay QC column",
                    choices = c("(none)", ch), selected = sel_b)
      )
    } else {
      sel <- if ("selected" %in% ch) "selected" else "(none)"
      selectInput("qc_col", "QC column", choices = c("(none)", ch), selected = sel)
    }
  })

  # Values that count as "pass" — YES / Y / TRUE / 1 style defaults.
  pass_defaults <- function(vals) {
    sel <- vals[toupper(vals) %in% c("YES", "Y", "TRUE", "1")]
    if (length(sel) > 0) sel else vals
  }

  # Separate keep-value pickers for each dataset's flag.
  output$qc_val_ui <- renderUI({
    df <- req(raw_data())
    if (identical(input$qc_mode, "pervar")) {
      picker <- function(id, label, col) {
        if (is.null(col) || col == "(none)" || !col %in% names(df)) return(NULL)
        vals <- sort(unique(na.omit(as.character(df[[col]]))))
        selectizeInput(id, label, choices = vals,
                       selected = pass_defaults(vals), multiple = TRUE)
      }
      tagList(
        picker("qc_vals_expr", "Keep expression values where the flag is",
               input$qc_col_expr),
        picker("qc_vals_bio", "Keep bioassay values where the flag is",
               input$qc_col_bio)
      )
    } else {
      if (is.null(input$qc_col) || input$qc_col == "(none)") return(NULL)
      vals <- sort(unique(na.omit(as.character(df[[input$qc_col]]))))
      selectizeInput("qc_vals", "Keep rows where value is",
                     choices = vals, selected = pass_defaults(vals),
                     multiple = TRUE)
    }
  })

  qc_data <- reactive({
    df <- req(raw_data())
    if (identical(input$qc_mode, "pervar")) return(df)  # applied per-variable later
    if (!is.null(input$qc_col) && input$qc_col != "(none)" &&
        length(input$qc_vals) > 0) {
      df <- df %>% filter(as.character(.data[[input$qc_col]]) %in% input$qc_vals)
    }
    validate(need(nrow(df) > 0, "QC filter removed every row — check the selected values."))
    df
  })

  # ---- 3. Grouping + optional split-by ---------------------------------------
  output$group_ui <- renderUI({
    ch <- group_choices()
    default <- intersect(c( "construct","Construct ID", "GOI","Tissue","Insect species"), ch)
    selectizeInput("group_by", "Grouping factor(s)", choices = ch,
                   selected = default, multiple = TRUE,
                   options = list(placeholder = "Choose one or more factors"))
  })

  # Split-by: if a column (e.g. insect = ACB/FAW) repeats the same plants once
  # per level, the ticked variables are pivoted into "level: variable" columns
  # before statistics are computed, so one group row carries e.g. both
  # "ACB: defoliation" and "FAW: defoliation" instead of two duplicated rows.
  output$split_ui <- renderUI({
    df <- req(raw_data())
    ch <- names(df)
    n_uniq <- vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1))
    cand <- ch[n_uniq >= 2 & n_uniq <= 12]
    default <- intersect("insect", cand)
    obs_default <- intersect("PSS:BARCD", ch)
    tagList(
      hr(class = "my-2"),
      selectizeInput("split_by",
                     "Split variables into columns by (optional, 1–2 factors)",
                     choices = cand, selected = default, multiple = TRUE,
                     options = list(maxItems = 2,
                                    placeholder = "(none) — e.g. insect, tissue")),
      uiOutput("split_vars_ui"),
      # Plant / experimental-unit column used to count observations without
      # double-counting the same plant across split levels.
      selectInput("obs_id",
                  "Count observations as distinct values of (plant ID)",
                  choices = c("(none — count rows)" = "", ch),
                  selected = if (length(obs_default) > 0) obs_default else ""),
      helpText(class = "small mt-0",
               "Use when the same plants appear once per level (e.g. one",
               "row per insect, and possibly again per tissue). Ticked",
               "variables become one column set per level combination —",
               "“ACB: defoliation”, “FAW: defoliation” — sitting side by",
               "side in the summary. The plant ID column lets n / SD / SE",
               "count each plant once: unticked (expression) variables are",
               "de-duplicated per plant instead of being repeated on every",
               "insect × tissue row.")
    )
  })

  output$split_vars_ui <- renderUI({
    req(input$split_by, length(input$split_by) > 0)
    ch <- setdiff(var_choices(), input$split_by)
    default <- intersect(c("defoliation", "mortality"), ch)
    selectizeInput("split_vars", "Variable(s) to split into per-level columns",
                   choices = ch, selected = default, multiple = TRUE,
                   options = list(placeholder = "Choose variables (e.g. defoliation)"))
  })

  # Split spec used everywhere downstream (summary, table, plot). Now a
  # character vector of 1–2 factor columns; per-level columns are built from
  # the interaction of their levels.
  split_spec <- reactive({
    by <- input$split_by %||% character(0)
    by <- by[nzchar(by)]
    if (length(by) == 0) return(NULL)
    df <- req(raw_data())
    by <- intersect(by, names(df))
    if (length(by) == 0) return(NULL)

    # Level values of each factor, and their combined combos
    lev_list <- lapply(by, function(b) {
      lv <- sort(unique(trimws(as.character(df[[b]]))))
      lv[!is.na(lv) & nzchar(lv)]
    })
    names(lev_list) <- by
    if (any(vapply(lev_list, length, integer(1)) < 1)) return(NULL)

    combos <- if (length(by) == 1) {
      lev_list[[1]]
    } else {
      g <- expand.grid(lev_list, stringsAsFactors = FALSE)
      apply(g, 1, paste, collapse = " · ")
    }
    combos <- unique(combos[nzchar(combos)])

    list(by = by,
         lev_list = lev_list,
         levels = combos,
         vars = intersect(input$split_vars %||% character(0),
                          var_choices()))
  })

  # Observation (plant) ID column, "" if not set — used for distinct counting
  obs_id <- reactive({
    v <- input$obs_id %||% ""
    if (nzchar(v) && v %in% names(req(raw_data()))) v else ""
  })

  # Variables to analyse = user's selection, minus any variable that is
  # already handled by the split (its per-level columns appear instead).
  analysis_vars <- reactive({
    setdiff(req(input$vars), split_spec()$vars %||% character(0))
  })

  # ---- 4. Variables + ND recode ----------------------------------------------
  output$vars_ui <- renderUI({
    ch <- var_choices()
    default <- intersect(c("IC3001", "Cry9Ca", "Cry1Ab", "Bt51",
                           "ACB", "FAW", "mortality", "defoliation","Damage%"), ch)
    if (length(default) == 0) default <- head(ch, 3)
    selectizeInput("vars", "Variable(s)", choices = ch,
                   selected = default, multiple = TRUE,
                   options = list(placeholder = "Choose variables to summarise"))
  })

  clean_data <- reactive({
    df <- req(qc_data())
    vars <- union(req(input$vars), split_spec()$vars %||% character(0))

    # Per-variable QC: set each variable to NA on rows where its own file's
    # flag does not pass, but keep the row. An expression variable failing the
    # expression flag no longer drags the bioassay value down with it, and a
    # blank expression flag no longer discards a good bioassay value.
    if (identical(input$qc_mode, "pervar")) {
      keep_vals <- list(
        expr = trimws(as.character(input$qc_vals_expr %||% character(0))),
        bio  = trimws(as.character(input$qc_vals_bio  %||% character(0)))
      )
      for (v in vars) {
        src  <- var_source(v)
        flag <- qc_col_for_source(src, names(df))
        keep <- keep_vals[[src]]
        if (nzchar(flag) && length(keep) > 0) {
          pass <- trimws(as.character(df[[flag]])) %in% keep
          pass[is.na(pass)] <- FALSE
          df[[v]][!pass] <- NA
        }
      }
    }

    for (v in vars) {
      if (isTRUE(input$nd_zero)) {
        df[[v]] <- nd_to_zero(df[[v]])
      } else if (!is.numeric(df[[v]])) {
        suppressWarnings(df[[v]] <- as.numeric(trimws(as.character(df[[v]]))))
      }
    }
    df
  })

  # ---- 5. Summary statistics -------------------------------------------------
  stat_fns <- list(
    n      = ~ sum(!is.na(.x)),
    mean   = ~ mean(.x, na.rm = TRUE),
    sd     = ~ sd(.x, na.rm = TRUE),
    se     = ~ sd(.x, na.rm = TRUE) / sqrt(sum(!is.na(.x))),
    min    = ~ suppressWarnings(min(.x, na.rm = TRUE)),
    max    = ~ suppressWarnings(max(.x, na.rm = TRUE)),
    median = ~ median(.x, na.rm = TRUE)
  )

  # Pivot the ticked split variables from long (one row per level) to wide:
  # one row per group x level-combination, carrying that combination's
  # value(s) of each split variable in a "combo: variable" column. The combo
  # is the interaction of the chosen split factors (e.g. "ACB", or
  # "ACB · young leaf" when both insect and tissue are used). Rows keep
  # their replicate identity, so n/mean/sd are computed over all plants of
  # the group. If a group x combo cell holds several rows from the same
  # plant (duplicate assay rows), they stay separate and add to n — unless a
  # plant ID column is set, in which case they de-duplicate first.
  # Resolve a grouping/split factor to the copy matching a variable's source.
  # For a bioassay variable the .bio copy wins when present, so a crossed
  # young-leaf/silk row labels the bioassay value with its true tissue rather
  # than the expression tissue it was merged onto.
  resolve_factor <- function(df, factor, is_bio) {
    alt <- paste0(factor, ".bio")
    if (is_bio && alt %in% names(df)) {
      trimws(as.character(df[[alt]]))
    } else {
      trimws(as.character(df[[factor]]))
    }
  }

  split_long <- function(df, grp, spec, obs_id = "") {
    d <- df %>%
      mutate(across(all_of(grp), ~ trimws(as.character(.x))))
    # Group bioassay split variables by the .bio copies of the factors.
    any_bio <- any(spec$vars %in% bio_cols())
    for (g in c(grp, spec$by)) d[[g]] <- resolve_factor(d, g, any_bio)
    # Build the level-combination label from the chosen split factor(s)
    if (length(spec$by) == 1) {
      d$.lvl <- trimws(as.character(d[[spec$by]]))
    } else {
      facs <- lapply(spec$by, function(b) trimws(as.character(d[[b]])))
      d$.lvl <- do.call(paste, c(facs, sep = " · "))
    }
    d <- d %>%
      filter(!is.na(.lvl), nzchar(.lvl)) %>%
      select(all_of(c(grp, ".lvl", spec$vars)),
             all_of(nzchar2(obs_id)))

    # De-duplicate per plant so n / SD / SE count each experimental unit
    # once: within a group x combo x plant, collapse to a single row (mean
    # of any duplicate records for that unit).
    if (nzchar(obs_id)) {
      d <- d %>%
        group_by(across(all_of(c(grp, ".lvl", obs_id)))) %>%
        summarise(across(all_of(spec$vars),
                         ~ mean(.x, na.rm = TRUE)),
                  .groups = "drop")
    }

    d %>%
      select(all_of(c(grp, ".lvl", spec$vars))) %>%
      pivot_longer(cols = all_of(spec$vars), names_to = ".var",
                   values_to = ".val") %>%
      mutate(.col = paste(.lvl, .var, sep = ": ")) %>%
      select(all_of(c(grp, ".col", ".val")))
  }

  # Helper: collapse unsplit variables to one row per plant so repeated
  # merged rows (same plant appearing once per insect/tissue) don't
  # double-count n or artificially shrink SD/SE. For each plant we take the
  # first non-missing value of each variable (expression is constant per
  # plant, so this is effectively "the plant's value").
  dedup_plants <- function(df, grp, vars, obs_id) {
    df %>%
      group_by(across(all_of(c(grp, obs_id)))) %>%
      summarise(
        across(all_of(vars), ~ {
          v <- .x[!is.na(.x)]
          if (length(v) == 0) NA_real_ else v[1]
        }),
        .groups = "drop"
      )
  }

  summary_df <- reactive({
    df   <- req(clean_data())
    grp  <- req(input$group_by)
    spec <- split_spec()
    vars <- analysis_vars()
    oid  <- obs_id()
    validate(need(length(vars) > 0 || length(spec$vars %||% character(0)) > 0,
                  "Select at least one variable."))
    validate(need(all(vars %in% names(df)), "Selected variables not found."))

    sel_stats <- input$stats %||% character(0)
    validate(need(length(sel_stats) > 0, "Select at least one statistic."))
    # The bar plot needs n/mean/se/sd internally, so always compute those;
    # the table display below is trimmed to the user's selection.
    compute <- unique(c(sel_stats, "n", "mean", "se", "sd"))

    has_split <- !is.null(spec) && length(spec$vars) > 0

    # --- Base (unsplit) variables, summarised one variable at a time --------
    # Each variable is grouped by the factor copy from its own file, so a
    # crossed young-leaf/silk row never contaminates the wrong tissue. When a
    # plant ID and split are set, de-duplicate to one row per plant first.
    if (length(vars) > 0) {
      grp_stats <- list()
      for (v in vars) {
        is_bio <- v %in% bio_cols()
        d <- df
        for (g in grp) d[[g]] <- resolve_factor(d, g, is_bio)
        for (g in grp) d <- d %>% filter(!is.na(.data[[g]]) & nzchar(.data[[g]]))
        d <- d %>% mutate(across(all_of(grp), ~ factor(.x)))
        if (nzchar(oid) && has_split) d <- dedup_plants(d, grp, v, oid)
        grp_stats[[v]] <- d %>%
          group_by(across(all_of(grp))) %>%
          summarise(across(all_of(v), stat_fns[compute],
                           .names = "{.col}__{.fn}"),
                    .groups = "drop")
      }
      base <- Reduce(function(x, y) full_join(x, y, by = grp), grp_stats)
      # n_units = distinct plants per group (from the first variable's frame)
      if (nzchar(oid) && has_split) {
        is_bio0 <- vars[1] %in% bio_cols()
        d0 <- df
        for (g in grp) d0[[g]] <- resolve_factor(d0, g, is_bio0)
        d0 <- d0 %>% mutate(across(all_of(grp), ~ factor(.x)))
        n_units <- dedup_plants(d0, grp, vars[1], oid) %>%
          group_by(across(all_of(grp))) %>%
          summarise(n_units = n(), .groups = "drop")
        base <- base %>% left_join(n_units, by = grp)
      }
    } else {
      base <- df %>%
        mutate(across(all_of(grp), ~ factor(trimws(as.character(.x))))) %>%
        group_by(across(all_of(grp))) %>%
        summarise(n_rows = n(), .groups = "drop")
    }

    if (has_split) {
      # Split variables: stats per group x level-combo, then pivoted so each
      # combo becomes its own set of columns ("FAW: defoliation__mean", ...).
      sp <- split_long(df, grp, spec, oid) %>%
        group_by(across(all_of(c(grp, ".col")))) %>%
        summarise(across(".val", stat_fns[compute], .names = "{.fn}"),
                  .groups = "drop") %>%
        pivot_wider(names_from = .col,
                    values_from = all_of(compute),
                    names_glue = "{.col}__{.value}")
      base <- left_join(base, sp, by = grp)
    }

    base %>%
      mutate(across(where(is.numeric) & !matches("__n$|^n_rows$|^n_units$"),
                    ~ round(.x, 3)))
  })

  # Table trimmed to the statistics the user selected
  summary_display <- reactive({
    df <- req(summary_df())
    sel <- input$stats %||% character(0)
    spec <- split_spec()
    split_cols <- if (!is.null(spec) && length(spec$vars) > 0)
      as.vector(outer(spec$levels, spec$vars, paste, sep = ": ")) else character(0)
    cols <- c(analysis_vars(), split_cols)
    # Variable-major order: each variable's statistics sit side by side
    # (Cry9Ca__n, Cry9Ca__mean, Cry9Ca__sd, ..., then the next variable).
    count_col <- intersect(c("n_units", "n_rows"), names(df))
    keep <- c(req(input$group_by), count_col,
              as.vector(t(outer(cols, sel,
                                function(v, s) paste0(v, "__", s)))))
    df[, intersect(keep, names(df)), drop = FALSE]
  })

  output$summary_info <- renderUI({
    df <- req(raw_data())
    spec <- split_spec()
    msgs <- list()
    if (!is.null(input$file2)) {
      msgs <- c(msgs, list(helpText(class = "small text-muted mb-2",
        "Merged data: ", nrow(df), " rows (before QC filter). If one",
        " expression row matches several bioassay rows, expression",
        " variables repeat on each — use the per-variable n columns,",
        " and check the row count against your plant count.")))
    }
    if (!is.null(spec) && length(spec$vars) > 0) {
      by_lbl <- paste(spec$by, collapse = " × ")
      msg <- if (nzchar(obs_id())) {
        paste0(
          "Split by ‘", by_lbl, "’ is active: ",
          paste(spec$vars, collapse = ", "),
          " appear as per-level columns (",
          paste(paste0("“", spec$levels, ": …”"), collapse = ", "), " ).",
          " Because a plant ID (‘", obs_id(), "’) is set, every variable's",
          " n / SD / SE counts each plant once: unsplit (expression)",
          " variables are de-duplicated per plant, and each level column",
          " counts the plants measured at that level — no more doubling",
          " across insects/tissues. ‘n_units’ = distinct plants per group.")
      } else {
        paste0(
          "Split by ‘", by_lbl, "’ is active: ",
          paste(spec$vars, collapse = ", "),
          " appear as per-level columns. No plant ID is set, so unsplit",
          " variables still keep one row per merged record and their n is",
          " inflated by the number of levels — set the plant-ID picker",
          " above to count observations as distinct plants.")
      }
      msgs <- c(msgs, list(helpText(class = "small text-muted mb-2", msg)))
    }
    if (length(msgs) == 0) NULL else tagList(msgs)
  })

  output$summary_table <- renderDT({
    datatable(summary_display(), filter = "top", extensions = "Buttons",
              options = list(scrollX = TRUE, pageLength = 25,
                             dom = "Bfrtip", buttons = c("copy", "csv", "excel")),
              rownames = FALSE)
  })

  output$dl_table <- downloadHandler(
    filename = function() paste0("summary_stats_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(summary_display(), file, row.names = FALSE)
  )

  # ---- Data preview ----------------------------------------------------------
  output$preview_info <- renderUI({
    df <- req(raw_data())
    src <- if (is.null(input$file2)) {
      "Single file (no bioassay file uploaded)."
    } else {
      jt <- switch(input$join_type %||% "left",
                   left = "Left join", inner = "Inner join", full = "Full join")
      paste0(jt, " of expression data and bioassay data — ", nrow(df),
             " rows after merging (before QC filter).",
             " Columns with the same name in both files appear once, with the",
             " bioassay copy renamed with a '.bio' suffix.")
    }
    helpText(class = "small text-muted mb-2", src)
  })

  output$raw_table <- renderDT({
    datatable(qc_data(), filter = "top",
              options = list(scrollX = TRUE, pageLength = 15), rownames = FALSE)
  })

  output$dl_preview <- downloadHandler(
    filename = function() paste0("data_preview_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(req(qc_data()), file, row.names = FALSE)
  )

  # ==========================================================================
  # 6. Bar plot
  # ==========================================================================
  # Build order:
  #   1. filter(column %in% values)  -> rows feeding the plot (multiple
  #                                     filters allowed, combined with AND)
  #   2. x-axis factor               -> position along the axis
  #   3. fill colour (interaction)   -> dodged bars (one or more factors,
  #                                     combined as "a x b" levels)
  #   4. facet variable(s)           -> separate panels
  #   5. jitter (optional)           -> raw per-row points on the bars
  # The plot summarises the data itself (mean, SE/SD, n within each
  # x x fill x facet cell), so its factors can be any column in the file.
  #
  # If a split is active and the y variable is a split variable, the split
  # column (e.g. insect) is offered as x / fill / facet: the plot then uses
  # the matching "level: variable" column for each level, so bars show e.g.
  # FAW defoliation and ACB defoliation side by side, from one row per group.
  # --------------------------------------------------------------------------

  # -- 1. plot-specific filters: an add-as-you-like filter builder ------------
  # Each filter is list(column, values). All are applied with AND in
  # plot_source() below. Adding a filter on a column that already has one
  # replaces it, so a column can't carry two contradictory filters.
  plot_filters <- reactiveVal(list())

  # Clear all plot filters when a new file is loaded (either slot)
  observeEvent(list(input$file1, input$file2), plot_filters(list()),
               ignoreInit = TRUE)

  output$plt_filter_col_ui <- renderUI({
    ch <- names(req(qc_data()))
    selectInput("plt_filter_col", "Filter column",
                choices = c("(choose column)" = "", ch), selected = "")
  })

  output$plt_filter_val_ui <- renderUI({
    df <- req(qc_data())
    col <- input$plt_filter_col
    if (is.null(col) || col == "") {
      return(helpText(class = "small text-muted",
                      "Pick a column, then tick the values to keep."))
    }
    # Trim here as well as in plot_source(), so entries such as
    # "Single_Cry9Ca " and "Single_Cry9Ca" are the same value on both sides.
    vals <- trimws(as.character(df[[col]]))
    lv <- sort(unique(vals[!is.na(vals)]))
    selectizeInput("plt_filter_vals",
                   paste0("Keep values in ‘", col, "’ (", length(lv), " levels)"),
                   choices = lv, selected = lv, multiple = TRUE,
                   options = list(placeholder = "Select one or more values"))
  })

  # Add the current column + values as a filter chip
  observeEvent(input$plt_add_filter, {
    col  <- input$plt_filter_col
    vals <- input$plt_filter_vals
    if (is.null(col) || col == "" || length(vals) == 0) return()

    current <- plot_filters()
    same_col <- vapply(current, function(f) f$column, character(1)) == col
    current[same_col] <- NULL                       # one filter per column
    current[[length(current) + 1]] <- list(column = col, values = vals)
    plot_filters(current)

    updateSelectInput(session, "plt_filter_col", selected = "")
    updateSelectizeInput(session, "plt_filter_vals",
                         choices = character(0), selected = character(0))
  })

  # Render the active filters as removable chips
  output$plt_filter_chips_ui <- renderUI({
    flt <- plot_filters()
    if (length(flt) == 0) {
      return(helpText(class = "small text-muted mb-0",
                      "No filters added yet."))
    }
    tagList(lapply(seq_along(flt), function(i) {
      f <- flt[[i]]
      div(class = paste("alert alert-secondary d-flex justify-content-between",
                        "align-items-center py-1 px-2 mb-1 small"),
          span(tags$strong(f$column), ": ",
               paste(f$values, collapse = ", ")),
          actionButton(paste0("plt_rm_filter_", i), HTML("&times;"),
                       class = "btn-close btn-sm"))
    }))
  })

  # Remove a single filter chip
  observe({
    flt <- plot_filters()
    lapply(seq_along(flt), function(i) {
      observeEvent(input[[paste0("plt_rm_filter_", i)]], {
        current <- plot_filters()
        if (i <= length(current)) {
          current[[i]] <- NULL
          plot_filters(current)
        }
      }, ignoreInit = TRUE, once = TRUE)
    })
  })

  # Rows that feed the plot: QC-passed data + every plot-specific filter (AND)
  plot_source <- reactive({
    df <- req(clean_data())
    for (f in plot_filters()) {
      col <- f$column
      if (!col %in% names(df)) next
      keep <- trimws(as.character(df[[col]])) %in% trimws(f$values)
      keep[is.na(keep)] <- FALSE
      df <- df[keep, , drop = FALSE]
    }
    validate(need(nrow(df) > 0, "No rows left after filtering — widen the filters."))
    df
  })

  # TRUE when the y variable is handled by the split: the plot then works on
  # per-level columns and the split column becomes a plot factor.
  plot_split_active <- reactive({
    spec <- split_spec()
    !is.null(spec) && length(spec$vars) > 0 &&
      isTRUE(input$plot_y %in% spec$vars)
  })

  # -- 2/3/4. x-axis, fill (interaction), facet pickers ------------------------
  # Candidate plot factors: columns with a manageable number of levels.
  plot_factor_choices <- reactive({
    df <- req(plot_source())
    nms <- names(df)
    # unique() on non-NA values, robust to list/POSIX columns that break na.omit
    n_uniq <- vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1))
    nms[n_uniq <= 50]
  })

  output$plot_y_ui <- renderUI({
    spec <- split_spec()
    # Split variables are summarised through their per-level columns; they
    # stay selectable so they can be plotted against the split column.
    base <- union(analysis_vars(), spec$vars %||% character(0))
    selectInput("plot_y", "Y-axis variable", choices = base)
  })

  output$plot_x_ui <- renderUI({
    ch <- plot_factor_choices()
    spec <- split_spec()
    if (plot_split_active()) {
      lbl <- paste0(paste(spec$by, collapse = " x "), " (per-level columns)")
      sel <- if (identical(input$plot_x, lbl) || is.null(input$plot_x) ||
                 !input$plot_x %in% ch) lbl else input$plot_x
      selectInput("plot_x", "2. X-axis factor",
                  choices = c(setNames(lbl, lbl), ch), selected = sel)
    } else {
      sel <- intersect(c(input$plot_x, input$group_by), ch)
      if (length(sel) == 0) sel <- ch[1]
      selectInput("plot_x", "2. X-axis factor", choices = ch, selected = sel[1])
    }
  })

  output$plot_fill_ui <- renderUI({
    ch <- setdiff(plot_factor_choices(), input$plot_x %||% "")
    spec <- split_spec()
    if (plot_split_active() && !identical(input$plot_x,
                                          paste0(paste(spec$by, collapse = " x "), " (per-level columns)"))) {
      lbl <- paste0(paste(spec$by, collapse = " x "), " (per-level columns)")
      ch <- c(setNames(lbl, lbl), ch)
    }
    sel <- intersect(input$plot_fill %||% character(0), ch)
    selectizeInput("plot_fill", "3. Fill colour — interaction factor(s) (optional)",
                   choices = ch, selected = sel, multiple = TRUE,
                   options = list(placeholder = "None (single bar per x level)"))
  })

  output$plot_facet_ui <- renderUI({
    ch <- setdiff(plot_factor_choices(),
                  c(input$plot_x %||% "", input$plot_fill %||% character(0)))
    sel <- intersect(input$plot_facet %||% character(0), ch)
    selectizeInput("plot_facet", "4. Facet variable(s) (optional)",
                   choices = ch, selected = sel,
                   multiple = TRUE,
                   options = list(placeholder = "None (single panel)"))
  })

  # Rows control for facet_wrap: shown only when a facet variable is chosen.
  # Empty (NA) keeps facet_wrap's automatic layout, so existing plots are
  # unchanged unless the user picks a value.
  output$plot_facet_nrow_ui <- renderUI({
    if (length(input$plot_facet %||% character(0)) == 0) return(NULL)
    numericInput("plot_facet_nrow", "Facet rows (optional)",
                 value = NA, min = 1, max = 20, step = 1)
  })

  # Raw rows reshaped to the four plot aesthetics; x/fill/facet are factors.
  # Several interaction factors are combined into one fill variable
  # (e.g. construct "x" GOI), and several facet variables into one panel
  # variable — same idea as interaction(a, b) in base R.
  #
  # Split mode (y is a split variable and the split column is x or fill):
  # the data is first pivoted to one row per remaining factor combination,
  # and each split level contributes its own "level: variable" column — so
  # the per-level values stay separate instead of being averaged together.
  plot_raw <- reactive({
    df <- req(plot_source())
    req(input$plot_y, input$plot_x)
    spec <- split_spec()
    split_lbl <- if (!is.null(spec)) paste0(paste(spec$by, collapse = " x "), " (per-level columns)") else NULL

    if (plot_split_active() &&
        (identical(input$plot_x, split_lbl) ||
         split_lbl %in% (input$plot_fill %||% character(0)))) {

      # split column sits on x, or is prepended to the fill interaction
      on_x <- identical(input$plot_x, split_lbl)
      fill_cols <- setdiff(input$plot_fill %||% character(0), split_lbl)
      x_cols    <- if (on_x) character(0) else input$plot_x
      facet_cols <- input$plot_facet %||% character(0)

      grp <- c(x_cols, fill_cols, facet_cols)
      validate(need(all(grp %in% names(df)), "Plot factor not found in the data."))

      # One row per replicate, tagged with its level-combination, keeping
      # only the y variable of the split — replicate identity is preserved
      # for n/sd. The level label is the interaction of the split factor(s).
      long <- df %>%
        mutate(across(all_of(grp), ~ trimws(as.character(.x))))
      if (length(spec$by) == 1) {
        long$.lvl <- trimws(as.character(long[[spec$by]]))
      } else {
        facs <- lapply(spec$by, function(b) trimws(as.character(long[[b]])))
        long$.lvl <- do.call(paste, c(facs, sep = " · "))
      }
      long <- long %>%
        filter(!is.na(.lvl), nzchar(.lvl)) %>%
        select(all_of(c(grp, ".lvl")), y = all_of(input$plot_y))

      combine_levels <- function(cols, data = long) {
        cols <- intersect(cols, names(data))
        if (length(cols) == 0) return(factor("(all)"))
        f <- lapply(cols, function(v) trimws(as.character(data[[v]])))
        factor(do.call(paste, c(f, sep = " x ")))
      }

      out <- data.frame(
        x     = if (on_x) factor(long$.lvl, levels = spec$levels)
                else combine_levels(x_cols),
        y     = long$y,
        fill  = if (on_x) combine_levels(fill_cols)
                else factor(do.call(paste,
                         c(list(trimws(long$.lvl)),
                           lapply(fill_cols, function(v)
                             trimws(as.character(long[[v]]))),
                           sep = " x "))),
        facet = combine_levels(facet_cols),
        stringsAsFactors = FALSE
      )
    } else {
      validate(need(input$plot_x %in% names(df), "X factor not found."))
      validate(need(input$plot_y %in% names(df), "Y variable not found."))

      combine_levels <- function(cols) {
        cols <- intersect(cols, names(df))
        if (length(cols) == 0) return(factor("(all)"))
        f <- lapply(cols, function(v) trimws(as.character(df[[v]])))
        factor(do.call(paste, c(f, sep = " x ")))
      }

      out <- data.frame(
        x     = factor(trimws(as.character(df[[input$plot_x]]))),
        y     = df[[input$plot_y]],
        fill  = combine_levels(input$plot_fill  %||% character(0)),
        facet = combine_levels(input$plot_facet %||% character(0)),
        stringsAsFactors = FALSE
      )
    }

    out <- out[!is.na(out$x) & !is.na(out$y) &
                 !is.na(out$fill) & !is.na(out$facet), ]
    validate(need(nrow(out) > 0, "No complete rows to plot."))
    out
  })

  # Mean / error bar / n within each plotted cell: x x fill x facet
  plot_summary <- reactive({
    df  <- req(plot_raw())
    err <- input$error_type %||% "se"

    s <- df %>%
      group_by(x, fill, facet) %>%
      summarise(
        n    = sum(!is.na(y)),
        mean = mean(y, na.rm = TRUE),
        sd   = sd(y, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(se  = sd / sqrt(n),
             err = if (err == "sd") sd else se)

    validate(need(nrow(s) > 0, "Nothing to plot."))
    s
  })

  bar_plot_obj <- reactive({
    s <- req(plot_summary())
    y <- input$plot_y
    spec <- split_spec()
    split_lbl <- if (!is.null(spec)) paste0(paste(spec$by, collapse = " x "), " (per-level columns)") else NULL
    x_is_split <- plot_split_active() && identical(input$plot_x, split_lbl)
    has_fill  <- length(input$plot_fill  %||% character(0)) > 0 &&
                 length(levels(s$fill)) > 1
    has_facet <- length(input$plot_facet %||% character(0)) > 0

    dodge <- position_dodge(width = 0.85)

    p <- ggplot(s, aes(x = x, y = mean, fill = fill)) +
      geom_col(position = dodge, width = 0.8,
               colour = "grey30", linewidth = 0.2) +
      geom_errorbar(
        aes(ymin = pmax(mean - err, 0), ymax = mean + err),
        position = dodge, width = 0.25, linewidth = 0.5, na.rm = TRUE
      )

    # 5. optional jittered raw points, dodged to sit on their own bar
    if (isTRUE(input$plot_jitter)) {
      p <- p + geom_point(
        data = req(plot_raw()),
        aes(x = x, y = y, fill = fill),
        position = position_jitterdodge(jitter.width = 0.25,
                                        dodge.width = 0.85,
                                        seed = 42),
        shape = 21, size = 1.6, alpha = 0.65,
        colour = "grey20", stroke = 0.2, show.legend = FALSE
      )
    }

    if (isTRUE(input$plot_show_n)) {
      p <- p + geom_text(aes(y = 0, label = paste0("n=", n)),
                         position = dodge, vjust = 1.3,
                         size = 3, colour = "grey20")
    }

    # 4. facets
    if (has_facet) {
      p <- p + facet_wrap(~ facet, scales = "free_x",
                          nrow = input$plot_facet_nrow,  # NA = automatic
                          labeller = label_wrap_gen(width = 22))
    }

    # Set2 only has 8 colours; fall back to the standard hue palette when the
    # interaction has more levels (e.g. many constructs), otherwise ggplot
    # aborts with "Insufficient values in manual scale".
    n_fill <- length(levels(s$fill))
    p <- p + if (n_fill <= 8) {
      scale_fill_brewer(palette = "Set2")
    } else {
      scale_fill_hue()
    }

    fill_lab <- if (x_is_split && has_fill) {
      paste(setdiff(input$plot_fill, split_lbl), collapse = " x ")
    } else if (has_fill) {
      sub(" \\(per-level columns\\)$", "",
          paste(input$plot_fill, collapse = " x "))
    } else NULL

    p +
      scale_y_continuous(expand = expansion(mult = c(0.12, 0.15))) +
      coord_cartesian(clip = "off") +
      labs(x = sub(" \\(per-level columns\\)$", "", input$plot_x),
           y = paste0("Mean ", y),
           fill = fill_lab) +
      theme_bw(base_size = 13) +
      theme(
        legend.position = if (has_fill) "top" else "none",
        axis.text.x = element_text(angle = 30, hjust = 1),
        panel.grid.minor = element_blank()
      )
  })

  output$bar_plot <- renderPlot(bar_plot_obj())

  output$dl_plot <- downloadHandler(
    filename = function() paste0("barplot_", input$plot_y, "_", Sys.Date(), ".png"),
    content = function(file) {
      ggsave(file, bar_plot_obj(), width = input$plot_width,
             height = input$plot_height, dpi = 300)
    }
  )
}

shinyApp(ui, server)
