# app.R: EMA
# UI layout and reactive wiring only. All statistics live in R/.

library(shiny)
library(bslib)
library(ggplot2)

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = TRUE)

has_dt <- requireNamespace("DT", quietly = TRUE)

TYPE_COLOURS <- c(Continuous = "primary", Count = "success", Binary = "warning", Categorical = "info")
STATUS_CLASSES <- c(Pass = "text-bg-success", Fail = "text-bg-danger", Warning = "text-bg-warning")

# Questions a student asks; the values stay the family names used by the server.
FAMILY_CHOICES <- c("Are two variables related? (Correlation)" = "Correlation",
                    "Do groups differ? (Group Comparisons)" = "Group Comparisons",
                    "What predicts a response? (Regression)" = "Regression")

# ---- Theme ---------------------------------------------------------------------
# Web fonts are linked from Google (local = FALSE), so the server never needs the
# internet to start; offline, the browser falls back to the system fonts.

make_theme <- function(web_fonts = TRUE) {
  fonts <- if (web_fonts) {
    list(
      base_font = font_collection(font_google("Inter", wght = c(400, 500, 600), local = FALSE),
                                  "system-ui", "-apple-system", "Segoe UI", "sans-serif"),
      heading_font = font_collection(font_google("Source Serif 4", wght = 600, local = FALSE),
                                     "Georgia", "serif"),
      code_font = font_collection(font_google("JetBrains Mono", local = FALSE),
                                  "Consolas", "Menlo", "monospace")
    )
  } else {
    list()
  }
  do.call(bs_theme, c(list(
    version = 5,
    bg = "#F5F8F6", fg = "#1F2A27",
    primary = "#1F6B4A", secondary = "#4A5A57", success = "#2E7D5B",
    info = "#1B5E86", warning = "#E8A33D", danger = "#A93226",
    font_scale = 0.95,
    "border-radius" = "0.6rem", "border-radius-lg" = "0.9rem",
    "border-color" = "#DCE5E1", "card-border-color" = "#DCE5E1",
    "card-cap-bg" = "#EEF4F0", "card-spacer-y" = "1rem",
    "nav-link-color" = "#4A5A57", "nav-underline-link-active-color" = "#1F6B4A",
    "input-border-color" = "#C5D3CD", "input-focus-border-color" = "#1F6B4A",
    "focus-ring-color" = "rgba(31,107,74,.25)"
  ), fonts))
}

app_theme <- tryCatch(make_theme(TRUE), error = function(e) make_theme(FALSE))

# ---- UI helpers ----------------------------------------------------------------

# fill = FALSE: in a full-screen card a fill item may shrink below its rows, which then
# spill over the plots underneath. Tables keep their natural height; the card scrolls.
table_output <- function(id) if (has_dt) DT::DTOutput(id, fill = FALSE) else tableOutput(id)

type_badge <- function(type) {
  span(class = paste0("badge rounded-pill text-bg-", TYPE_COLOURS[[type]]), type)
}

# A keyboard-focusable word with a plain-language tooltip.
tip <- function(label, text) {
  tooltip(span(class = "ema-tip", tabindex = "0", label), text)
}

#' Optional random-effect picker for an ecological model, pre-set to a detected site column.
random_effect_select <- function(id, cols, selected = NULL, gamm = FALSE) {
  selectInput(id,
              tip(if (gamm) "Random effect: repeated sites (optional; makes it a GAMM)" else "Random effect: repeated sites (optional)",
                  paste("Samples from the same site, plot or animal are not independent (pseudo-replication).",
                        "A random effect gives each one its own baseline, so the model does not count repeated samples as new evidence.",
                        "Choose None if every row is a different site.")),
              choices = c("None", cols), selected = selected %||% "None")
}

#' One-line hint when the data has a column that looks like repeatedly sampled units.
random_effect_hint <- function(df) {
  cand <- random_effect_columns(df)
  if (length(cand) == 0) return(NULL)
  helpText(sprintf("Tip: '%s' looks like repeatedly sampled sites or units (%d groups). If so, pick it here.",
                   cand[1], length(unique(stats::na.omit(df[[cand[1]]])))))
}

empty_state <- function(icon, title, body) {
  div(class = "empty-state", role = "status",
      bsicons::bs_icon(icon, size = "2rem"),
      h5(title),
      p(body))
}

# A check name followed by a keyboard-focusable (i) button whose popover explains the
# check: what it means, why it matters, what EMA does if it fails (R/assumption_help.R).
check_with_help <- function(check, context = NULL, metric = NULL) {
  safe <- htmltools::htmlEscape(check)
  help <- assumption_help(check, context, metric)
  if (is.null(help)) return(safe)
  sprintf(paste0('%s<button type="button" class="ema-help-btn" data-bs-toggle="popover" data-bs-trigger="hover focus" ',
                 'data-bs-placement="auto" data-bs-html="true" data-bs-custom-class="ema-help-pop" ',
                 'title="%s" data-bs-content="%s" aria-label="%s">%s</button>'),
          safe,
          htmltools::htmlEscape(help$title, attribute = TRUE),
          htmltools::htmlEscape(assumption_help_html(help), attribute = TRUE),
          htmltools::htmlEscape(paste0("What does '", check, "' mean?"), attribute = TRUE),
          as.character(bsicons::bs_icon("info-circle", size = ".95em")))
}

# Plain-language card for a failed analysis, with R's own message underneath (R/error_translator.R).
error_card <- function(e) {
  tr <- translate_r_error(e)
  div(class = "ema-error-card", role = "alert",
      div(class = "ema-error-head", bsicons::bs_icon("exclamation-octagon"), " ", tr$title),
      p(class = "mb-1", tr$explanation),
      if (!is.null(tr$fix)) p(class = "mb-1", tags$strong("How to fix it: "), tr$fix),
      if (!is.null(tr$note)) p(class = "mb-1 small ema-error-note", tr$note),
      if (!is.null(tr$original)) tags$details(tags$summary("Original R message"), tags$pre(tr$original)))
}

STATUS_TIPS <- c(
  Pass = "The data meet this condition. Nothing to change.",
  Warning = "Borderline or could not be fully checked. The analysis still ran.",
  Fail = "The data do not meet this condition. The app chose a method that copes with that."
)

dropped_text <- function(n) {
  if (n == 0) "Rows with no missing values in the chosen columns."
  else sprintf("%d %s left out because a chosen column was empty.", n, if (n == 1) "row" else "rows")
}

# The result title, the method as a badge, and the plain-language rationale.
result_callout <- function(res) {
  div(class = "callout-plain",
      h5(res$title),
      p(class = "mb-2", tags$strong("Why this method? "), span(class = "badge text-bg-primary", res$selected_method)),
      p(class = "mb-0", res$rationale),
      effect_size_line(res$effect_size))
}

# "How big is the effect?" line under the interpretation (Statistical Tests only).
effect_size_line <- function(es) {
  if (is.null(es)) return(NULL)
  p(class = "mt-2 mb-0 effect-size",
    tags$strong("How big is the effect? "),
    tooltip(span(class = "badge text-bg-secondary", tabindex = "0", effect_size_text(es)),
            if (is.na(es$size)) {
              "This measure has no standard small / medium / large cut-offs."
            } else {
              paste("Small, medium and large are rules of thumb (Cohen 1988), not laws.",
                    "A p-value says whether there is evidence of an effect; the effect size says how big it is.",
                    "Whether that size matters is an ecological question, not a statistical one.")
            }),
    " ", es$sentence)
}

# Column headers of the checks table, each with a one-line explanation.
assumptions_header <- htmltools::withTags(table(
  class = "display",
  thead(tr(
    th(tabindex = 0, title = "The condition being tested, e.g. 'are the values roughly bell-shaped?'", "Check"),
    th(tabindex = 0, title = "The number the check produced (a statistic, a count, or a ratio).", "Metric"),
    th(tabindex = 0, title = "How surprising the data would be if the condition held. Usually below 0.05 means the condition fails. Blank means the check is a rule of thumb, not a test.", "p-value"),
    th(tabindex = 0, title = "Pass, Warning or Fail. Hover or focus a badge for what it means.", "Status")
  ))
))

# Count Pass / Warning / Fail rows of an assumptions table.
status_counts <- function(df) {
  s <- if (is.null(df)) character(0) else df$Status
  n_fail <- sum(s == "Fail"); n_warn <- sum(s == "Warning")
  list(pass = sum(s == "Pass"), warn = n_warn, fail = n_fail,
       level = if (n_fail > 0) "fail" else if (n_warn > 0) "warn" else "pass")
}

plural <- function(n, one, many) if (n == 1) one else many

# Alt text for a plot, read by screen readers: the plot's own title, axes and
# subtitle, plus the method, so it says what the picture shows instead of "Plot object".
plot_alt_text <- function(p, method = NULL) {
  if (!inherits(p, "ggplot")) return("Plot")
  lab <- function(x) if (is.null(x) || !nzchar(paste(x, collapse = ""))) NULL else gsub("\\s+", " ", paste(x, collapse = " "))
  get_lab <- function(name) tryCatch(lab(p$labels[[name]]), error = function(e) NULL)
  title <- get_lab("title")
  axes <- if (!is.null(get_lab("x")) && !is.null(get_lab("y"))) sprintf("%s on the vertical axis against %s on the horizontal axis", get_lab("y"), get_lab("x"))
  parts <- c(if (!is.null(title)) paste0("Plot: ", title) else "Plot",
             if (!is.null(method) && !grepl(method, paste(get_lab("subtitle"), title), fixed = TRUE)) paste0("method: ", method),
             axes, get_lab("subtitle"))
  paste0(paste(parts, collapse = ". "), ".")
}
safe_alt <- function(expr_fn) function() tryCatch(expr_fn(), error = function(e) "Plot")

# Methods that are the first choice of their branch. When one of these is the
# selected method and a check still failed, EMA did NOT switch to a safer method
# (for example a mixed model, or a failed VIF in OLS), so the summary must not say it did.
KEPT_METHOD_KEYS <- c("pearson", "student_t", "paired_t", "anova", "ols", "poisson", "logistic",
                      "lmm", "lmm_reg", "glmm_binomial", "glmm_poisson")
method_was_kept <- function(res) isTRUE((res$method_key %||% "") %in% KEPT_METHOD_KEYS)
# Mixed models that EMA did upgrade (to negative binomial or zero-inflated), but whose
# later checks (for example DHARMa) can still fail: say what changed without implying
# the new model solved every failed check.
UPGRADED_MIXED_KEYS <- c("glmm_nb", "glmm_zinb", "glmm_zip")

# Header card of the assumptions tab: what the checks say, in one short paragraph.
assumption_summary_card <- function(res, eco = FALSE) {
  cnt <- status_counts(res$assumptions_df)
  method <- res$selected_method
  what_is_check <- popover(
    tags$button(type = "button", class = "btn btn-link p-0 diag-help", `aria-label` = "What is a check?",
                bsicons::bs_icon("question-circle"), " What is a check?"),
    "Every statistical test makes promises about your data, for example 'the groups spread out similarly'.
     A check tests that promise before trusting the result. This app runs the checks first, then picks the method.",
    title = "What is a check?"
  )
  body <- switch(cnt$level,
    pass = list(icon = "check-circle", head = "All checks passed.",
                text = sprintf("The data meet the conditions for %s, so you can read its result at face value.", method)),
    warn = list(icon = "exclamation-triangle", head = "Proceed with care.",
                text = sprintf("Nothing is broken, but %d %s borderline. The result is still shown; read the Warning rows first.",
                               cnt$warn, plural(cnt$warn, "check is", "checks are"))),
    fail = list(icon = "info-circle",
                head = sprintf("%d %s failed, and that is useful.", cnt$fail, plural(cnt$fail, "check", "checks")),
                text = if (eco) {
                  sprintf("Nothing is broken. %s was still fitted, but a failed check tells you where this model may not suit the data. Read the Fail rows below.", method)
                } else if (isTRUE((res$method_key %||% "") %in% UPGRADED_MIXED_KEYS)) {
                  sprintf("A check failed, so the app moved up to %s. Read the Fail rows below: any that remain show where even this model may not fully fit the data.", method)
                } else if (method_was_kept(res)) {
                  sprintf("A check failed, but EMA has no safer alternative for this design, so %s was kept. Read the Fail rows below: they show where the result needs caution.", method)
                } else {
                  sprintf("A check failed, so the app switched to %s, which does not rely on that condition. Open the Result tab to see why.", method)
                })
  )
  div(class = paste0("diag-summary diag-summary--", cnt$level), role = "status",
      div(class = "diag-summary-icon", bsicons::bs_icon(body$icon, size = "1.5rem")),
      div(
        div(class = "diag-summary-head", body$head),
        p(class = "mb-1", body$text),
        div(class = "diag-summary-meta small",
            sprintf("%d Pass, %d Warning, %d Fail. ", cnt$pass, cnt$warn, cnt$fail), what_is_check)
      ))
}

# One value box that rolls the assumption checks up to the worst status.
status_value_box <- function(res, eco = FALSE) {
  cnt <- status_counts(res$assumptions_df)
  lab <- switch(cnt$level, pass = "All passed", warn = "Proceed with care", fail = if (eco || method_was_kept(res)) "Some checks failed" else "Safer method used")
  value_box(
    title = "Assumption checks",
    value = tags$span(class = "fs-5", lab),
    p(sprintf("%d Pass, %d Warning, %d Fail", cnt$pass, cnt$warn, cnt$fail)),
    showcase = bsicons::bs_icon(switch(cnt$level, pass = "check-circle", warn = "exclamation-triangle", fail = "info-circle")),
    theme = if (cnt$level == "pass") "success" else "warning",
    class = paste0("vb-status vb-status--", cnt$level)
  )
}

# The "New to R?" mini-lesson shown above the code.
code_lesson <- function(id) {
  accordion(
    id = id, open = FALSE, class = "code-lesson",
    accordion_panel(
      "New to R? How to read this code", value = "lesson",
      tags$dl(
        tags$dt("Lines starting with #"),
        tags$dd("These are comments: notes for humans. R ignores them. Read them like captions."),
        tags$dt("The arrow <-"),
        tags$dd("x <- 5 means 'store 5 in a box named x'. Later lines reuse the box by name."),
        tags$dt("Function calls"),
        tags$dd("t.test(y ~ g, data = d) is a function (t.test) with inputs in parentheses. y ~ g reads 'y explained by g'."),
        tags$dt("Running it yourself"),
        tags$dd("Download the .R script, open it in RStudio, and click Source. It lists the packages it needs at the top,",
                "and stops with a message if one is missing.")
      )
    )
  )
}

copy_button <- function(target_id) {
  tags$button(type = "button", class = "btn btn-outline-secondary btn-sm copy-code",
              onclick = sprintf("emaCopyCode('%s', this)", target_id),
              bsicons::bs_icon("clipboard"), " Copy code")
}

# "How to read this plot": one or two sentences under the main result plot.
plot_note_ui <- function(text) {
  if (is.null(text)) return(NULL)
  helpText(class = "plot-note mt-1 mb-0", tags$strong("How to read this plot: "), text)
}

# Header of a results table: hovering or focusing a column name explains it.
results_header <- function(cols) {
  htmltools::withTags(table(class = "display", thead(tr(lapply(cols, function(cn) {
    help <- column_help(cn)
    if (is.na(help)) th(cn) else th(class = "col-help", tabindex = 0, title = help, cn)
  })))))
}

# One results card, built the same way for the Tests and Models tabs.
results_card <- function(tabs_id, title, download_id, rationale, plot, summary, extra, assumption_head,
                         assumptions, diag, code, lesson_id) {
  navset_card_underline(
    id = tabs_id,
    title = title,
    full_screen = TRUE,
    nav_panel(
      "Result", value = "result",
      uiOutput(rationale),
      plotOutput(plot, height = "460px"),
      uiOutput(paste0(plot, "_note")),   # "How to read this plot"
      h6(class = "mt-3", "Summary table"),
      table_output(summary),
      uiOutput(extra)
    ),
    nav_panel(
      "Are the assumptions met?", value = "assumptions",
      uiOutput(assumption_head),
      table_output(assumptions),
      uiOutput(diag)
    ),
    nav_panel(
      "Reproduce in R", value = "code",
      code_lesson(lesson_id),
      div(class = "d-flex justify-content-between align-items-center mt-3 mb-2",
          helpText(class = "mb-0", "This is the exact code behind the result above."),
          copy_button(code)),
      tags$pre(class = "code-pane", textOutput(code))
    ),
    nav_spacer(),
    nav_item(downloadButton(download_id, "Download .R script", class = "btn-primary btn-sm"))
  )
}

# RStudio-style "Import Dataset" dialog: settings on the left, live preview on the right.
import_modal <- function(file_name, opts, dataset_name) {
  modalDialog(
    title = tagList(bsicons::bs_icon("file-earmark-spreadsheet"), " Import dataset: ", tags$code(file_name)),
    size = "xl",
    easyClose = FALSE,
    layout_columns(
      col_widths = c(4, 8),
      div(
        textInput("imp_name", "Dataset name", value = dataset_name),
        selectInput("imp_sep", "Delimiter (what separates the columns)", choices = DELIMITER_LABELS,
                    selected = delimiter_key(opts$sep)),
        selectInput("imp_dec", tip("Decimal mark", "In Portugal and much of Europe, 3,5 means 3.5. Pick the one your file uses."),
                    choices = DECIMAL_LABELS, selected = opts$dec),
        checkboxInput("imp_header", "First row contains column names", value = opts$header),
        layout_columns(
          col_widths = c(6, 6),
          numericInput("imp_skip", "Skip first lines", value = opts$skip, min = 0, step = 1),
          selectInput("imp_quote", "Quote", choices = QUOTE_LABELS, selected = quote_key(opts$quote))
        ),
        textInput("imp_na", "Missing values (NA) written as", value = na_strings_text(opts$na_strings)),
        checkboxInput("imp_na_empty", "Treat empty cells as missing", value = "" %in% opts$na_strings),
        selectInput("imp_encoding", "Encoding", choices = ENCODING_LABELS, selected = opts$encoding),
        helpText("Settings were detected automatically. Portuguese / European Excel files usually use",
                 "a semicolon delimiter and a decimal comma.")
      ),
      div(
        uiOutput("imp_warnings"),
        h6("Data preview (first 50 rows)"),
        # With DT the table scrolls itself (fixed header, sideways bar always in view);
        # the plain-table fallback scrolls inside this box with a sticky header row.
        div(class = if (has_dt) "imp-preview" else "imp-scroll imp-scroll--preview", table_output("imp_preview")),
        uiOutput("imp_shape"),
        h6(class = "mt-3", "The file as plain text (first lines)"),
        div(class = "small imp-scroll imp-scroll--raw", verbatimTextOutput("imp_raw")),
        h6("R code that reads it"),
        div(class = "small", verbatimTextOutput("imp_code"))
      )
    ),
    footer = tagList(
      modalButton("Cancel"),
      actionButton("imp_confirm", "Import", class = "btn-primary", icon = icon("check"))
    )
  )
}

welcome_modal <- function() {
  modalDialog(
    title = tagList(tags$img(src = "ema-mark.svg", alt = "", class = "ema-mark-lg"),
                    "Welcome. You do not need to know R."),
    size = "l",
    easyClose = TRUE,
    p("Tired of not knowing how to use R but you still want to do statistical analysis and understand your code?",
      "Then with EMA your ecological modelling assistant you can choose the right statistical test or ecological model for your data.",
      "EMA checks that the tests you want to do are safe, explains the result and also shows you a working code that you can use for yourself."),
    tags$ol(
      class = "welcome-steps",
      tags$li(tags$strong("Pick your data."), " Use a sample dataset or upload a CSV."),
      tags$li(tags$strong("Choose a question."), " Compare groups, find a relationship, or explore an ecological model."),
      tags$li(tags$strong("Read the checks."), " Pass, Warning and Fail tell you why a method was chosen."),
      tags$li(tags$strong("Take the code."), " Copy it or download the .R script.")
    ),
    p(class = "mb-0", actionLink("features_from_welcome",
                                 tagList(bsicons::bs_icon("compass"), " See everything EMA can do"))),
    footer = tagList(
      actionButton("welcome_never", "Do not show again", class = "btn-outline-secondary"),
      actionButton("welcome_start", "Start with a sample dataset", class = "btn-primary")
    )
  )
}

# ---- UI ------------------------------------------------------------------------

ui <- page_sidebar(
  title = tagList(
    tags$span(
      class = "ema-brand",
      tags$img(src = "ema-mark-light.svg", alt = "", class = "ema-mark"),
      tags$span(class = "ema-word", "EMA"),
      tags$span(class = "ema-sub", "Ecological Modelling Assistant")
    ),
    actionButton("features_open", "What can EMA do?", icon = bsicons::bs_icon("compass"),
                 class = "btn-sm ema-nav-btn")
  ),
  window_title = "EMA",
  theme = app_theme,
  fillable = FALSE,

  tags$head(
    tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
    tags$link(rel = "stylesheet", href = "custom.css"),
    tags$script(HTML("
      function emaCopyCode(id, btn) {
        var el = document.getElementById(id);
        if (!el || !navigator.clipboard) return;
        navigator.clipboard.writeText(el.innerText).then(function () {
          var old = btn.innerHTML;
          btn.textContent = 'Copied. Paste it into RStudio.';
          setTimeout(function () { btn.innerHTML = old; }, 2500);
        });
      }
      $(document).on('shiny:connected', function () {
        Shiny.setInputValue('welcome_hidden', localStorage.getItem('ema_welcome_hidden') === '1');
      });
      Shiny.addCustomMessageHandler('ema_hide_welcome', function (m) {
        localStorage.setItem('ema_welcome_hidden', '1');
      });
      // Help popovers on assumption checks: start them after each table draw; Escape closes them.
      function emaInitHelp(root) {
        if (!window.bootstrap) return;
        $(root).find('[data-bs-toggle=\"popover\"]').each(function () {
          bootstrap.Popover.getOrCreateInstance(this);
        });
      }
      function emaHideHelp() {
        if (!window.bootstrap) return;
        document.querySelectorAll('.ema-help-btn').forEach(function (el) {
          var p = bootstrap.Popover.getInstance(el);
          if (p) p.hide();
        });
      }
      document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape') emaHideHelp(); });
      $(document).on('shiny:value', function (ev) { emaHideHelp(); });
      // Tables drawn while hidden or resized (a dialog opening, a window resize, a zoomed card)
      // must re-measure, or the fixed header no longer lines up with the columns below it.
      function emaAdjustTables() {
        if (!window.jQuery || !$.fn.dataTable) return;
        var api = $.fn.dataTable.tables({ visible: true, api: true });
        api.columns.adjust();
        // Preview: a frozen first column wider than 40% of the visible width would cover
        // the table in a small window, so unfreeze it there and freeze it again when it fits.
        $('.imp-preview table.dataTable').each(function () {
          if (!$.fn.dataTable.isDataTable(this)) return;
          var t = $(this).DataTable(), body = $(this).closest('.dataTables_scrollBody')[0];
          var cell = $(this).find('tbody tr:first td:first')[0];
          // FixedColumns only exists on a table built with it (not a one-column or wide-first-column preview).
          if (!body || !cell || !t.settings()[0]._fixedColumns || $(this).data('emaFreeze') === false) return;
          if ($(this).data('emaFreeze') === undefined) $(this).data('emaFreeze', t.fixedColumns().left() > 0);
          if (!$(this).data('emaFreeze')) return;
          var want = cell.getBoundingClientRect().width <= 0.4 * body.clientWidth ? 1 : 0;
          try { if (t.fixedColumns().left() !== want) t.fixedColumns().left(want); } catch (e) {}
        });
      }
      var emaAdjustTimer = null;
      function emaAdjustSoon(ms) { clearTimeout(emaAdjustTimer); emaAdjustTimer = setTimeout(emaAdjustTables, ms || 120); }
      $(document).on('shown.bs.modal shown.bs.tab', function () { emaAdjustSoon(50); });
      $(document).on('shiny:value', function (ev) { if (ev.name === 'imp_preview') emaAdjustSoon(200); });
      $(window).on('resize', function () { emaAdjustSoon(150); });
      document.addEventListener('bslib.card', function () { emaAdjustSoon(150); });
    "))
  ),

  sidebar = sidebar(
    width = 300,
    title = "1. Your data",
    # On a phone the data picker stays above the results instead of collapsing below them.
    open = list(desktop = "open", mobile = "always-above"),
    radioButtons("data_source", NULL,
                 choices = c("Sample dataset" = "sample", "Upload a CSV" = "upload"), inline = TRUE),
    conditionalPanel(
      "input.data_source == 'sample'",
      selectInput("sample_file", "Sample dataset", choices = sample_datasets())
    ),
    conditionalPanel(
      "input.data_source == 'upload'",
      fileInput("upload", "CSV or text file", accept = c(".csv", ".txt", ".tsv", "text/csv", "text/tab-separated-values")),
      helpText(class = "mt-n2", "You can check the delimiter, decimal mark and column names before importing."),
      uiOutput("import_reopen_ui")
    ),
    uiOutput("data_overview"),
    accordion(
      id = "data_acc", open = FALSE,
      accordion_panel(
        "Variable types", value = "types",
        helpText("How the app reads each column. Continuous: measurements. Count: whole numbers.",
                 "Binary: two values (0/1). Categorical: labels or groups."),
        uiOutput("type_badges")
      )
    ),
    actionLink("welcome_open", tagList(bsicons::bs_icon("question-circle"), " How does this app work?"),
               class = "sidebar-help"),
    actionLink("features_side", tagList(bsicons::bs_icon("compass"), " What can EMA do?"),
               class = "sidebar-help mt-1")
  ),

  div(class = "ema-steps", `aria-label` = "How the app works",
      span(class = "ema-step", span(class = "ema-step-n", "1"), "Choose"),
      span(class = "ema-step", span(class = "ema-step-n", "2"), "Check"),
      span(class = "ema-step", span(class = "ema-step-n", "3"), "Read"),
      span(class = "ema-step", span(class = "ema-step-n", "4"), "Reproduce")),

  navset_underline(
    id = "main_tabs",

    # ---- Tab 1: statistical tests ----
    nav_panel(
      "Statistical Tests",
      value = "tests",
      icon = bsicons::bs_icon("clipboard-data"),
      p(class = "tab-hint", "Question first, method second: the app picks the method for you."),
      layout_columns(
        col_widths = c(4, 8),
        fill = FALSE,
        card(
          card_header("2. Choose a question"),
          accordion(
            id = "setup_acc", multiple = TRUE, open = c("question", "variables"),
            accordion_panel(
              "What do you want to find out?", value = "question",
              selectInput("family", NULL, choices = FAMILY_CHOICES),
              uiOutput("family_help")
            ),
            accordion_panel("Pick variables", value = "variables", uiOutput("variable_inputs")),
            accordion_panel("Options", value = "options", uiOutput("paired_option"))
          )
        ),
        div(
          layout_column_wrap(
            width = "180px", fill = FALSE,
            value_box(
              title = "Method chosen",
              value = tags$span(class = "fs-5", textOutput("vb_method", inline = TRUE)),
              p("Picked because of the checks. See the Result tab."),
              showcase = bsicons::bs_icon("signpost-split"),
              theme = "primary"
            ),
            uiOutput("vb_status", container = function(...) div(class = "vb-slot", ...)),
            value_box(
              title = "Observations used",
              value = textOutput("vb_n"),
              p(textOutput("vb_dropped", inline = TRUE)),
              showcase = bsicons::bs_icon("table"),
              theme = "secondary"
            )
          ),
          results_card("test_result_tabs", "Answer", "download_script",
                       rationale = "rationale", plot = "plot", summary = "results", extra = "posthoc_block",
                       assumption_head = "assumption_summary", assumptions = "assumptions", diag = "diag_block",
                       code = "r_code", lesson_id = "lesson_tests")
        )
      )
    ),

    # ---- Tab 2: ecological models ----
    nav_panel(
      "Ecological Models",
      value = "eco",
      icon = bsicons::bs_icon("tree"),
      p(class = "tab-hint", "Pick a model, then watch the live preview update."),
      layout_columns(
        col_widths = c(5, 7),
        fill = FALSE,
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "2. Choose a model",
            tooltip(
              bsicons::bs_icon("info-circle", title = "How the ranking works"),
              "The match score comes from the shape of the data: species abundance columns, 0/1 presence columns,",
              "overdispersed counts, or a time column with population sizes. Models scoring under 50% are not a natural fit,",
              "but you can still click any of them to run it and see which diagnostics fail."
            )
          ),
          p(class = "small text-body-secondary",
            "These models are ranked by how well their data shape fits your columns.",
            "A high match is a good place to start, but you can run any of them."),
          # The ranking list is the picker; this select only carries the value for the server.
          div(class = "d-none", uiOutput("eco_model_picker")),
          uiOutput("eco_ranking"),
          uiOutput("eco_match_note"),
          accordion(
            id = "eco_acc", open = FALSE, class = "mt-3",
            accordion_panel("Columns for this model", value = "cols",
                            uiOutput("eco_model_help"),
                            uiOutput("eco_column_inputs"))
          )
        ),
        div(
          layout_column_wrap(
            width = 1/2, fill = FALSE,  # 2 x 2 grid: four boxes do not fit in one row of the 7-column panel
            value_box(
              title = "Model fitted",
              value = tags$span(class = "fs-5", textOutput("eco_vb_method", inline = TRUE)),
              p("The model you picked, fitted live. See the Result tab."),
              showcase = bsicons::bs_icon("diagram-3"),
              theme = "primary"
            ),
            uiOutput("eco_vb_status", container = function(...) div(class = "vb-slot", ...)),
            value_box(
              title = textOutput("eco_vb_metric_label"),
              value = textOutput("eco_vb_metric"),
              showcase = bsicons::bs_icon("speedometer2"),
              theme = "info"
            ),
            value_box(
              title = "Observations used",
              value = textOutput("eco_vb_n"),
              p(textOutput("eco_vb_dropped", inline = TRUE)),
              showcase = bsicons::bs_icon("table"),
              theme = "secondary"
            )
          ),
          results_card("eco_preview_tabs", NULL, "download_script_eco",
                       rationale = "eco_rationale", plot = "eco_plot", summary = "eco_summary", extra = "eco_extra_block",
                       assumption_head = "eco_assumption_summary", assumptions = "eco_assumptions", diag = "eco_diag_block",
                       code = "eco_code", lesson_id = "lesson_eco")
        )
      )
    )
  )
)

# ---- Server ----------------------------------------------------------------------

server <- function(input, output, session) {

  # Welcome ------------------------------------------------------------------------
  # Shown once per browser (the choice is kept in localStorage); the "?" link reopens it.
  observeEvent(input$welcome_hidden, {
    if (!isTRUE(input$welcome_hidden)) showModal(welcome_modal())
  }, once = TRUE)
  observeEvent(input$welcome_open, showModal(welcome_modal()))
  observeEvent(input$welcome_start, {
    updateRadioButtons(session, "data_source", selected = "sample")
    removeModal()
  })
  observeEvent(input$welcome_never, {
    session$sendCustomMessage("ema_hide_welcome", TRUE)
    removeModal()
  })

  # What can EMA do? ---------------------------------------------------------------
  # One list of every feature (R/features_page.R); "Take me there" applies its steps.
  observeEvent(input$features_open, showModal(features_modal()))
  observeEvent(input$features_side, showModal(features_modal()))
  observeEvent(input$features_from_welcome, showModal(features_modal()))
  observeEvent(input$feature_go, {
    act <- feature_actions(input$feature_go)
    req(act)
    removeModal()
    # Never swap a student's uploaded data for a sample without saying so.
    if (identical(act$data_source, "sample") && identical(input$data_source, "upload") && !is.null(imported())) {
      showNotification("Switched to a sample dataset. Your uploaded file is kept: choose 'Upload a CSV' to go back to it.",
                       type = "message", duration = 8)
    }
    if (!is.null(act$data_source)) updateRadioButtons(session, "data_source", selected = act$data_source)
    if (!is.null(act$sample)) updateSelectInput(session, "sample_file", selected = act$sample)
    if (!is.null(act$tab)) nav_select("main_tabs", act$tab)
    if (!is.null(act$family)) updateSelectInput(session, "family", selected = act$family)
    if (!is.null(act$eco_model)) updateSelectInput(session, "eco_model", selected = act$eco_model)
    if (!is.null(act$subtab)) nav_select(act$subtab_id, act$subtab)
    if (!is.null(act$panel_id)) accordion_panel_open(act$panel_id, act$panel_value)
  })

  # Data -------------------------------------------------------------------------
  # Upload goes through the import dialog: `dialog_file` is the file shown in the
  # dialog, `imported` the dataset the student confirmed with "Import".
  dialog_file <- reactiveVal(NULL)
  imported <- reactiveVal(NULL)

  open_import_dialog <- function(path, file_name, opts, dataset_name) {
    dialog_file(list(path = path, file_name = file_name))
    showModal(import_modal(file_name, opts, dataset_name))
  }

  observeEvent(input$upload, {
    opts <- tryCatch(detect_import_options(input$upload$datapath), error = function(e) default_import_options())
    open_import_dialog(input$upload$datapath, input$upload$name, opts, default_dataset_name(input$upload$name))
  })

  observeEvent(input$import_reopen, {
    imp <- imported()
    req(imp)
    open_import_dialog(imp$path, imp$file_name, imp$opts, imp$dataset_name)
  })

  output$import_reopen_ui <- renderUI({
    req(imported())
    actionButton("import_reopen", "Change import settings", icon = icon("sliders"),
                 class = "btn-outline-secondary btn-sm w-100 mb-2")
  })

  dialog_opts <- reactive({
    req(input$imp_sep, input$imp_dec, input$imp_quote, input$imp_encoding)
    import_options_from_ui(input$imp_sep, input$imp_dec, input$imp_header, input$imp_quote,
                           input$imp_na, input$imp_na_empty, input$imp_skip, input$imp_encoding)
  })

  dialog_raw <- reactive({
    f <- dialog_file()
    req(f, input$imp_encoding)
    tryCatch(read_raw_lines(f$path, 30, input$imp_encoding), error = function(e) character(0))
  })

  dialog_preview <- reactive({
    f <- dialog_file()
    req(f)
    tryCatch(read_with_options(f$path, dialog_opts(), nrows = 50), error = function(e) e)
  })

  # The whole file with the chosen settings (the preview reads only 50 rows), for the data checks.
  dialog_full <- reactive({
    f <- dialog_file()
    req(f)
    tryCatch(read_with_options(f$path, dialog_opts()), error = function(e) e)
  })

  output$imp_warnings <- renderUI({
    prev <- dialog_preview()
    msgs <- if (inherits(prev, "error")) error_one_liner(prev) else import_warnings(prev, dialog_opts(), dialog_raw())
    # Read the whole file only when the import itself looks right (no point otherwise).
    full <- if (length(msgs) == 0) dialog_full() else NULL
    notes <- if (is.null(full) || inherits(full, "error")) character(0) else data_quality_notes(full, dec = dialog_opts()$dec)
    read_box <- if (length(msgs) == 0 && length(notes) > 0) {
      div(class = "alert alert-success py-2 small", bsicons::bs_icon("check-circle"),
          " The file was read with these settings. Check the notes below and the preview, then click Import.")
    } else if (length(msgs) == 0) {
      div(class = "alert alert-success py-2 small", bsicons::bs_icon("check-circle"),
          " The columns look right. Check the preview, then click Import.")
    } else {
      div(class = "alert alert-warning py-2 small",
          tags$strong(bsicons::bs_icon("exclamation-triangle"), " This may not be read correctly:"),
          tags$ul(class = "mb-0", lapply(msgs, tags$li)))
    }
    # Data checks only once the file reads correctly: fix the import settings first.
    tagList(
      read_box,
      if (length(notes) > 0) {
        div(class = "alert alert-info py-2 small",
            tags$strong(bsicons::bs_icon("search"), " Does your data look right? Worth checking before you analyse it:"),
            tags$ul(class = "mb-0", lapply(notes, tags$li)))
      }
    )
  })

  preview_table <- function() {
    prev <- dialog_preview()
    validate(need(!inherits(prev, "error"), "Nothing to preview with these settings."))
    types <- vapply(prev, function(x) if (is.numeric(x)) "number" else if (is.logical(x)) "TRUE/FALSE" else "text",
                    character(1))
    names(prev) <- sprintf("%s (%s)", names(prev), types)
    prev
  }
  output$imp_preview <- if (has_dt) {
    DT::renderDT(preview_datatable(preview_table()))
  } else {
    renderTable(preview_table())
  }

  output$imp_shape <- renderUI({
    prev <- dialog_preview()
    req(!inherits(prev, "error"))
    tags$small(class = "text-muted", sprintf("%d column%s detected.", ncol(prev), if (ncol(prev) == 1) "" else "s"))
  })

  output$imp_raw <- renderText(paste(utils::head(dialog_raw(), 12), collapse = "\n"))

  output$imp_code <- renderText({
    f <- dialog_file()
    req(f)
    name <- clean_dataset_name(input$imp_name)
    sprintf("%s <- %s", name, import_code(f$file_name, dialog_opts()))
  })

  observeEvent(input$imp_confirm, {
    f <- dialog_file()
    req(f)
    opts <- dialog_opts()
    df <- tryCatch(load_csv(f$path, opts), error = function(e) e)
    if (inherits(df, "error")) {
      tr <- translate_r_error(df)
      showNotification(tagList(tags$strong(tr$title), p(class = "mb-1", tr$fix %||% tr$explanation),
                               if (!is.null(tr$original)) tags$details(tags$summary("Original R message"), tags$small(tr$original))),
                       type = "error", duration = 12)
      return()
    }
    imported(list(df = df, path = f$path, file_name = f$file_name,
                  dataset_name = clean_dataset_name(input$imp_name), opts = opts))
    removeModal()
  })

  data_info <- reactive({
    if (input$data_source == "upload") {
      req(imported())
      imp <- imported()
      list(df = imp$df, name = imp$file_name, dataset_name = imp$dataset_name, opts = imp$opts)
    } else {
      req(input$sample_file)
      list(df = load_csv(input$sample_file), name = basename(input$sample_file),
           dataset_name = default_dataset_name(input$sample_file), opts = default_import_options())
    }
  })
  dataset <- reactive(data_info()$df)
  profile <- reactive(profile_data(dataset()))

  output$data_overview <- renderUI({
    if (identical(input$data_source, "upload") && is.null(imported())) {
      return(empty_state("upload", "Nothing to analyse yet",
                         "Upload a CSV above, or switch to 'Sample dataset' to try the app with data we prepared."))
    }
    p <- profile()
    tags$small(class = "text-muted",
               tags$strong(data_info()$dataset_name, .noWS = "after"), ": ",
               sprintf("%d rows x %d columns. %d missing value%s; %d complete rows.",
                       p$n_rows, p$n_cols, p$n_missing, if (p$n_missing == 1) "" else "s", p$n_complete_rows))
  })

  output$type_badges <- renderUI({
    cols <- profile()$columns
    tags$div(
      class = "d-flex flex-column gap-1",
      lapply(seq_len(nrow(cols)), function(i) {
        tags$div(
          class = "d-flex justify-content-between align-items-center",
          tags$span(class = "text-truncate small", title = cols$Column[i], cols$Column[i]),
          tags$span(
            type_badge(cols$Type[i]),
            if (cols$N_Missing[i] > 0) {
              span(class = "badge rounded-pill text-bg-light border", tabindex = "0",
                   title = sprintf("%d empty %s. Rows with empty cells are left out of the analysis.", cols$N_Missing[i],
                                   plural(cols$N_Missing[i], "cell", "cells")),
                   paste(cols$N_Missing[i], "NA"))
            }
          )
        )
      })
    )
  })

  # Variable inputs -------------------------------------------------------------
  numeric_cols <- reactive(columns_of_type(profile(), c("Continuous", "Count")))
  group_cols <- reactive(columns_of_type(profile(), c("Categorical", "Binary")))
  response_cols <- reactive(columns_of_type(profile(), c("Continuous", "Count", "Binary")))

  output$variable_inputs <- renderUI({
    all_cols <- names(dataset())
    num <- numeric_cols()
    if (length(num) == 0 && input$family != "Group Comparisons") {
      return(empty_state("table", "This dataset has no numeric columns",
                         "Correlation and regression need numbers. Check that your file was read correctly with 'Change import settings'."))
    }
    switch(input$family,
      "Correlation" = tagList(
        selectInput("cor_x", "Variable X", choices = num, selected = num[1]),
        selectInput("cor_y", "Variable Y", choices = num, selected = num[min(2, length(num))])
      ),
      "Group Comparisons" = tagList(
        selectInput("grp_y", "Response (numeric)", choices = num, selected = num[1]),
        selectInput("grp_g", "Grouping variable", choices = group_cols())
      ),
      "Regression" = {
        resp <- response_cols()
        tagList(
          selectInput("reg_y", "Response (Y)", choices = resp, selected = resp[1]),
          selectizeInput("reg_x", "Predictors (X)", choices = setdiff(all_cols, resp[1]), multiple = TRUE,
                         selected = setdiff(num, resp[1])[1])
        )
      }
    )
  })

  # Keep the predictor list free of the chosen response.
  observeEvent(input$reg_y, {
    choices <- setdiff(names(dataset()), input$reg_y)
    keep <- intersect(input$reg_x, choices)
    # After a dataset switch none of the old predictors may exist: fall back to the default.
    if (length(keep) == 0) keep <- stats::na.omit(setdiff(numeric_cols(), input$reg_y)[1])
    updateSelectizeInput(session, "reg_x", choices = choices, selected = keep)
  }, ignoreInit = TRUE)

  # Paired / repeated ID (group comparisons) and the random effect (regression) live under "Options".
  output$paired_option <- renderUI({
    if (identical(input$family, "Regression")) {
      return(tagList(
        selectInput("reg_re",
                    tip("Random effect: repeated sites or individuals (optional)",
                        paste("Pick the column naming sites, plots or animals that were sampled more than once.",
                              "Samples from the same site are not independent (pseudo-replication); a random effect gives each site its own baseline,",
                              "turning the model into a mixed model (LMM / GLMM).")),
                    choices = c("None", names(dataset())), selected = "None"),
        random_effect_hint(dataset())
      ))
    }
    if (!identical(input$family, "Group Comparisons")) {
      return(helpText("This question has no extra options."))
    }
    tagList(
      selectInput("grp_id",
                  tip("Paired / repeated ID (optional)",
                      "Pick this only if the same animal, plot or site was measured more than once. It makes the comparison fairer: EMA then fits a mixed model (a GLMM for counts and 0/1 data)."),
                  choices = c("None", names(dataset())), selected = "None"),
      random_effect_hint(dataset())
    )
  })
  outputOptions(output, "paired_option", suspendWhenHidden = FALSE)

  output$family_help <- renderUI({
    txt <- switch(input$family,
      "Correlation" = "Is there a relationship between two numeric variables? Chooses Pearson, Spearman or Kendall from the data.",
      "Group Comparisons" = "Does a numeric variable differ between groups? Chooses a t-test, ANOVA or a rank-based test from the data. Set a paired ID under Options when the same units were measured more than once.",
      "Regression" = "How do predictors affect a response? Chooses linear, Gamma, robust, Poisson, negative binomial or logistic regression from the response type and diagnostics. Add a random effect under Options when sites or individuals were sampled more than once (mixed model)."
    )
    helpText(txt)
  })

  # Analysis --------------------------------------------------------------------
  # Right after the dataset or the question changes, the column pickers still hold
  # the previous choices for a moment. Wait quietly until they name columns of the
  # current dataset, instead of flashing a red "Column(s) not found" card.
  has_cols <- function(df, ...) {
    cols <- setdiff(unlist(list(...)), "None")
    all(cols %in% names(df))
  }
  result_attempt <- reactive({
    df <- dataset()
    res <- tryCatch(
      switch(input$family,
        "Correlation" = {
          req(input$cor_x, input$cor_y)
          req(has_cols(df, input$cor_x, input$cor_y))
          run_correlation(df, x = input$cor_x, y = input$cor_y)
        },
        "Group Comparisons" = {
          req(input$grp_y, input$grp_g)
          req(has_cols(df, input$grp_y, input$grp_g, input$grp_id))
          run_group_comparison(df, y = input$grp_y, g = input$grp_g,
                               paired_id = if (identical(input$grp_id, "None")) NULL else input$grp_id)
        },
        "Regression" = {
          req(input$reg_y, input$reg_x)
          req(has_cols(df, input$reg_y, input$reg_x, input$reg_re))
          req(!input$reg_y %in% input$reg_x)   # the predictor list is being cleared of the new response
          run_regression(df, y = input$reg_y, x_vars = input$reg_x, random_id = none_to_null(input$reg_re))
        }
      ),
      # One handler: with two, R nests them and the error handler would catch the re-thrown
      # req() signal, so every "waiting for inputs" moment flashed a red error card.
      error = function(e) if (inherits(e, "shiny.silent.error")) stop(e) else e
    )
    res
  })
  # Value boxes show a short "Not fitted" instead of repeating the full error message.
  result_ok <- reactive({ r <- result_attempt(); if (inherits(r, "error")) NULL else r })
  # A failed analysis is explained once, by error_card() in the Result and assumptions
  # tabs; the other outputs stay quietly empty instead of repeating R's raw message.
  result <- reactive({
    res <- result_attempt()
    req(!inherits(res, "error"))
    res
  })
  # Repeated measures with 3+ groups (lmer) never switch to a rank-based test, so their
  # normality rows get their own help text ("groups_lmm").
  stats_context <- reactive(switch(input$family %||% "", "Correlation" = "correlation",
                                   "Group Comparisons" = if (grepl("^(lmm|glmm)", result_ok()$method_key %||% "")) "groups_lmm" else "groups",
                                   "Regression" = if (grepl("^(lmm|glmm)", result_ok()$method_key %||% "")) "regression_mixed" else "regression",
                                   NULL))

  output$vb_method <- renderText(if (is.null(result_ok())) "Not fitted" else result_ok()$selected_method)
  output$vb_n <- renderText(if (is.null(result_ok())) "-" else result_ok()$n_used)
  output$vb_dropped <- renderText(if (is.null(result_ok())) "See the message in the results card." else dropped_text(result_ok()$n_dropped))
  output$vb_status <- renderUI({ req(result_ok()); status_value_box(result_ok()) })
  output$assumption_summary <- renderUI({
    res <- result_attempt()
    if (inherits(res, "error")) error_card(res) else assumption_summary_card(res)
  })
  output$rationale <- renderUI({
    res <- result_attempt()
    if (inherits(res, "error")) error_card(res) else result_callout(res)
  })

  # Diagnostic plots: a "what to look for" note, then up to two plots side by side.
  diag_outputs <- function(prefix, res_fn) {
    for (i in 1:2) local({
      k <- i
      output[[paste0(prefix, "_plot_", k)]] <- renderPlot({
        plots <- res_fn()$diag_plots
        req(length(plots) >= k)
        plots[[k]]
      }, res = 96, alt = safe_alt(function() {
        plots <- res_fn()$diag_plots
        paste("Diagnostic", plot_alt_text(plots[[k]]))
      }))
    })
    output[[paste0(prefix, "_block")]] <- renderUI({
      res <- res_fn()
      n_plots <- length(res$diag_plots)
      tagList(
        if (!is.null(res$diag_note)) p(class = "text-muted", res$diag_note),
        if (n_plots == 0) {
          if (is.null(res$diag_note)) p("No diagnostic plots for this method.")
        } else {
          do.call(layout_columns, c(
            list(col_widths = if (n_plots == 1) 12 else c(6, 6)),
            lapply(seq_len(n_plots), function(k) plotOutput(paste0(prefix, "_plot_", k), height = "420px"))
          ))
        },
        if (n_plots > 0) helpText("The code that draws these plots is at the end of the Reproduce in R tab.")
      )
    })
  }
  diag_outputs("diag", result)

  render_table <- function(expr_fn, status_col = FALSE, context_fn = function() NULL) {
    if (has_dt) {
      DT::renderDT({
        tab <- expr_fn()
        # Optional tables (post-hoc, extra) are NULL for most methods; their output can still be
        # asked to redraw once before its block disappears, so wait quietly instead of erroring.
        req(is.data.frame(tab) || is.matrix(tab))
        p_cols <- grep("^P_", names(tab), value = TRUE)
        for (pc in p_cols) tab[[pc]] <- vapply(tab[[pc]], fmt_p, character(1))
        extra_args <- list()
        if (status_col) {
          # Hand-built HTML: escape the text columns here, then add the status word as a badge
          # and an (i) help button after each check name.
          status <- tab$Status
          check <- tab$Check
          ctx <- context_fn()
          tab$Check <- vapply(seq_along(check), function(i) check_with_help(check[i], ctx, tab$Metric[i]), character(1))
          tab$Metric <- htmltools::htmlEscape(tab$Metric)
          tab$Status <- sprintf('<span class="badge %s" tabindex="0" title="%s">%s</span>', STATUS_CLASSES[status],
                                htmltools::htmlEscape(STATUS_TIPS[status], attribute = TRUE), status)
          extra_args <- list(container = assumptions_header,
                             callback = DT::JS("emaInitHelp(table.table().node()); table.on('draw', function () { emaInitHelp(table.table().node()); });"))
        } else {
          extra_args <- list(container = results_header(names(tab)))
        }
        do.call(DT::datatable, c(list(tab, rownames = FALSE, escape = !status_col,
                                      # Long tables (e.g. many pairwise comparisons) scroll inside a box
                                      # with the header fixed; short ones keep their natural height.
                                      options = if (nrow(tab) > 20) scroll_table_options("50vh", fixed_first = FALSE)
                                                else list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE)),
                                 extra_args))
      })
    } else {
      renderTable({ tab <- expr_fn(); req(is.data.frame(tab) || is.matrix(tab)); tab })
    }
  }

  output$assumptions <- render_table(function() result()$assumptions_df, status_col = TRUE, context_fn = stats_context)
  output$results <- render_table(function() result()$summary_table)
  output$posthoc <- render_table(function() result()$posthoc_table)
  output$posthoc_block <- renderUI({
    if (is.null(result()$posthoc_table)) return(NULL)
    tagList(h6(class = "mt-3", "Pairwise comparisons (post-hoc)"), table_output("posthoc"))
  })

  output$plot <- renderPlot(result()$plot_obj, res = 96,
                            alt = safe_alt(function() plot_alt_text(result()$plot_obj, result()$selected_method)))
  output$plot_note <- renderUI(plot_note_ui(plot_reading_guide(result())))
  output$r_code <- renderText(result()$r_code)

  # Each tab has its own download button (in the results card); both use this one builder.
  script_download <- function(res_fn) {
    downloadHandler(
      filename = function() script_file_name(res_fn()),
      content = function(file) write_script(res_fn(), file, data_file = data_info()$name,
                                            import_opts = data_info()$opts, dataset_name = data_info()$dataset_name)
    )
  }
  output$download_script <- script_download(result)
  output$download_script_eco <- script_download(eco_result)

  # Ecological models ------------------------------------------------------------
  eco_recs <- reactive(recommend_eco_models(dataset()))

  output$eco_ranking <- renderUI({
    tab <- eco_recs()$table
    sig <- profile()$signature
    tagList(
      tags$ol(
        class = "list-group list-group-numbered",
        lapply(seq_len(nrow(tab)), function(i) {
          selected <- identical(input$eco_model, tab$Key[i])
          pick_js <- sprintf("document.getElementById('eco_model').selectize.setValue('%s'); Shiny.setInputValue('eco_clicked', '%s', {priority: 'event'})",
                             tab$Key[i], tab$Key[i])
          tags$li(
            class = paste("list-group-item list-group-item-action d-flex justify-content-between align-items-start eco-rank-row",
                          if (selected) "active" else if (!tab$Suited[i]) "eco-rank-row--weak"),
            role = "button", tabindex = "0", `aria-pressed` = tolower(as.character(selected)),
            title = "Click to run this model",
            onclick = pick_js,
            onkeydown = sprintf("if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); %s }", pick_js),
            div(class = "ms-2 me-auto",
                div(class = "fw-semibold", tab$Model[i]),
                tags$small(tab$Evidence[i]),
                if (!tab$Suited[i]) div(class = "eco-rank-warn", bsicons::bs_icon("exclamation-triangle"), " Not a natural fit")),
            span(class = paste("badge rounded-pill", if (tab$Suited[i]) "text-bg-success" else "text-bg-light border"),
                 sprintf("%d%% match", tab$Score[i]))
          )
        })
      ),
      tags$small(class = "text-muted d-block mt-2",
                 tags$strong("Detected data signatures: "), paste(sig$Signature, collapse = " · "))
    )
  })

  output$eco_model_picker <- renderUI({
    tab <- eco_recs()$table
    choices <- stats::setNames(tab$Key, sprintf("%d. %s (%d%% match%s)", seq_len(nrow(tab)), tab$Model, tab$Score,
                                                ifelse(tab$Suited, "", ", not a natural fit")))
    selectInput("eco_model", "Ecological model (ranked; you can run any of them)", choices = choices, selected = tab$Key[1])
  })

  # The hidden select and the column inputs must exist even while their panels are collapsed.
  outputOptions(output, "eco_model_picker", suspendWhenHidden = FALSE)

  # Picking a model in the ranking opens the column settings for it.
  observeEvent(input$eco_clicked, accordion_panel_open("eco_acc", "cols"))

  output$eco_model_help <- renderUI({
    req(input$eco_model)
    helpText(ECO_MODEL_HELP[[input$eco_model]])
  })

  # A poorly matched choice still runs; this note says why it ranked low.
  output$eco_match_note <- renderUI({
    req(input$eco_model)
    tab <- eco_recs()$table
    req(input$eco_model %in% tab$Key)
    m <- model_match(input$eco_model, tab)
    if (m$suited) return(NULL)
    div(class = "alert alert-warning py-2 small", role = "alert",
        bsicons::bs_icon("exclamation-triangle"), tags$strong(" Not a natural fit for this data. "),
        match_explanation(input$eco_model, tab),
        " It will still run: open the 'Are the assumptions met?' tab to see what breaks.")
  })

  # Inputs get one id per model, so switching models never reuses stale choices.
  output$eco_column_inputs <- renderUI({
    req(input$eco_model)
    df <- dataset()
    def <- eco_recs()$defaults[[input$eco_model]]
    all_cols <- names(df)
    num <- all_cols[vapply(df, is.numeric, logical(1))]
    switch(input$eco_model,
      nmds = tagList(
        selectizeInput("nmds_species", "Species (abundance) columns", choices = num, selected = def$species_cols, multiple = TRUE),
        selectizeInput("nmds_env", "Environmental variables to fit as arrows (optional)", choices = all_cols,
                       selected = def$env_cols, multiple = TRUE),
        selectInput("nmds_group", "Colour sites by (optional)", choices = c("None", all_cols), selected = def$group_col %||% "None")
      ),
      constrained = tagList(
        selectizeInput("con_species", "Species (abundance) columns", choices = num, selected = def$species_cols, multiple = TRUE),
        selectizeInput("con_env", "Environmental predictors", choices = all_cols, selected = def$env_cols, multiple = TRUE),
        radioButtons("con_method", "Method",
                     choices = c("Choose from gradient length" = "auto", "CCA" = "cca", "RDA" = "rda"), selected = "auto")
      ),
      sdm = tagList(
        selectInput("sdm_response", "Presence / absence (0/1) column", choices = all_cols, selected = def$response),
        selectizeInput("sdm_predictors", "Habitat predictors (the first numeric one is plotted)", choices = all_cols,
                       selected = def$predictors, multiple = TRUE)
      ),
      count = tagList(
        selectInput("cnt_response", "Count column", choices = num, selected = def$response),
        selectizeInput("cnt_predictors", "Predictors", choices = all_cols, selected = def$predictors, multiple = TRUE),
        random_effect_select("cnt_group", all_cols, def$group_col)
      ),
      ode = tagList(
        selectInput("ode_time", "Time column", choices = num, selected = def$time_col),
        selectInput("ode_pop1", "Population 1 (prey, or the only population)", choices = num, selected = def$pop_cols[1]),
        selectInput("ode_pop2", "Population 2 (predator; None = logistic growth)", choices = c("None", num),
                    selected = if (length(def$pop_cols) >= 2) def$pop_cols[2] else "None")
      ),
      lm = tagList(
        selectInput("lm_response", "Response (Y)", choices = num, selected = def$response),
        selectizeInput("lm_predictors", "Predictors (X)", choices = all_cols, selected = def$predictors, multiple = TRUE)
      ),
      gam = tagList(
        selectInput("gam_response", "Response (continuous, count or 0/1)", choices = all_cols, selected = def$response),
        selectizeInput("gam_predictors",
                       tip("Predictors (numeric ones get a smooth curve)",
                           "Each numeric predictor with 6 or more different values gets a smooth curve s(x) that can bend; text predictors stay ordinary (fixed) effects. The first one is plotted."),
                       choices = all_cols, selected = def$predictors, multiple = TRUE),
        random_effect_select("gam_group", all_cols, def$group_col, gamm = TRUE)
      )
    )
  })

  outputOptions(output, "eco_column_inputs", suspendWhenHidden = FALSE)

  eco_config <- reactive({
    req(input$eco_model)
    key <- input$eco_model
    # A single-choice input per model shows its inputs have been drawn.
    ready <- switch(key, nmds = input$nmds_group, constrained = input$con_method, sdm = input$sdm_response,
                    count = input$cnt_group, ode = input$ode_time, lm = input$lm_response, gam = input$gam_group)
    req(ready)
    cfg <- switch(key,
      nmds = list(species_cols = input$nmds_species, env_cols = input$nmds_env, group_col = none_to_null(input$nmds_group)),
      constrained = list(species_cols = input$con_species, env_cols = input$con_env, method = input$con_method),
      sdm = list(response = input$sdm_response, predictors = input$sdm_predictors),
      count = list(response = input$cnt_response, predictors = input$cnt_predictors, group_col = none_to_null(input$cnt_group)),
      ode = list(time_col = input$ode_time, pop_cols = c(input$ode_pop1, none_to_null(input$ode_pop2))),
      lm = list(response = input$lm_response, predictors = input$lm_predictors),
      gam = list(response = input$gam_response, predictors = input$gam_predictors, group_col = none_to_null(input$gam_group))
    )
    list(key = key, args = cfg, used = unlist(cfg[setdiff(names(cfg), "method")], use.names = FALSE))
  })
  # Wait for the user to stop clicking before refitting (NMDS and ODE fits take a moment).
  eco_config_slow <- debounce(eco_config, 600)

  eco_attempt <- reactive({
    cfg <- eco_config_slow()
    df <- dataset()
    req(all(cfg$used %in% names(df)))   # inputs still show the previous dataset's columns
    res <- withProgress(message = "Fitting the model...", value = 0.5, tryCatch(
      do.call(run_eco_model, c(list(key = cfg$key, df = df, recommendations = eco_recs()$table), cfg$args)),
      # One handler: with two, R nests them and the error handler would catch the re-thrown
      # req() signal, so every "waiting for inputs" moment flashed a red error card.
      error = function(e) if (inherits(e, "shiny.silent.error")) stop(e) else e
    ))
    res
  })
  eco_ok <- reactive({ r <- eco_attempt(); if (inherits(r, "error")) NULL else r })
  eco_result <- reactive({
    res <- eco_attempt()
    req(!inherits(res, "error"))
    res
  })

  output$eco_vb_method <- renderText(if (is.null(eco_ok())) "Not fitted" else eco_ok()$selected_method)
  output$eco_vb_n <- renderText(if (is.null(eco_ok())) "-" else eco_ok()$n_used)
  output$eco_vb_dropped <- renderText(if (is.null(eco_ok())) "See the message in the results card." else dropped_text(eco_ok()$n_dropped))
  output$eco_vb_status <- renderUI({ req(eco_ok()); status_value_box(eco_ok(), eco = TRUE) })
  output$eco_assumption_summary <- renderUI({
    res <- eco_attempt()
    if (inherits(res, "error")) error_card(res) else assumption_summary_card(res, eco = TRUE)
  })
  output$eco_vb_metric_label <- renderText(if (is.null(eco_ok())) "Headline result" else eco_ok()$headline$label)
  output$eco_vb_metric <- renderText(if (is.null(eco_ok())) "-" else eco_ok()$headline$value)

  output$eco_rationale <- renderUI({
    res <- eco_attempt()
    if (inherits(res, "error")) error_card(res) else result_callout(res)
  })

  output$eco_assumptions <- render_table(function() eco_result()$assumptions_df, status_col = TRUE,
                                         context_fn = function() paste0("eco_", eco_config_slow()$key))
  output$eco_summary <- render_table(function() eco_result()$summary_table)
  output$eco_extra <- render_table(function() eco_result()$extra_table)
  output$eco_extra_block <- renderUI({
    res <- eco_result()
    if (is.null(res$extra_table)) return(NULL)
    tagList(h6(class = "mt-4", res$extra_table_title), table_output("eco_extra"))
  })

  output$eco_plot <- renderPlot(eco_result()$plot_obj, res = 96,
                                alt = safe_alt(function() plot_alt_text(eco_result()$plot_obj, eco_result()$selected_method)))
  output$eco_plot_note <- renderUI(plot_note_ui(plot_reading_guide(eco_result(), eco = TRUE)))
  diag_outputs("eco_diag", eco_result)
  output$eco_code <- renderText(eco_result()$r_code)
}

shinyApp(ui, server)
