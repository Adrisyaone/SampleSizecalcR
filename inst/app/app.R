library(shiny)
library(bslib)

options(SampleSizeCalcR.ascii = FALSE)
has_dt <- requireNamespace("DT", quietly = TRUE)
# Some DT builds (e.g. Debian's) lack the Bootstrap stylesheets; fall back to the plain DataTables style there
dt_style <- if (has_dt && nzchar(system.file("htmlwidgets/lib/datatables/css/dataTables.bootstrap5.min.css", package = "DT"))) "auto" else "default"

theme <- bs_theme(
  version = 5, primary = "#2F6DB3", secondary = "#5B6B7F", success = "#3E8E5E", danger = "#B5473A",
  base_font = font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  code_font = font_collection("JetBrains Mono", "SFMono-Regular", "Menlo", "Consolas", "monospace"),
  font_scale = 0.95
)

table_out <- function(id) if (has_dt) DT::DTOutput(id) else tableOutput(id)
render_tab <- function(f) {
  if (has_dt) {
    DT::renderDT({
      df <- f()
      wide_cols <- which(names(df) %in% c("reason", "scenario")) - 1
      DT::datatable(df, rownames = FALSE, escape = FALSE, fillContainer = FALSE, style = dt_style,
                    options = list(dom = "tip", pageLength = 12, ordering = TRUE,
                                   columnDefs = if (length(wide_cols)) list(list(className = "wrap-col", targets = wide_cols)) else list()))
    })
  } else renderTable(f(), sanitize.text.function = function(x) x)
}

js <- "
function appCopy(id){
  var el = document.getElementById(id);
  if (!el) return;
  navigator.clipboard.writeText(el.innerText).then(function(){
    Shiny.setInputValue('copied', id, {priority: 'event'});
  });
}"

# ---- pages -------------------------------------------------------------------------

page_start <- nav_panel("Start", value = "start", icon = icon("compass"),
  div(class = "hero",
    h2("Sample size, power and the methods paragraph"),
    p("Describe your study below. The app recommends a design, calculates the sample size, and writes the sample size paragraph for your protocol or paper."),
    p(class = "hero-sub", "Every result shows its formula and the original paper it comes from (Calculate page, Formula and source tab).")),
  layout_columns(col_widths = c(5, 7),
    card(card_header("1. Describe your study"),
      selectInput("a_design", "Study design",
        list("Observational" = c("Survey or cross-sectional" = "survey", "Case-control" = "case-control",
                                 "Matched case-control" = "matched case-control", "Cohort" = "cohort"),
             "Trials" = c("Randomised trial (parallel groups)" = "trial", "Crossover trial" = "crossover",
                          "Stepped-wedge cluster trial" = "stepped wedge", "Single-arm phase II trial" = "phase2"),
             "Diagnostic, reliability and agreement" = c("Diagnostic accuracy (sensitivity, specificity)" = "diagnostic",
                                            "ROC curve (AUC)" = "roc", "Reliability (intraclass correlation)" = "reliability",
                                            "Agreement (kappa, or Bland-Altman limits)" = "agreement"),
             "Association and prediction" = c("Correlation" = "correlation", "Regression" = "regression",
                                              "Developing a prediction model" = "prediction"),
             "Other" = c("Lot quality assurance sampling (LQAS)" = "lqas"))),
      # Each question below appears only when it can change the recommendation
      uiOutput("a_outcome_ui"),
      uiOutput("a_aim_ui"),
      uiOutput("a_groups_ui"),
      uiOutput("a_checks_ui")
    ),
    card(card_header("2. Recommended design"),
      uiOutput("rec_ui"),
      card_footer(actionButton("use_rec", "Use this design", class = "btn-primary", icon = icon("arrow-right"))))
  )
)

page_calc <- nav_panel("Calculate", value = "calc", icon = icon("calculator"),
  layout_sidebar(fillable = FALSE,
    sidebar = sidebar(width = 370, open = "always",
      selectInput("fun", "Design", fun_choices, selected = "ss_rct_binary"),
      conditionalPanel("output.solve_multi",
        radioButtons("solve", "Solve for", solve_choices("ss_rct_binary"))),
      conditionalPanel("input.solve != 'n'",
        numericInput("n_fixed", "Sample size you have (first group, or the control arm)", 100, min = 2)),
      uiOutput("inputs"),
      # Adjustments and clustering inflate a required sample size, so they appear only when solving for n
      conditionalPanel("input.solve == 'n' && output.adj_any",
        accordion(open = FALSE,
          accordion_panel("Adjustments", icon = icon("sliders"), uiOutput("adj_ui")))),
      conditionalPanel("input.solve == 'n' && output.cl_able",
        accordion(open = FALSE,
          accordion_panel("Cluster randomisation", icon = icon("people-group"),
            checkboxInput("cl_on", "Randomise clusters instead of individuals"),
            conditionalPanel("input.cl_on",
              numericInput("cl_icc", "Intracluster correlation (ICC)", 0.02, min = 0, max = 1, step = 0.005),
              numericInput("cl_k", "Clusters available per arm (blank = calculate)", NA, min = 2),
              conditionalPanel("input.cl_k === null || input.cl_k === ''",
                numericInput("cl_m", "Mean cluster size", 20, min = 2)),
              numericInput("cl_cv", "Coefficient of variation of cluster size", 0, min = 0, step = 0.1)))))
    ),
    uiOutput("valueboxes"),
    card(card_header("Result"), verbatimTextOutput("result")),
    navset_card_tab(
      nav_panel("Power or precision curve", plotOutput("curve", height = "340px")),
      nav_panel("Formula and source", withMathJax(uiOutput("formula_ui"))),
      nav_panel("Step by step", verbatimTextOutput("explain")),
      nav_panel("Formula variants", p(class = "text-muted small", "The same design under every available formula, so you can see how much the choice matters."), verbatimTextOutput("methods_cmp")),
      nav_panel("Reviewer checks", uiOutput("checks"))
    )
  )
)

page_scen <- nav_panel("Scenarios", value = "scen", icon = icon("table-cells"),
  layout_sidebar(fillable = FALSE,
    sidebar = sidebar(width = 370, open = "always",
      p(class = "small text-muted", "Vary up to three inputs of the current design. Every combination is calculated and checked against your limits."),
      uiOutput("sc_vary_ui"),
      radioButtons("sc_combine", "Combine values", c("Every combination" = "grid", "Row by row (paired)" = "paired"), inline = TRUE),
      h6("Feasibility limits"),
      layout_columns(fill = FALSE, col_widths = c(6, 6),
        numericInput("sc_max", "Largest total n", NA, min = 1),
        conditionalPanel("output.multi_group", numericInput("sc_maxg", "Largest group", NA, min = 1))),
      layout_columns(fill = FALSE, col_widths = c(6, 6),
        numericInput("sc_rate", "Recruited per month", NA, min = 0),
        conditionalPanel("input.sc_rate !== null && input.sc_rate !== ''",
          numericInput("sc_months", "Months available", NA, min = 0))),
      layout_columns(fill = FALSE, col_widths = c(6, 6),
        numericInput("sc_cost", "Cost per participant", NA, min = 0),
        conditionalPanel("input.sc_cost !== null && input.sc_cost !== ''",
          numericInput("sc_budget", "Budget", NA, min = 0))),
      selectInput("sc_chart", "Chart", c("Grid (heatmap)" = "heatmap", "Lines" = "line", "Power curves" = "power")),
      actionButton("sc_run", "Run scenarios", class = "btn-primary w-100", icon = icon("play"))
    ),
    uiOutput("sc_boxes"),
    card(card_header("Chart"), plotOutput("sc_plot", height = "460px")),
    card(card_header(div(class = "d-flex justify-content-between align-items-center", span("All scenarios"),
           div(downloadButton("sc_csv", "CSV", class = "btn-sm btn-outline-secondary"),
               downloadButton("sc_xlsx", "Excel", class = "btn-sm btn-outline-secondary")))),
         table_out("sc_table")),
    card(card_header("Suggested scenario"),
      selectInput("sc_rule", NULL, c("Conventional (alpha 5%, power at least 80%, or 95% confidence)" = "conventional",
                                     "Most precise that fits" = "most_precise_feasible", "Smallest that fits" = "smallest"), width = "100%"),
      verbatimTextOutput("sc_pick"))
  )
)

page_unc <- nav_panel("Uncertainty", value = "unc", icon = icon("wave-square"),
  layout_sidebar(fillable = FALSE,
    sidebar = sidebar(width = 370, open = "always",
      conditionalPanel("input.solve != 'n'",
        div(class = "alert alert-warning small", "Uncertainty analysis works on a required sample size. Set 'Solve for' on the Calculate page to 'Sample size' to use it.")),
      conditionalPanel("input.solve == 'n'",
        p(class = "small text-muted", "Give each uncertain input a range or a published confidence interval instead of a single value."),
        uiOutput("u_vars_ui"),
        numericInput("u_nsim", "Number of draws", 500, min = 50, max = 5000, step = 50),
        numericInput("u_planned", "Planned total n (blank = the design's)", NA, min = 2),
        actionButton("u_run", "Run uncertainty analysis", class = "btn-primary w-100", icon = icon("play")))
    ),
    uiOutput("u_boxes"),
    navset_card_tab(
      nav_panel("Which assumption matters", plotOutput("u_tornado", height = "320px")),
      nav_panel("Required n", plotOutput("u_n", height = "320px")),
      nav_panel("Power with the planned n", plotOutput("u_power", height = "320px"))
    ),
    card(card_header("Summary"), verbatimTextOutput("u_print"))
  )
)

page_bayes <- nav_panel("Bayesian", value = "bayes", icon = icon("chart-area"),
  layout_columns(fill = FALSE, col_widths = c(6, 6),
    card(card_header("Assurance: the chance of success averaged over a prior"),
      p(class = "small text-muted", "Uses the design on the Calculate page. The design prior describes what you believe about the effect; blank values use the assumed effect and half its size as the SD."),
      uiOutput("b_effect_ui"),
      # The prior and success settings appear only when the design has one effect to put a prior on
      conditionalPanel("output.b_ok",
        layout_columns(fill = FALSE, col_widths = c(6, 6),
          numericInput("b_mean", "Prior mean (blank = assumed effect)", NA),
          numericInput("b_sd", "Prior SD (blank = half the effect)", NA, min = 0)),
        radioButtons("b_success", "Success means", c("Significant in the favourable direction" = "frequentist",
                                                     "Posterior probability of benefit above a threshold" = "posterior")),
        conditionalPanel("input.b_success == 'posterior'",
          layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
            numericInput("b_thr", "Threshold", 0.975, min = 0.5, max = 0.999, step = 0.005),
            numericInput("b_amean", "Analysis prior mean", 0),
            numericInput("b_asd", "Analysis prior SD", 1000, min = 0))),
        layout_columns(fill = FALSE, col_widths = c(6, 6),
          numericInput("b_target", "Target assurance", 0.8, min = 0.1, max = 0.99, step = 0.05),
          numericInput("b_nsim", "Prior draws", 1000, min = 100, step = 100)),
        div(class = "d-flex gap-2",
          actionButton("b_run", "Assurance at the current n", class = "btn-primary"),
          actionButton("b_find", "Sample size for the target", class = "btn-outline-primary")),
        hr(), verbatimTextOutput("b_print"), uiOutput("b_text"))
    ),
    card(card_header("Bayesian precision for a proportion"),
      p(class = "small text-muted", "Joseph, Wolfson and du Berger (1995): average coverage (ACC), average length (ALC) or worst outcome (WOC) of the highest posterior density interval."),
      layout_columns(fill = FALSE, col_widths = c(6, 6),
        numericInput("bp_len", "Total interval length", 0.1, min = 0.005, max = 0.9, step = 0.01),
        numericInput("bp_level", "Coverage", 0.95, min = 0.5, max = 0.999, step = 0.01),
        numericInput("bp_a", "Prior beta a", 1, min = 0.01),
        numericInput("bp_b", "Prior beta b", 1, min = 0.01)),
      selectInput("bp_crit", "Criterion", c("Average coverage (ACC)" = "ACC", "Average length (ALC)" = "ALC", "Worst outcome (WOC)" = "WOC")),
      actionButton("bp_run", "Calculate", class = "btn-primary"),
      hr(), verbatimTextOutput("bp_print"))
  )
)

page_cmp <- nav_panel("Compare designs", value = "cmp", icon = icon("scale-balanced"),
  navset_card_tab(id = "cmp_tabs",
    nav_panel("Cohort or case-control", value = "cd",
      layout_columns(col_widths = c(4, 8),
        div(
          numericInput("cd_rr", "Relative risk to detect", 2, min = 0.01, step = 0.1),
          numericInput("cd_r0", "Risk among the unexposed", 0.05, min = 0.0001, max = 0.9, step = 0.01),
          numericInput("cd_e", "Proportion of the population exposed", 0.2, min = 0.01, max = 0.99, step = 0.05),
          textInput("cd_k", "Controls per case to compare", "1, 2, 4"),
          layout_columns(fill = FALSE, col_widths = c(6, 6),
            numericInput("cd_power", "Power", 0.8, min = 0.5, max = 0.99, step = 0.05),
            numericInput("cd_alpha", "Alpha", 0.05, min = 0.001, max = 0.2, step = 0.01),
            numericInput("cd_c_cohort", "Cost per cohort member", 50, min = 0),
            numericInput("cd_c_case", "Cost per case", 150, min = 0),
            numericInput("cd_c_ctrl", "Cost per control", 60, min = 0),
            numericInput("cd_budget", "Budget (optional)", 60000, min = 0)),
          actionButton("cd_run", "Compare", class = "btn-primary")),
        div(verbatimTextOutput("cd_print"), plotOutput("cd_plot", height = "300px")))),
    nav_panel("Individual or cluster", value = "ic",
      layout_columns(col_widths = c(4, 8),
        div(p(class = "small text-muted", "Uses the trial on the Calculate page (binary or continuous outcome)."),
          numericInput("ic_m", "Cluster size", 20, min = 2),
          numericInput("ic_icc", "ICC", 0.03, min = 0, max = 1, step = 0.005),
          numericInput("ic_c_ind", "Cost per participant, individual randomisation", 300, min = 0),
          numericInput("ic_c_cl_p", "Cost per participant, cluster randomisation", 80, min = 0),
          numericInput("ic_c_cl", "Cost per cluster", 1500, min = 0),
          numericInput("ic_budget", "Budget (optional)", 150000, min = 0),
          actionButton("ic_run", "Compare", class = "btn-primary")),
        verbatimTextOutput("ic_print"))),
    nav_panel("Allocation ratio", value = "or",
      layout_columns(col_widths = c(4, 8),
        div(p(class = "small text-muted", "Uses the two-group design on the Calculate page."),
          numericInput("or_c1", "Cost per participant, first group", 400, min = 0),
          numericInput("or_c2", "Cost per participant, second group", 100, min = 0),
          actionButton("or_run", "Find the cheapest ratio", class = "btn-primary")),
        verbatimTextOutput("or_print"))),
    nav_panel("Cluster size", value = "os",
      layout_columns(col_widths = c(4, 8),
        div(numericInput("os_icc", "ICC", 0.05, min = 0.0001, max = 1, step = 0.005),
          numericInput("os_cc", "Cost of adding a cluster", 2000, min = 0),
          numericInput("os_cp", "Cost of adding a participant", 50, min = 0),
          actionButton("os_run", "Find the cheapest cluster size", class = "btn-primary")),
        verbatimTextOutput("os_print")))
  )
)

page_write <- nav_panel("Write up", value = "write", icon = icon("pen-nib"),
  layout_sidebar(fillable = FALSE,
    sidebar = sidebar(width = 370, open = "always",
      # Each detail appears only when the paragraph for the current design has a place for it
      textInput("w_outcome", "Outcome", placeholder = "e.g. 30-day surgical-site infection"),
      conditionalPanel("output.w_show_population",
        textInput("w_population", "Population", placeholder = "e.g. adults undergoing elective surgery")),
      conditionalPanel("output.w_show_groups",
        layout_columns(fill = FALSE, col_widths = c(6, 6),
          textInput("w_g1", "First group", placeholder = "e.g. chlorhexidine"),
          textInput("w_g2", "Second group", placeholder = "e.g. povidone-iodine")),
        conditionalPanel("output.w_trial",
          p(class = "small text-muted mt-n2", "The intervention first and the control second."))),
      conditionalPanel("output.w_show_exposure", textInput("w_exposure", "Exposure")),
      textAreaInput("w_source", "Source of the assumptions", placeholder = "e.g. the hospital's 2024 infection audit", rows = 2),
      conditionalPanel("output.w_show_margin", textInput("w_margin", "Why this margin")),
      conditionalPanel("output.w_show_cluster", textInput("w_cluster", "Cluster unit", placeholder = "e.g. village")),
      radioButtons("w_stage", "Tense", c("Manuscript (past)" = "manuscript", "Protocol (future)" = "protocol"), inline = TRUE),
      selectInput("w_format", "Format", c("Plain text" = "text", "Markdown" = "markdown", "LaTeX" = "latex", "HTML" = "html")),
      conditionalPanel("output.sc_fresh", checkboxInput("w_sens", "Add a sensitivity sentence from the Scenarios page", TRUE)),
      conditionalPanel("output.unc_fresh", checkboxInput("w_unc", "Add a sentence from the Uncertainty page", TRUE)),
      checkboxInput("w_cite", "Cite the method's source and list the references", TRUE),
      conditionalPanel("input.w_cite",
        radioButtons("w_refstyle", "Reference style", c("APA (author, year)" = "apa", "Vancouver (numbered)" = "vancouver"), inline = TRUE))
    ),
    card(card_header(div(class = "d-flex justify-content-between align-items-center", span("Sample size paragraph"), copy_button("w_text"))),
      div(id = "w_text", class = "methods-text", uiOutput("w_text_ui"))),
    card(card_header("Reporting checklist"), uiOutput("w_check")),
    card(card_header("Assumptions and their sources"), tableOutput("w_assump"))
  )
)

page_report <- nav_panel("Report & code", value = "report", icon = icon("file-export"),
  layout_columns(fill = FALSE, col_widths = c(6, 6),
    card(card_header(div(class = "d-flex justify-content-between align-items-center", span("R code that reproduces the result"), copy_button("code_text"))),
      div(id = "code_text", verbatimTextOutput("code"))),
    card(card_header("Report"),
      p(class = "small text-muted", "A complete justification: design, paragraph, assumptions with sources, formula and steps, adjustments, the analyses below if included, checklist, references, and the R code with versions and seeds."),
      textInput("r_title", "Title", "Sample size justification"),
      textInput("r_author", "Author (optional)"),
      uiOutput("r_include_ui"),
      radioButtons("r_format", "Format", c("HTML" = "html", "Word" = "docx"), inline = TRUE),
      div(class = "d-flex gap-2", downloadButton("r_download", "Download report", class = "btn-primary"),
          downloadButton("r_bundle", "Download everything (.zip)", class = "btn-outline-primary")))),
  layout_columns(fill = FALSE, col_widths = c(6, 6),
    card(card_header("Save the assumptions"),
      p(class = "small text-muted", "A JSON file with the design and its inputs, for the protocol record. Load it later to restore the calculation."),
      div(downloadButton("save_json", "Save assumptions (.json)", class = "btn-outline-primary"))),
    card(card_header("Load saved assumptions"),
      fileInput("load_json", NULL, accept = c(".json", ".yml", ".yaml"), buttonLabel = "Choose file"),
      verbatimTextOutput("load_msg")))
)

page_about <- nav_panel("About", value = "about", icon = icon("circle-info"),
  layout_columns(col_widths = c(-2, 8, -2),
    card(card_header("About SampleSizeCalcR"),
      p("Every design solves for the sample size, the power, or the smallest detectable effect. Adjustments (finite population, design effect, non-response, dropout) are applied in a fixed order and recorded for the methods text."),
      p("Formula variants are explicit: the default matches epiR and power.prop.test; the WHO variant reproduces the manual's tables; continuity-corrected, arcsine and exact versions are available."),
      p("Validation: all 23 WHO worked examples, every example in the Biostatistics with R chapter, cross-checks against stats::power.prop.test, power.t.test, epiR and pwr, and simulation."),
      verbatimTextOutput("about_version"),
      h6("How to cite"), verbatimTextOutput("about_cite"),
      h6("Developer"),
      p(class = "mb-1", tags$b("Bikram Adhikari"), br(), "PhD candidate, University of Memphis"),
      p(icon("envelope"), " ", tags$a(href = "mailto:bikram.adhikariadhitya@gmail.com", "bikram.adhikariadhitya@gmail.com"), br(),
        icon("github"), " ", tags$a(href = "https://github.com/Adrisyaone", target = "_blank", "github.com/Adrisyaone"))))
)

# bslib 0.9 moved the navbar colours into navbar_options(); older versions take them directly
navbar_args <- if (utils::packageVersion("bslib") >= "0.9.0") {
  list(navbar_options = bslib::navbar_options(bg = "#1F3B5C", theme = "dark", collapsible = TRUE))
} else list(bg = "#1F3B5C", inverse = TRUE, collapsible = TRUE)
ui <- do.call(page_navbar, c(navbar_args, list(
  id = "main", theme = theme, fillable = FALSE,
  title = tags$span(tags$b("SampleSizeCalcR"), tags$span(class = "brand-sub", " sample size & power")),
  window_title = "SampleSizeCalcR: sample size and power",
  header = tags$head(tags$link(rel = "icon", href = "data:,"), tags$link(rel = "stylesheet", href = "styles.css"), tags$script(HTML(js))),
  page_start, page_calc, page_scen, page_unc, page_bayes, page_cmp, page_write, page_report,
  nav_spacer(), page_about
)))

# ---- server ------------------------------------------------------------------------------

server <- function(input, output, session) {
  defaults <- reactiveVal(list())
  pending_fun <- reactiveVal(NULL)
  sc_res <- reactiveVal(NULL)
  unc_res <- reactiveVal(NULL)
  bayes_res <- reactiveVal(NULL)

  # Each analysis remembers the design it was run on, so stale results are flagged and left out of the write-up
  design_sig <- reactive({
    a <- tryCatch(args(), error = function(e) conditionMessage(e))
    paste(deparse(list(input$fun, a, if (show_attr()) input$adj_attr, if (show_deff()) input$adj_deff, if (show_N()) input$adj_N, cluster_active(),
                       if (cluster_active()) list(input$cl_m, input$cl_icc, input$cl_cv, input$cl_k))), collapse = "")
  })
  stamp <- function(res) { if (!is.null(res) && !is_err(res)) attr(res, "sig") <- isolate(design_sig()); res }
  fresh <- function(res) !is.null(res) && !is_err(res) && identical(attr(res, "sig"), design_sig())
  stale_note <- function(res, what) {
    if (!is.null(res) && !is_err(res) && !fresh(res))
      div(class = "alert alert-warning py-2", icon("triangle-exclamation"), sprintf(" The design on the Calculate page has changed since these %s were run. Run them again to update; until then they are left out of the paragraph and the report.", what))
  }

  observeEvent(input$copied, showNotification("Copied to the clipboard.", type = "message", duration = 2))

  # Start: design assistant ------------------------------------------------------------
  # Each question is rendered from the answers above it only, so answering it does not redraw it
  output$a_outcome_ui <- renderUI({
    ch <- start_fields(input$a_design)$outcome_choices
    if (!is.null(ch)) selectInput("a_outcome", "Main outcome", ch, selected = pick_choice(isolate(input$a_outcome), ch))
  })
  output$a_aim_ui <- renderUI({
    f <- start_fields(input$a_design, input$a_outcome)
    if (!is.null(f$aim_choices)) selectInput("a_aim", "Aim", f$aim_choices, selected = pick_choice(isolate(input$a_aim), f$aim_choices))
  })
  output$a_groups_ui <- renderUI({
    f <- start_fields(input$a_design, input$a_outcome, input$a_aim, isolate(input$a_groups))
    if (!is.null(f$groups_choices)) radioButtons("a_groups", f$groups_label, f$groups_choices, selected = f$value$groups, inline = TRUE)
  })
  output$a_checks_ui <- renderUI({
    f <- start_fields(input$a_design, input$a_outcome, input$a_aim, input$a_groups)
    box <- function(id, label) {
      key <- sub("^a_", "", id)
      if (!isTRUE(f$show[[key]])) return(NULL)
      cb <- checkboxInput(id, label, isTRUE(isolate(input[[id]])))
      cond <- f$cond[[key]]
      if (is.null(cond) || !nzchar(cond)) cb else conditionalPanel(cond, cb)
    }
    tagList(
      box("a_repeated", "Each person is measured several times"),
      box("a_paired", if (identical(f$value$groups, 1)) "Before-after measurements on the same people" else "Paired or matched measurements"),
      box("a_nonpar", "Data far from normal (use a rank test)"),
      box("a_clustered", if (f$value$design == "trial") "Clusters (e.g. clinics, villages) are randomised" else "People are sampled in clusters"),
      box("a_fixed", "The sample size is already fixed (show what it can achieve)"))
  })
  for (o in c("a_outcome_ui", "a_aim_ui", "a_groups_ui", "a_checks_ui")) outputOptions(output, o, suspendWhenHidden = FALSE)
  start_vals <- reactive(start_fields(input$a_design, input$a_outcome, input$a_aim, input$a_groups, input$a_paired,
                                      input$a_repeated, input$a_nonpar, input$a_clustered, input$a_fixed)$value)
  rec <- reactive({
    v <- start_vals()
    safely(ss_which(design = v$design, outcome = v$outcome, aim = v$aim, groups = v$groups, paired = v$paired,
                    clustered = v$clustered, fixed_n = v$fixed, repeated = v$repeated, nonparametric = v$nonpar))
  })
  output$rec_ui <- renderUI({
    r <- rec()
    if (is_err(r)) return(div(class = "alert alert-warning", r$msg))
    tagList(
      h4(class = "rec-title", r$label), p(code(r$fun), span(class = "badge text-bg-light ms-2", paste(r$approach, "based"))),
      h6("Why"), tags$ul(lapply(r$reasons, tags$li)),
      h6("Inputs you will need"), tags$ul(lapply(Filter(function(nm) {
        rule <- arg_rule(r$fun, nm)
        is.null(rule) || isTRUE(as.character(r$inputs[[rule$on]]$default) %in% rule$values)
      }, names(r$inputs)), function(nm) tags$li(r$inputs[[nm]]$label))),
      if (length(r$next_steps)) div(class = "alert alert-info small", r$next_steps))
  })
  observeEvent(input$use_rec, {
    r <- rec()
    if (is_err(r)) return()
    v <- start_vals()
    defaults(list())
    updateSelectInput(session, "fun", selected = r$fun)
    updateRadioButtons(session, "solve", selected = if (v$fixed) "power" else "n")
    if (v$aim %in% c("noninferiority", "equivalence")) defaults(list(hypothesis = v$aim, margin = if (r$fun == "ss_rct_binary") 0.1 else 5))
    else if (identical(v$aim, "superiority_margin")) defaults(list(hypothesis = v$aim, margin = if (r$fun == "ss_rct_binary") 0.05 else 2))
    else if (r$fun %in% c("ss_anova", "ss_chisq", "ss_anova_rm")) defaults(lapply(r$inputs, function(i) i$default))
    updateCheckboxInput(session, "cl_on", value = v$clustered && r$fun %in% cluster_funs)
    nav_select("main", "calc")
  })

  # Calculate ------------------------------------------------------------------------------
  observeEvent(input$fun, {
    if (identical(input$fun, pending_fun())) pending_fun(NULL) else if (is.null(pending_fun())) defaults(list())
    ch <- solve_choices(input$fun)
    updateRadioButtons(session, "solve", choices = ch,
                       selected = if (isTRUE(isolate(input$solve) %in% ch)) isolate(input$solve) else "n")
    updateNumericInput(session, "n_fixed", label = paste0(reg[[input$fun]]$n_label %||% "Sample size you have (first group, or the control arm)", " (fixed)"),
                       value = if (input$fun == "ss_stepped_wedge") 2 else isolate(input$n_fixed))
  })
  spec <- reactive(reg[[input$fun]])
  output$inputs <- renderUI({
    s <- spec()
    d <- defaults()
    tagList(lapply(names(s$inputs), function(nm) {
      w <- input_widget(paste0("arg_", nm), s$inputs[[nm]], d[[nm]])
      r <- arg_rule(input$fun, nm)
      if (is.null(r)) w else conditionalPanel(arg_condition(r), w)
    }))
  })
  # The formula behind the current result, typeset with MathJax, with its original source
  output$formula_ui <- renderUI({
    x <- ok_or_validate(current())
    f <- ss_formula(x)
    inline <- function(s) gsub("\\$([^$]+)\\$", "\\\\(\\1\\\\)", s)
    withMathJax(tagList(lapply(f, function(e) div(class = "formula-block",
      h6(e$title),
      lapply(e$tex, function(t) div(paste0("$$", t, "$$"))),
      if (length(e$where)) tags$ul(class = "small", lapply(e$where, function(w) tags$li(inline(w)))),
      if (length(e$refs)) p(class = "small text-muted formula-source", "Source: ", ref_links_app(e$refs))))))
  })
  output$solve_multi <- reactive(length(solve_choices(input$fun)) > 1)
  output$cl_able <- reactive(input$fun %in% cluster_funs)
  output$adj_any <- reactive(show_attr() || show_deff() || show_N())
  for (o in c("solve_multi", "cl_able", "adj_any")) outputOptions(output, o, suspendWhenHidden = FALSE)
  cluster_active <- reactive(isTRUE(input$cl_on) && input$fun %in% cluster_funs && identical(input$solve, "n"))
  # Repeated-measures ANOVA: with one group only the within-person effect can be tested
  observeEvent(list(input$fun, input$arg_groups), {
    if (!identical(input$fun, "ss_anova_rm") || blank(input$arg_groups)) return()
    ch <- if (input$arg_groups >= 2) c("within", "between", "interaction") else "within"
    updateSelectInput(session, "arg_effect", choices = ch, selected = pick_choice(isolate(input$arg_effect), ch))
  })
  # Which adjustment fields are on screen. Shiny keeps the last value of an input after it is
  # removed, so the calculation reads only the fields shown for the current design.
  own_attr <- reactive(any(c("dropout", "nonresponse") %in% names(spec()$inputs)))
  is_survey <- reactive(input$fun %in% c("ss_prevalence", "ss_two_props_precision", "ss_mean_precision", "ss_yamane"))
  show_attr <- reactive(!own_attr())
  show_deff <- reactive(!"deff" %in% names(spec()$inputs))
  show_N <- reactive(!"N" %in% names(spec()$inputs) && is_survey())
  output$adj_ui <- renderUI({
    survey <- is_survey()
    tagList(
      if (show_attr()) numericInput("adj_attr", if (survey) "Non-response (proportion)" else "Dropout or loss to follow-up (proportion)", 0, min = 0, max = 0.9, step = 0.05),
      if (show_deff()) numericInput("adj_deff", "Design effect (1 = none)", 1, min = 1, step = 0.1),
      if (show_N()) numericInput("adj_N", "Population size (blank = large)", NA, min = 2),
      p(class = "small text-muted", "Applied in this order: population size, design effect, then non-response or dropout."))
  })

  args <- reactive({
    s <- spec()
    a <- list()
    for (nm in names(s$inputs)) {
      if (!arg_active(input$fun, nm, input)) next   # hidden for the current settings
      v <- read_value(input[[paste0("arg_", nm)]], s$inputs[[nm]])
      if (!is.null(v)) a[[nm]] <- v
    }
    if (input$fun == "ss_anova_rm" && isTRUE(a$groups < 2)) a$effect <- "within"
    if (input$solve != "n") {
      a[[s$n_arg %||% "n"]] <- input$n_fixed
      if (s$approach == "power") {
        if (input$solve == "power") a["power"] <- list(NULL)
        if (input$solve == "effect") {
          if (is.null(s$effect)) stop("This design has no single effect to solve for; choose another option.")
          a[s$effect] <- list(NULL)
        }
      } else {
        a$d <- NULL
        a$rel <- NULL
        if (input$solve == "effect") stop("Precision-based designs give the precision a fixed n achieves; choose 'Power or precision'.")
      }
    }
    a
  })

  current <- reactive({
    a <- safely(args())
    if (is_err(a)) return(a)
    req(length(a) > 0)
    f <- get(input$fun, envir = asNamespace("SampleSizeCalcR"))
    safely({
      x <- suppressMessages(do.call(f, a[names(a) %in% names(formals(f))]))
      if (x$solved_for == "n") {
        adj <- list()
        if (show_attr() && !blank(input$adj_attr) && input$adj_attr > 0) {
          if (is_survey()) adj$nonresponse <- input$adj_attr else adj$dropout <- input$adj_attr
        }
        if (show_deff() && !blank(input$adj_deff) && input$adj_deff > 1) adj$deff <- input$adj_deff
        if (show_N() && !blank(input$adj_N) && length(x$n) == 1) adj$N <- input$adj_N
        adj <- adj[c("N", "deff", "nonresponse", "dropout")[c("N", "deff", "nonresponse", "dropout") %in% names(adj)]]
        if (length(adj)) x <- do.call(ss_adjust, c(list(x), adj))
        if (cluster_active()) {
          x <- ss_rct_cluster(x, cluster_size = if (blank(input$cl_k)) input$cl_m else NULL, icc = input$cl_icc,
                              cv = input$cl_cv %||% 0, clusters = if (blank(input$cl_k)) NULL else input$cl_k)
        }
      }
      x
    })
  })

  output$valueboxes <- renderUI({
    x <- current()
    if (is.null(x) || is_err(x)) return(div(class = "alert alert-warning", if (is_err(x)) x$msg else "Fill in the inputs."))
    third <- if (x$solved_for == "precision") value_box("Precision achieved", x$precision$display, showcase = icon("bullseye"), theme = "secondary")
      else if (x$solved_for == "effect") value_box(paste("Smallest", x$effect$label), x$effect$display, showcase = icon("magnifying-glass"), theme = "secondary")
      else if (!is.null(x$power)) value_box("Power", fmt_pct(x$power), showcase = icon("bolt"), theme = if (x$power >= 0.8 - 1e-9) "success" else "danger")
      else value_box("Confidence", fmt_pct(x$conf, 0), showcase = icon("bullseye"), theme = "secondary")
    by_group <- if (length(x$n) > 1) value_box("By group", paste(fmt_n(x$n), collapse = " / "), p(paste(names(x$n), collapse = " / ")),
                                                p(x$method_label %||% ""), showcase = icon("layer-group"), theme = "light")
      else value_box("Method", span(class = "vb-small", x$method_label %||% x$title), showcase = icon("layer-group"), theme = "light")
    layout_columns(col_widths = c(4, 4, 4),
      value_box("Total sample size", fmt_n(x$n_total), p(x$unit), showcase = icon("users"), theme = "primary"),
      by_group,
      third)
  })
  output$result <- renderPrint(print(ok_or_validate(current())))
  output$curve <- renderPlot({
    x <- ok_or_validate(current())
    p <- safely(plot(if (x$family == "cluster") x$extra$base else x))
    shiny::validate(shiny::need(!is_err(p), "No curve for this design."))
    p
  }, res = 96)
  output$explain <- renderPrint(ss_explain(ok_or_validate(current())))
  output$methods_cmp <- renderPrint({
    m <- safely(ss_compare_methods(ok_or_validate(current())))
    if (is_err(m)) cat(m$msg) else wide(m)
  })
  output$checks <- renderUI({
    x <- ok_or_validate(current())
    ck <- ss_check(x, source = txt_or_null(input$w_source), margin_justification = w_val("margin", "w_margin"))
    if (!nrow(ck)) return(div(class = "alert alert-success", "No issues found."))
    tags$ul(class = "list-unstyled", lapply(seq_len(nrow(ck)), function(i) {
      tags$li(class = paste("check", ck$level[i]), icon(if (ck$level[i] == "warning") "triangle-exclamation" else "circle-info"), " ", ck$message[i])
    }))
  })

  # Scenarios --------------------------------------------------------------------------------
  # Adjustments from the Adjustments panel that apply to this design (none when n is fixed)
  adj_avail <- reactive({
    if (!identical(input$solve, "n")) return(character())
    c(if (show_attr()) (if (is_survey()) "nonresponse" else "dropout"), if (show_deff()) "deff")
  })
  vary_choices <- reactive({
    s <- spec()
    nms <- names(s$inputs)[vapply(s$inputs, function(i) i$type != "choice", logical(1))]
    nms <- nms[vapply(nms, function(nm) arg_active(input$fun, nm, input), logical(1))]
    adj <- setdiff(adj_avail(), nms)
    c("(none)" = "", stats::setNames(nms, nms), if (length(adj)) stats::setNames(adj, paste(adj, "(adjustment)")))
  })
  output$multi_group <- reactive({
    x <- current()
    !is.null(x) && !is_err(x) && length(x$n) > 1
  })
  outputOptions(output, "multi_group", suspendWhenHidden = FALSE)
  # Power curves exist only for power-based designs
  observeEvent(input$fun, {
    ch <- c("Grid (heatmap)" = "heatmap", "Lines" = "line", if (spec()$approach == "power") c("Power curves" = "power"))
    updateSelectInput(session, "sc_chart", choices = ch, selected = pick_choice(isolate(input$sc_chart), ch))
  })
  output$sc_vary_ui <- renderUI({
    ch <- vary_choices()
    s <- spec()
    sugg <- names(s$inputs)[vapply(s$inputs, function(i) i$type != "choice", logical(1))]
    tagList(lapply(1:3, function(i) {
      layout_columns(fill = FALSE, col_widths = c(5, 7),
        selectInput(paste0("sc_v", i), if (i == 1) "Vary" else NULL, ch, selected = if (i <= 2 && length(sugg) >= i && sugg[i] %in% ch) sugg[i] else ""),
        textInput(paste0("sc_x", i), if (i == 1) "Values (comma separated)" else NULL,
                  placeholder = "e.g. 0.1, 0.2, 0.3"))
    }))
  })
  observeEvent(input$sc_run, {
    a <- safely(args())
    if (is_err(a)) { sc_res(a); return() }
    n_var <- 0
    for (i in 1:3) {
      nm <- input[[paste0("sc_v", i)]]
      vals <- parse_values(input[[paste0("sc_x", i)]])
      if (!blank(nm) && length(vals)) { a[[nm]] <- vals; n_var <- n_var + 1 }
    }
    if (!n_var) { sc_res(calc_error("Choose at least one input to vary and give its values.")); return() }
    if (show_attr() && !blank(input$adj_attr) && input$adj_attr > 0 && is.null(a$dropout) && is.null(a$nonresponse)) {
      if (is_survey()) a$nonresponse <- input$adj_attr else a$dropout <- input$adj_attr
    }
    if (show_deff() && !blank(input$adj_deff) && input$adj_deff > 1 && is.null(a$deff)) a$deff <- input$adj_deff
    fz <- NULL
    if (!blank(input$sc_max) || !blank(input$sc_maxg) || !blank(input$sc_rate) || !blank(input$sc_cost)) {
      fz <- safely(ss_feasible(max_total = if (blank(input$sc_max)) Inf else input$sc_max,
                               max_per_group = if (blank(input$sc_maxg)) Inf else input$sc_maxg,
                               recruit_per_month = if (blank(input$sc_rate)) NULL else input$sc_rate,
                               months = if (blank(input$sc_rate) || blank(input$sc_months)) NULL else input$sc_months,
                               cost_per_subject = if (blank(input$sc_cost)) NULL else input$sc_cost,
                               budget = if (blank(input$sc_cost) || blank(input$sc_budget)) NULL else input$sc_budget))
      if (is_err(fz)) { sc_res(fz); return() }
    }
    withProgress(message = "Calculating scenarios", {
      sc_res(stamp(safely(do.call(ss_scenarios, c(list(input$fun), a, list(feasible = fz, combine = input$sc_combine))))))
    })
  })
  sc_ok <- reactive(ok_or_validate(sc_res(), "Choose what to vary on the left and press Run scenarios."))
  output$sc_boxes <- renderUI({
    sc <- sc_res()
    if (is.null(sc) || is_err(sc)) return(NULL)
    df <- as.data.frame(unclass(sc))
    nf <- if ("feasible" %in% names(df)) sum(df$feasible, na.rm = TRUE) else NA
    tagList(stale_note(sc, "scenarios"), layout_columns(col_widths = c(4, 4, 4),
      value_box("Scenarios", nrow(df), showcase = icon("table-cells"), theme = "primary"),
      value_box("Feasible", if (is.na(nf)) "no limits set" else paste(nf, "of", nrow(df)), showcase = icon("circle-check"), theme = if (!is.na(nf) && nf > 0) "success" else "light"),
      value_box("Total n ranges", paste(fmt_n(min(df$n_total, na.rm = TRUE)), "to", fmt_n(max(df$n_total, na.rm = TRUE))), showcase = icon("arrows-left-right"), theme = "light")))
  })
  output$sc_plot <- renderPlot({
    sc <- sc_ok()
    p <- safely(plot(sc, type = input$sc_chart))
    shiny::validate(shiny::need(!is_err(p), if (is_err(p)) p$msg else ""))
    p
  }, res = 96)
  output$sc_table <- render_tab(function() tidy_table(ss_table(sc_ok(), "data.frame")))
  output$sc_pick <- renderPrint({
    sc <- sc_ok()
    pk <- safely(ss_pick(sc, rule = input$sc_rule, quiet = TRUE))
    if (is_err(pk)) return(cat(pk$msg))
    cat("Scenario", attr(pk, "row"), "\n\n")
    print(pk)
  })
  output$sc_csv <- downloadHandler(filename = "scenarios.csv", content = function(file) ss_export(sc_ok(), file))
  output$sc_xlsx <- downloadHandler(filename = "scenarios.xlsx", content = function(file) {
    tmp <- tempfile(fileext = ".xlsx")
    ss_export(sc_ok(), tmp)
    file.copy(tmp, file, overwrite = TRUE)
  })

  # Uncertainty ---------------------------------------------------------------------------------
  output$u_vars_ui <- renderUI({
    s <- spec()
    nms <- names(s$inputs)[vapply(s$inputs, function(i) i$type %in% c("prop", "num", "prop0", "numnull"), logical(1))]
    nms <- setdiff(nms, c("power", "alpha", "conf", "ratio"))
    nms <- nms[vapply(nms, function(nm) arg_active(input$fun, nm, input), logical(1))]
    adj <- setdiff(adj_avail(), nms)
    ch <- c("(none)" = "", stats::setNames(nms, nms), if (length(adj)) stats::setNames(adj, paste(adj, "(adjustment)")))
    if (cluster_active()) ch <- c(ch, "icc (clustering)" = "icc")
    tagList(lapply(1:3, function(i) {
      div(class = "u-card",
        selectInput(paste0("u_v", i), paste("Uncertain input", i), ch, selected = if (i <= length(nms) && i <= 2) nms[i] else ""),
        selectInput(paste0("u_t", i), NULL, c("Range: min, max" = "uniform", "Range: min, most likely, max" = "triangular",
                                               "Published estimate with 95% CI" = "ci"), selectize = FALSE),
        textInput(paste0("u_p", i), NULL, placeholder = "e.g. 10, 15"),
        conditionalPanel(sprintf("input.u_t%d == 'ci'", i),
          selectInput(paste0("u_s", i), "Shape", c("Normal" = "normal", "Log-normal (ratios, SDs)" = "lognormal", "Beta (proportions)" = "beta"), selectize = FALSE)))
    }))
  })
  observeEvent(input$u_run, {
    x <- current()
    if (is.null(x) || is_err(x)) { unc_res(calc_error("Fix the design on the Calculate page first.")); return() }
    if (x$solved_for != "n") { unc_res(calc_error("Uncertainty analysis needs a design that solves for the sample size.")); return() }
    dists <- list()
    for (i in 1:3) {
      nm <- input[[paste0("u_v", i)]]
      if (blank(nm) || blank(input[[paste0("u_p", i)]])) next
      d <- safely(make_dist(input[[paste0("u_t", i)]], input[[paste0("u_p", i)]], input[[paste0("u_s", i)]]))
      if (is_err(d)) { unc_res(calc_error(paste0(nm, ": ", d$msg))); return() }
      dists[[nm]] <- d
    }
    if (!length(dists)) { unc_res(calc_error("Give a range for at least one input.")); return() }
    withProgress(message = "Recalculating for each draw", {
      unc_res(stamp(safely(do.call(ss_uncertainty, c(list(x), dists, list(nsim = input$u_nsim %||% 500,
        planned_n = if (blank(input$u_planned)) NULL else input$u_planned))))))
    })
  })
  u_ok <- reactive(ok_or_validate(unc_res(), "Give ranges on the left and press Run."))
  output$u_boxes <- renderUI({
    u <- unc_res()
    if (is.null(u) || is_err(u)) return(if (is_err(u)) div(class = "alert alert-warning", u$msg))
    tagList(stale_note(u, "uncertainty results"), layout_columns(col_widths = c(4, 4, 4),
      value_box("Median required n", fmt_n(u$quantiles[["median"]]), showcase = icon("users"), theme = "light"),
      value_box("Plan for (80% sure)", fmt_n(u$quantiles[["p80"]]), showcase = icon("shield-halved"), theme = "primary"),
      if (!is.na(u$prob_power)) value_box(paste0("Chance the planned ", fmt_n(u$planned_n), " gives ", fmt_pct(u$target_power, 0), " power"), fmt_pct(u$prob_power, 0), showcase = icon("bolt"), theme = if (u$prob_power >= 0.8) "success" else "danger")
      else value_box(paste("Chance the planned", fmt_n(u$planned_n), "is enough"), fmt_pct(u$prob_enough, 0), showcase = icon("bolt"), theme = "secondary")))
  })
  output$u_tornado <- renderPlot(plot(u_ok(), "tornado"), res = 96)
  output$u_n <- renderPlot(plot(u_ok(), "n"), res = 96)
  output$u_power <- renderPlot({
    u <- u_ok()
    shiny::validate(shiny::need(!is.na(u$prob_power), "Power is not defined for a precision-based design."))
    plot(u, "power")
  }, res = 96)
  output$u_print <- renderPrint(wide(u_ok()))

  # Bayesian --------------------------------------------------------------------------------------
  output$b_effect_ui <- renderUI({
    x <- current()
    if (is.null(x) || is_err(x)) return(div(class = "alert alert-warning", "Set up a power-based design on the Calculate page."))
    base <- if (x$family == "cluster") x$extra$base else x
    info <- safely(pkg_internal(".effect_info")(base))
    if (is_err(info) || base$approach != "power") return(div(class = "alert alert-warning", "Assurance needs a power-based design with one effect (two groups, trials, case-control, cohort, survival)."))
    div(class = "alert alert-light small", sprintf("Effect: %s. Assumed value %s; null value %s.", effect_label(info$arg),
        format(signif(info$value, 4)), format(signif(info$null, 4))))
  })
  output$b_ok <- reactive({
    x <- current()
    if (is.null(x) || is_err(x)) return(FALSE)
    base <- if (x$family == "cluster") x$extra$base else x
    base$approach == "power" && !is_err(safely(pkg_internal(".effect_info")(base)))
  })
  outputOptions(output, "b_ok", suspendWhenHidden = FALSE)
  b_prior <- reactive({
    x <- current()
    base <- if (x$family == "cluster") x$extra$base else x
    info <- pkg_internal(".effect_info")(base)
    m <- if (blank(input$b_mean)) info$value else input$b_mean
    s <- if (blank(input$b_sd)) abs(info$value - info$null) / 2 else input$b_sd
    list(base = base, prior = prior_for(info$arg, m, s))
  })
  b_args <- function() list(success = input$b_success, threshold = input$b_thr,
                            analysis_prior = if (input$b_success == "posterior") list(mean = input$b_amean, sd = input$b_asd) else NULL,
                            nsim = input$b_nsim %||% 1000)
  observeEvent(input$b_run, {
    pr <- safely(b_prior())
    if (is_err(pr)) { bayes_res(pr); return() }
    withProgress(message = "Averaging over the prior", bayes_res(stamp(safely(do.call(ss_assurance, c(list(pr$base, prior = pr$prior), b_args()))))))
  })
  observeEvent(input$b_find, {
    pr <- safely(b_prior())
    if (is_err(pr)) { bayes_res(pr); return() }
    withProgress(message = "Searching for the sample size", bayes_res(stamp(safely(do.call(ss_bayes_n, c(list(pr$base, prior = pr$prior, assurance = input$b_target), b_args()))))))
  })
  output$b_print <- renderPrint(wide(ok_or_validate(bayes_res(), "Press a button to calculate."), 80))
  output$b_text <- renderUI({
    b <- bayes_res()
    if (is.null(b) || is_err(b)) return(NULL)
    tagList(stale_note(b, "Bayesian results"), h6("Paragraph"), div(class = "methods-text", p(ss_write(b, outcome = txt_or_null(input$w_outcome), source = txt_or_null(input$w_source)))))
  })
  bp_res <- eventReactive(input$bp_run, {
    safely(ss_bayes_precision("proportion", len = input$bp_len, level = input$bp_level, criterion = input$bp_crit, prior = c(input$bp_a, input$bp_b)))
  })
  output$bp_print <- renderPrint({
    if (!isTruthy(input$bp_run)) return(cat("Set the interval and prior, then press Calculate."))
    r <- bp_res()
    if (is_err(r)) cat(r$msg) else print(r)
  })

  # Compare designs --------------------------------------------------------------------------------
  # Two comparisons work on the Calculate page's design, so they appear only when it suits them
  observe({
    if (input$fun %in% cluster_funs) nav_show("cmp_tabs", "ic") else nav_hide("cmp_tabs", "ic")
    if ("ratio" %in% names(spec()$inputs)) nav_show("cmp_tabs", "or") else nav_hide("cmp_tabs", "or")
  })
  cd <- eventReactive(input$cd_run, {
    ks <- parse_values(input$cd_k)
    cand <- safely(ss_candidates(rr = input$cd_rr, risk_unexposed = input$cd_r0, exposure_prevalence = input$cd_e,
                                 controls_per_case = ks, alpha = input$cd_alpha, power = input$cd_power))
    if (is_err(cand)) return(cand)
    costs <- lapply(names(cand), function(nm) if (grepl("^Cohort", nm)) ss_costs(per_participant = input$cd_c_cohort) else ss_costs(per_case = input$cd_c_case, per_control = input$cd_c_ctrl))
    names(costs) <- names(cand)
    safely(ss_compare_designs(cand, costs = costs, budget = if (blank(input$cd_budget)) NULL else input$cd_budget))
  })
  output$cd_print <- renderPrint(wide(ok_or_validate(cd(), "Set the inputs and press Compare.")))
  output$cd_plot <- renderPlot(plot(ok_or_validate(cd(), "")), res = 96)
  ic <- eventReactive(input$ic_run, {
    x <- current()
    if (is.null(x) || is_err(x) || !x$family %in% c("rct_binary", "rct_continuous", "cluster")) return(calc_error("Set up a binary or continuous trial on the Calculate page."))
    b <- if (x$family == "cluster") x$extra$base else x
    safely(ss_compare_designs(Individual = b, Cluster = ss_rct_cluster(b, cluster_size = input$ic_m, icc = input$ic_icc),
      costs = list(Individual = ss_costs(per_participant = input$ic_c_ind), Cluster = ss_costs(per_participant = input$ic_c_cl_p, per_cluster = input$ic_c_cl)),
      budget = if (blank(input$ic_budget)) NULL else input$ic_budget))
  })
  output$ic_print <- renderPrint(wide(ok_or_validate(ic(), "Press Compare.")))
  orr <- eventReactive(input$or_run, {
    x <- current()
    if (is.null(x) || is_err(x)) return(x)
    b <- if (x$family == "cluster") x$extra$base else x
    safely(ss_optimal_ratio(b, costs = c(input$or_c1, input$or_c2)))
  })
  output$or_print <- renderPrint(wide(ok_or_validate(orr(), "Press the button.")))
  osz <- eventReactive(input$os_run, {
    x <- current()
    b <- if (!is.null(x) && !is_err(x) && x$family %in% c("rct_binary", "rct_continuous", "cluster")) (if (x$family == "cluster") x$extra$base else x) else NULL
    safely(ss_optimal_cluster(icc = input$os_icc, cost_cluster = input$os_cc, cost_person = input$os_cp, x = b))
  })
  output$os_print <- renderPrint(wide(ok_or_validate(osz(), "Press the button.")))

  # Write up -----------------------------------------------------------------------------------------
  w_uses <- reactive({
    x <- current()
    if (is.null(x) || is_err(x)) list() else write_uses(x)
  })
  for (f in c("population", "groups", "exposure", "margin", "cluster")) local({
    field <- f
    output[[paste0("w_show_", field)]] <- reactive(isTRUE(w_uses()[[field]]))
    outputOptions(output, paste0("w_show_", field), suspendWhenHidden = FALSE)
  })
  output$w_trial <- reactive(input$fun %in% c("ss_rct_binary", "ss_rct_continuous", "ss_rct_survival", "ss_repeated_measures"))
  output$sc_fresh <- reactive(fresh(sc_res()))
  output$unc_fresh <- reactive(fresh(unc_res()))
  for (o in c("w_trial", "sc_fresh", "unc_fresh")) outputOptions(output, o, suspendWhenHidden = FALSE)
  observeEvent(input$fun, updateTextInput(session, "w_exposure", label = exposure_label(input$fun)))
  # A detail is passed to the writer only while its field is shown
  w_val <- function(field, id) if (isTRUE(w_uses()[[field]])) txt_or_null(input[[id]])
  w_groups <- reactive({
    if (!isTRUE(w_uses()$groups)) return(NULL)
    g <- c(txt_or_null(input$w_g1), txt_or_null(input$w_g2))
    if (length(g) == 2) g else NULL
  })
  w_write <- function(format) {
    x <- ok_or_validate(current())
    sc <- sc_res()
    u <- unc_res()
    ss_write(x, outcome = txt_or_null(input$w_outcome), population = w_val("population", "w_population"),
             groups = w_groups(), exposure = w_val("exposure", "w_exposure"), source = txt_or_null(input$w_source),
             margin_justification = w_val("margin", "w_margin"), cluster_unit = w_val("cluster", "w_cluster"),
             stage = input$w_stage %||% "manuscript", format = format, citations = isTRUE(input$w_cite %||% TRUE),
             scenarios = if (isTRUE(input$w_sens) && fresh(sc)) sc else NULL,
             uncertainty = if (isTRUE(input$w_unc) && fresh(u)) u else NULL)
  }
  w_text <- reactive(w_write(input$w_format %||% "text"))
  # The full references for the works the paragraph cites, in the paragraph's format
  w_refs_text <- reactive({
    if (!isTRUE(input$w_cite %||% TRUE)) return("")
    style <- input$w_refstyle %||% "apa"
    refs <- cited_refs(ok_or_validate(current()), unclass(w_write("text")), style)
    refs_block(refs, input$w_format %||% "text", style)
  })
  output$w_text_ui <- renderUI({
    t <- unclass(w_text())
    r <- w_refs_text()
    fmt <- input$w_format %||% "text"
    if (fmt == "html") HTML(paste(t, r, sep = "\n"))
    else if (fmt == "latex") pre(if (nzchar(r)) paste0(t, "\n\n", r) else t)
    else tagList(p(t), if (nzchar(r)) div(class = "methods-refs", r))
  })
  output$w_check <- renderUI({
    x <- ok_or_validate(current())
    cl <- ss_checklist(x, outcome = txt_or_null(input$w_outcome), source = txt_or_null(input$w_source),
                       margin_justification = w_val("margin", "w_margin"))
    tagList(p(class = "small text-muted", attr(cl, "guideline")),
      tags$table(class = "table table-sm checklist",
        tags$tbody(lapply(seq_len(nrow(cl)), function(i) tags$tr(tags$td(HTML(status_badge(cl$status[i]))), tags$td(cl$item[i]), tags$td(class = "text-muted small", cl$detail[i]))))))
  })
  output$w_assump <- renderTable({
    x <- ok_or_validate(current())
    ss_assumptions(x, source = txt_or_null(input$w_source))
  })

  # Report and code ---------------------------------------------------------------------------------
  output$code <- renderPrint({
    x <- ok_or_validate(current())
    cat(unclass(ss_code(x)))
    sc <- sc_res()
    if (fresh(sc)) cat("\n\n# Scenarios\n", sub("^library\\(SampleSizeCalcR\\)\n", "", unclass(ss_code(sc))), sep = "")
  })
  # Offer to include only the analyses that have been run on the current design
  output$r_include_ui <- renderUI({
    ch <- c("Scenarios" = "sc", "Uncertainty analysis" = "unc", "Assurance" = "bayes")
    ok <- c(sc = fresh(sc_res()), unc = fresh(unc_res()),
            bayes = fresh(bayes_res()) && inherits(bayes_res(), c("ss_assurance", "ss_bayes_n")))
    ch <- ch[ok[ch]]
    if (!length(ch)) return(p(class = "small text-muted", "Scenarios, uncertainty and assurance results will be offered here once you run them."))
    prev <- isolate(input$r_include)
    checkboxGroupInput("r_include", "Include", ch, selected = if (length(intersect(prev, ch))) intersect(prev, ch) else ch, inline = TRUE)
  })
  report_extras <- function() {
    inc <- input$r_include
    list(scenarios = if ("sc" %in% inc && fresh(sc_res())) sc_res(),
         uncertainty = if ("unc" %in% inc && fresh(unc_res())) unc_res(),
         assurance = if ("bayes" %in% inc && fresh(bayes_res()) && inherits(bayes_res(), c("ss_assurance", "ss_bayes_n"))) bayes_res())
  }
  writer_args <- function() list(outcome = txt_or_null(input$w_outcome), population = w_val("population", "w_population"),
                                 groups = w_groups(), exposure = w_val("exposure", "w_exposure"), source = txt_or_null(input$w_source),
                                 margin_justification = w_val("margin", "w_margin"), cluster_unit = w_val("cluster", "w_cluster"),
                                 stage = input$w_stage %||% "manuscript")
  output$r_download <- downloadHandler(
    filename = function() paste0("sample_size_report.", input$r_format),
    content = function(file) {
      x <- ok_or_validate(current())
      withProgress(message = "Writing the report", {
        out <- do.call(ss_report, c(list(x, file.path(tempdir(), paste0("SampleSizeCalcR_report.", input$r_format)),
                                         title = input$r_title, author = txt_or_null(input$r_author), open = FALSE),
                                    writer_args(), report_extras()))
      })
      file.copy(out, file, overwrite = TRUE)
    })
  output$r_bundle <- downloadHandler(
    filename = "SampleSizeCalcR_bundle.zip",
    content = function(file) {
      x <- ok_or_validate(current())
      withProgress(message = "Preparing the bundle", {
        z <- do.call(ss_bundle, c(list(x, file.path(tempdir(), "SampleSizeCalcR_bundle.zip")), writer_args(), report_extras()))
      })
      file.copy(z, file, overwrite = TRUE)
    })
  output$save_json <- downloadHandler(
    filename = "sample_size_assumptions.json",
    content = function(file) {
      tmp <- tempfile(fileext = ".json")
      ss_save(ok_or_validate(current()), tmp)
      file.copy(tmp, file, overwrite = TRUE)
    })
  load_msg <- reactiveVal("")
  observeEvent(input$load_json, {
    f <- input$load_json
    ext <- tools::file_ext(f$name)
    tmp <- tempfile(fileext = paste0(".", ext))
    file.copy(f$datapath, tmp)
    obj <- safely(ss_load(tmp))
    if (is_err(obj)) { load_msg(paste("Could not load:", obj$msg)); return() }
    cl <- obj$family == "cluster"
    base <- if (cl) obj$extra$base else obj
    a <- base$args
    a <- a[!vapply(a, is.null, logical(1))]
    if (!base$fun %in% names(reg)) { load_msg(paste("Loaded", base$fun, "but the app has no form for it; use it in R.")); return() }
    pending_fun(if (identical(input$fun, base$fun)) NULL else base$fun)
    defaults(a)
    updateSelectInput(session, "fun", selected = base$fun)
    updateRadioButtons(session, "solve", selected = if (base$solved_for == "n") "n" else if (base$solved_for == "effect") "effect" else "power")
    if (!is.null(a$n)) updateNumericInput(session, "n_fixed", value = a$n)
    for (ac in base$adjust_calls) {
      if (!is.null(ac$dropout)) updateNumericInput(session, "adj_attr", value = ac$dropout)
      if (!is.null(ac$nonresponse)) updateNumericInput(session, "adj_attr", value = ac$nonresponse)
      if (!is.null(ac$deff)) updateNumericInput(session, "adj_deff", value = ac$deff)
      if (!is.null(ac$N)) updateNumericInput(session, "adj_N", value = ac$N)
    }
    updateCheckboxInput(session, "cl_on", value = cl)
    if (cl) {
      updateNumericInput(session, "cl_icc", value = obj$args$icc)
      if (!is.null(obj$args$cluster_size)) updateNumericInput(session, "cl_m", value = obj$args$cluster_size)
      updateNumericInput(session, "cl_k", value = if (is.null(obj$args$clusters)) NA else obj$args$clusters)
    }
    load_msg(paste0("Loaded: ", obj$title, " (n = ", fmt_n(obj$n_total), "). The Calculate page now shows it."))
    nav_select("main", "calc")
  })
  output$load_msg <- renderText(load_msg())

  # About ------------------------------------------------------------------------------------------
  output$about_version <- renderText(paste0("SampleSizeCalcR ", as.character(utils::packageVersion("SampleSizeCalcR")), " | ", R.version.string))
  output$about_cite <- renderText(paste(unclass(ss_cite(character(), style = "apa")), collapse = "\n"))
}

shinyApp(ui, server)
