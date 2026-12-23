# Precedent: precedent dossier for a planned phase II cancer trial.
# Run from R:  shiny::runApp("<path to this folder>"). README.md shows the start with an API key.
# Files in R/ are sourced automatically by Shiny. The app reads no data file: it searches ClinicalTrials.gov
# for each plan (R/search.R). PRECEDENT_LLM=mock runs with no calls of a model;
# PRECEDENT_CHEAP=1 runs every agent on Claude Haiku 5.5 for bug checks.

library(shiny)
library(bslib)
options(shiny.maxRequestSize = 30 * 1024^2)   # uploaded protocols can run to tens of megabytes

# The example plan (fictional), offered on the plan page. The example dossier is built from it (scripts/build_example.R).
EXAMPLE_PLAN <- file.path("examples", "example_synopsis_onc.txt")
read_plan_file <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = " ")

POOL_FIELDS <- c("purpose", "indication", "line_of_therapy", "biomarker")
DESIGN_FIELDS <- c("intervention", "phase", "comparator", "masking", "primary_endpoint", "statistical_assumptions",
                   "enrollment", "accrual_months", "sites", "countries", "sponsor_name", "sponsor_class", "planned_start")
# The profile page: three sections confirmed in turn. The match page follows.
PROFILE_STEPS <- c(pool = "Patient pool", design = "Design and planning", elig = "Eligibility restrictions")
PROFILE_SECTIONS <- names(PROFILE_STEPS)
# Where a profiler question is put: its section, or the match page for the condition term. A question on the whole profile goes to the first section.
question_section <- function(f) ifelse(f %in% DESIGN_FIELDS, "design", ifelse(f == "eligibility", "elig", ifelse(f %in% c("mesh_term", "mesh_broader"), "match", "pool")))
elig_label <- function(k) { x <- unname(ELIG_LABELS[k]); if (is.na(x)) k else x }
# Entries written as sentences get a box that grows with the text; the others stay on one line.
LONG_FIELDS <- c("indication", "line_of_therapy", "biomarker", "intervention", "primary_endpoint", "statistical_assumptions")
stated <- function(v) { v <- as.character(unlist(v)); v[!v %in% c("NOT_STATED", "")] }   # the values given; none when the plan states none
ATTR_WORDS <- c(ind = "Tumour and setting", line = "Line of therapy", bio = "Biomarker selection", elig = "Eligibility restrictions")
PLAN_ITEMS <- c("Tumour, stage and setting", "Line of therapy and prior treatment", "Biomarker selection", "Eligibility criteria",
                "Intervention and comparator", "Primary endpoint and the sample-size assumptions", "Planned enrollment and accrual period",
                "Sites, countries, sponsor and planned start")

PRINCIPLES <- list(c("Agents read; they never compute.", "Every number comes from code."),
                   c("Agents are kept apart.", "The matcher never sees an outcome; the labeller never sees the plan."),
                   c("Every judgment cites the record.", "Code checks each quoted passage word for word."),
                   c("You can override any reading.", "Every override reruns the pooling and the advisor, and is logged."))

usage_rows <- function() {
  f <- file.path(PRECEDENT$cache_dir, "usage_log.csv")
  if (file.exists(f)) utils::read.csv(f) else data.frame()
}
run_cost <- function(before) {
  u <- usage_rows()
  if (!nrow(u) || nrow(u) <= before) return(list(calls = 0, cost = 0))
  new <- u[(before + 1):nrow(u), ]
  list(calls = nrow(new), cost = sum(new$cost_usd))
}
nct_link <- function(n) sprintf('<a href="https://clinicaltrials.gov/study/%s" target="_blank">%s</a>', n, n)
status_badge <- function(s) span(class = paste("badge", switch(s %||% "", stated = "bg-success", inferred = "bg-warning text-dark",
                                                                not_stated = "bg-secondary", user = "bg-info text-dark", "bg-light text-dark")),
                                 switch(s %||% "", stated = "stated", inferred = "inferred", not_stated = "not stated", user = "edited", "unmarked"))
plan_value <- function(p, k) { x <- value_label(k, p[[k]]$value)
  if (!nzchar(x) || x == "NOT_STATED") span(class = "muted", "not stated in the plan") else x }
step_title <- function(n, label) tagList(span(class = "step-num", n), label)
# The stages in order. Each has a button back to the one before it, in a bar that stays in view while the page scrolls.
STAGES <- c(home = "Home", plan = "Plan", profile = "Profile", match = "Match", dossier = "Dossier", questions = "Questions", whatif = "What-if")
stage_before <- function(s) names(STAGES)[match(s, names(STAGES)) - 1]
back_label <- function(x) paste("\u2039 Back to", x)
back_bar <- function(s) div(class = "back-bar", actionButton(paste0("back_", s), back_label(STAGES[[stage_before(s)]]), class = "btn-sm"))
# The trial counts from the condition group down, on the match page and at the top of the dossier.
fstat <- function(n, label, hl = FALSE) div(class = paste("fstat", if (hl) "hl"), div(class = "n", format(n, big.mark = ",")), div(class = "l", label))
farrow <- span(class = "farrow", HTML("&#8250;"))

ICONS <- list(
  registry = '<svg width="22" height="22" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="11" cy="11" r="7"/><path d="M21 21l-4.3-4.3"/><path d="M8 11h6M11 8v6"/></svg>',
  brand = '<svg width="26" height="22" viewBox="0 0 26 22" aria-hidden="true"><rect y="1" width="26" height="4" rx="2" fill="#1d76c2"/><rect y="9" width="19" height="4" rx="2" fill="#4f97d6"/><rect y="17" width="11" height="4" rx="2" fill="#a9cdee"/></svg>',
  upload = '<svg width="22" height="22" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 16V4"/><path d="M7 9l5-5 5 5"/><path d="M4 16v3a1 1 0 0 0 1 1h14a1 1 0 0 0 1-1v-3"/></svg>',
  type = '<svg width="22" height="22" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 20h4L19 9l-4-4L4 16v4z"/><path d="M13 7l4 4"/></svg>',
  pointer = '<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="#1d76c2" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M9 11V5a2 2 0 0 1 4 0v6"/><path d="M13 10a2 2 0 0 1 4 0v2"/><path d="M17 12a2 2 0 0 1 4 0v3a7 7 0 0 1-7 7h-1a7 7 0 0 1-6-3.4L4.5 15a2 2 0 0 1 3.3-2.2L9 14"/></svg>',
  example = '<svg width="22" height="22" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M6 3h9l4 4v14H6z"/><path d="M15 3v4h4"/><path d="M9 12h7M9 16h7"/></svg>')

css <- "
body{background:#f4f7fa;color:#10243a}
.navbar{border-bottom:1px solid #dbe6ef}.navbar-brand{padding:0;display:flex;align-items:center}
.brand{display:flex;align-items:center;gap:10px;font-weight:700;font-size:1.3rem;color:#10243a}
.navbar .nav-link{color:#4a5a6b;font-weight:500;padding:16px 12px!important}
.navbar .nav-link.active{color:#10243a;box-shadow:inset 0 -3px 0 #1d76c2}
.step-num{display:inline-flex;align-items:center;justify-content:center;width:24px;height:24px;border-radius:50%;background:#e6eef5;color:#4a5a6b;font-size:.8rem;margin-right:8px}
.nav-link.active .step-num{background:#1d76c2;color:#fff}
.pill{display:inline-block;background:#fdf1d8;color:#7a5b00;border:1px solid #f1d9a6;border-radius:14px;padding:3px 12px;font-size:.8rem;font-weight:500}
@media (max-width:1400px){.step-num{width:22px;height:22px;margin-right:5px}.pill{padding:3px 10px;font-size:.75rem}}
.card{border:1px solid #dbe6ef;border-radius:12px;box-shadow:none}.card-header{background:#fff;border-bottom:1px solid #eef2f6;font-weight:600}
.muted{color:#5b6876;font-size:.85rem}.q{font-size:.8rem;color:#5b6876;margin:-6px 0 10px}.q .ok{color:#1b7f3b}.q .bad{color:#b42318}
.ask{border-left:4px solid #e0a21b;padding:8px 12px;margin:8px 0;background:#fffaf0}.ask h6{margin-bottom:4px}.reason{font-size:.85rem;color:#44515f}
.jc{color:#b35c00;font-weight:600}
.landing{max-width:1240px;margin:0 auto;padding:44px 16px 36px;text-align:center}
.landing h1{font-size:3.4rem;font-weight:700;letter-spacing:-.02em;margin:14px 0 8px}
.landing .subtitle{font-size:1.3rem;color:#1d76c2;font-weight:600;margin-bottom:8px}
.landing .lede{font-size:1.05rem;color:#4a5a6b;max-width:700px;margin:0 auto 34px}
.wf-legend{display:flex;justify-content:center;flex-wrap:wrap;gap:6px 18px;font-size:.8rem;color:#4a5a6b;margin:30px 0 30px}
.wf-legend i{display:inline-block;width:14px;height:14px;border-radius:4px;border:1.5px solid;margin-right:6px;vertical-align:-2px}
.cta .btn{padding:10px 34px;font-size:1.1rem;border-radius:8px}.cta p{margin-top:10px}
.principles{display:grid;grid-template-columns:repeat(4,1fr);gap:24px;text-align:left;margin-top:44px;padding-top:24px;border-top:1px solid #dbe6ef}
.principles b{display:block;font-size:.9rem;margin-bottom:2px}.principles span{font-size:.82rem;color:#5b6876}
@media (max-width:1100px){.principles{grid-template-columns:repeat(2,1fr)}}
.start-grid{display:grid;grid-template-columns:repeat(2,1fr);gap:16px}
.start-opt{display:flex;flex-direction:column;justify-content:flex-start;align-items:stretch;text-align:left;background:#fff;border:1.5px solid #dbe6ef;border-radius:12px;padding:18px;width:100%;color:#10243a}
button.start-opt:hover,button.start-opt:focus{border-color:#1d76c2;box-shadow:0 0 0 3px #e6eef5;outline:0}
.start-opt h5{font-weight:700;margin:12px 0 6px;font-size:1.05rem}.start-opt p{font-size:.85rem;color:#4a5a6b;margin-bottom:8px}
.start-icon{width:42px;height:42px;border-radius:10px;display:flex;align-items:center;justify-content:center;background:#f0f7fd;color:#1d76c2}
.start-opt .shiny-input-container{margin-bottom:4px;width:100%!important}
@media (max-width:900px){.start-grid{grid-template-columns:1fr}}
.plan-head{display:flex;justify-content:space-between;align-items:baseline;margin-bottom:4px}.plan-head h4{font-weight:700;margin:0}
.src-note{background:#f0f7fd;border:1px solid #cfe3f5;border-radius:8px;padding:8px 12px;font-size:.85rem;margin:6px 0 10px}
.tier-card{background:#fff;border:1px solid #dbe6ef;border-radius:12px;padding:18px 20px}
.funnel{display:flex;align-items:stretch;gap:8px;flex-wrap:wrap;margin:8px 0 10px}.fstat{flex:1 1 150px;background:#f4f7fa;border-radius:10px;padding:10px 14px}
.fstat .n{font-size:1.7rem;font-weight:700;line-height:1.1}.fstat .l{font-size:.8rem;color:#5b6876}.fstat.hl{background:#e3f0fb}.fstat.hl .n{color:#1d76c2}
.farrow{align-self:center;color:#9aabbd;font-size:1.6rem;line-height:1}
.tier-row{display:flex;gap:28px;align-items:center;flex-wrap:wrap;border-top:1px solid #eef2f6;margin-top:14px;padding-top:14px}.tier-right{flex:1 1 380px}
.click-hint{display:flex;align-items:center;gap:8px;background:#f0f7fd;border:1px solid #cfe3f5;border-radius:8px;padding:7px 12px;font-size:.86rem;margin-bottom:10px}
#trials_tbl .dataTables_scrollBody>table,#trials_tbl .dataTables_scrollHeadInner,#trials_tbl .dataTables_scrollHeadInner>table{min-width:2150px}
#trials_tbl .dt-foot{display:flex;align-items:center;gap:18px;flex-wrap:wrap;margin-top:10px;font-size:.88rem}#trials_tbl .dt-foot .dataTables_info{padding-top:0}#trials_tbl .dt-foot .dataTables_paginate{margin-left:auto;padding-top:0}
#trials_tbl tbody tr{cursor:pointer}#trials_tbl tbody tr:hover>td{box-shadow:inset 0 0 0 9999px rgba(29,118,194,.08)!important}
.dt-head h4{font-size:1.15rem;font-weight:700;margin-bottom:6px}.dt-meta{display:flex;gap:16px;align-items:center;flex-wrap:wrap;font-size:.88rem;margin-bottom:14px}
.pill-close{background:#e3f0fb;color:#1d5f9e;border-radius:999px;padding:1px 10px;font-size:.78rem}
.rd-table th{font-size:.72rem;text-transform:uppercase;letter-spacing:.04em;color:#5b6876;background:#f4f7fa;font-weight:600}.rd-table td{vertical-align:top}
.rd-table .quote{font-style:italic;color:#10243a;margin-top:3px}
.reason-box{background:#f4f7fa;border:1px solid #dbe6ef;border-radius:8px;padding:10px 12px;margin-bottom:14px}
.ov-box{border:1px solid #dbe6ef;border-radius:8px;padding:10px 12px}
.reg-grid{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));column-gap:28px}.reg-item{display:grid;grid-template-columns:200px 1fr;gap:10px;padding:5px 0;border-bottom:1px solid #eef2f6;font-size:.84rem}
.reg-l{color:#5b6876}.reg-role{display:inline-block;margin-left:6px;font-size:.68rem;background:#e3f0fb;color:#1d5f9e;border-radius:8px;padding:0 6px}
@media (max-width:1000px){.reg-grid{grid-template-columns:1fr}}
.eyebrow{font-size:.75rem;text-transform:uppercase;letter-spacing:.05em;color:#5b6876;font-weight:600}
.tier-value{font-size:2rem;font-weight:700;margin:2px 0 4px;line-height:1.2}
.tier-scale{display:flex;gap:4px;margin:10px 0}.tier-scale div{flex:1;text-align:center;font-size:.8rem;padding:5px 0;border-radius:6px;background:#eef2f6;color:#5b6876}
.tier-scale div.on{background:#1d76c2;color:#fff;font-weight:600}
.plan-list{padding-left:18px;font-size:.88rem}.plan-list li{margin-bottom:3px}
table.dataTable tbody td{vertical-align:top}
.match-sec{border-top:1px solid #eef2f6;padding-top:14px}.match-sec h6{font-weight:700;margin-bottom:10px}.match-sec .shiny-input-container{margin-bottom:8px}
.pf-steps{display:flex;gap:8px;flex-wrap:wrap;margin-bottom:14px}.pf-step{flex:1 1 160px;text-align:center;font-size:.85rem;padding:7px 10px;border-radius:8px;background:#e6eef5;color:#5b6876}
.pf-step.on{background:#1d76c2;color:#fff;font-weight:600}.pf-step.done{background:#e3f0fb;color:#1d5f9e}
body.modal-open #shiny-notification-panel{left:0;right:auto}
.model-sets{display:flex;gap:8px;flex-wrap:wrap;margin-bottom:12px}
.model-row{display:grid;grid-template-columns:1fr 270px;gap:12px;align-items:center;padding:6px 0;border-bottom:1px solid #eef2f6}.model-row .form-group{margin:0}
.back-bar{position:sticky;top:0;z-index:20;background:#f4f7fa;padding:8px 0;margin-bottom:4px}.back-bar .btn{background:#fff;border:1px solid #cfdce8;color:#1d5f9e;font-weight:500}.back-bar .btn:hover{border-color:#1d76c2}
.pf-side{position:sticky;top:54px}.pf-side-body{position:relative}
.pf-sec+.pf-sec{margin-top:18px}.pf-sec-h{display:flex;justify-content:space-between;font-weight:600;border-bottom:1px solid #dbe6ef;padding-bottom:4px;margin-bottom:6px}
.pf-item{font-size:.88rem;padding:5px 0;border-bottom:1px solid #eef2f6}.pf-l{font-size:.78rem;color:#5b6876}.pf-quote{font-size:.78rem;color:#5b6876}.pf-quote .ok{color:#1b7f3b}.pf-quote .bad{color:#b42318}
"

start_modal <- function(msg = NULL) modalDialog(
  title = "How would you like to start?", size = "l", easyClose = TRUE, footer = modalButton("Close"),
  div(class = "start-grid",
    div(class = "start-opt",
      div(class = "start-icon", HTML(ICONS$upload)),
      h5("Upload a document"),
      p(sprintf("The synopsis or protocol as %s. The text is taken out for you to check.", PLAN_FILE_WORDS)),
      fileInput("plan_file", NULL, accept = PLAN_FILE_TYPES, buttonLabel = "Choose a file", placeholder = "", width = "100%"),
      if (!is.null(msg)) div(class = "text-danger small", msg),
      p(class = "muted small", "Scanned PDFs have no text to read. Nothing is sent to a model until you choose Read the plan.")),
    tags$button(id = "opt_type", type = "button", class = "start-opt action-button",
      div(class = "start-icon", HTML(ICONS$type)),
      h5("Type or paste"),
      p("Write the synopsis or paste a protocol excerpt. An example plan is there to try.")),
    div(class = "start-opt",
      div(class = "start-icon", HTML(ICONS$registry)),
      h5("Start from a registered trial"),
      p("The ClinicalTrials.gov record of a trial, as a plan, without its status, results or stop reason. Enrollment is taken only while the record gives it as an estimate. The trial is left out of its own precedents."),
      div(style = "display:flex;gap:8px", textInput("plan_nct", NULL, placeholder = "NCT01234567", width = "100%"),
          actionButton("nct_load", "Fetch", class = "btn-outline-primary", style = "height:38px"))),
    tags$button(id = "load_example", type = "button", class = "start-opt action-button",
      div(class = "start-icon", HTML(ICONS$example)),
      h5("Open the example dossier"),
      p("A finished dossier for a fictional lung cancer plan, built by the production models. It opens with no model calls and no cost."))))

ui <- page_navbar(
  title = div(class = "brand", HTML(ICONS$brand), "Precedent"),
  window_title = "Precedent",
  id = "tabs",
  fillable = FALSE,
  navbar_options = navbar_options(bg = "#ffffff", theme = "light"),
  theme = bs_theme(version = 5, primary = "#1d76c2", fg = "#10243a", bg = "#ffffff",
                   base_font = font_collection("Inter", "Segoe UI", "system-ui", "sans-serif")),
  header = tags$head(tags$style(HTML(paste0(css, DISPLAY_CSS, WORKFLOW_CSS, ERA_CSS))),
    tags$script(HTML("$(document).on('shiny:connected', function(){ Shiny.addCustomMessageHandler('focus', function(id){
      setTimeout(function(){ var el = document.getElementById(id); if (el) el.focus(); }, 350); });
      Shiny.addCustomMessageHandler('pfstep', function(id){ window.scrollTo({top: 0}); setTimeout(function(){ window.scrollTo({top: 0});
        var b = document.getElementById('pf_side_body'), s = id && document.getElementById(id); if (b && s) b.scrollTop = s.offsetTop - 8; }, 350); }); });"))),

  nav_panel("Home", value = "home",
    div(class = "landing",
      HTML(sub('width="26" height="22"', 'width="52" height="44"', ICONS$brand)),
      h1("Precedent"),
      p(class = "subtitle", "AI-assisted evidence finder and reviewer for your planned phase II oncology trial"),
      p(class = "lede", "Precedent finds the registered trials most like your plan, shows how each one ended, and reviews your plan against them."),
      workflow_diagram(),
      div(class = "wf-legend",
        span(tags$i(style = "background:#f0f7fd;border-color:#75adda"), "AI agent"),
        span(tags$i(style = "background:#f6f8fa;border-color:#9eaab6"), "Code"),
        span(tags$i(style = "background:#fef1f6;border-color:#e583a4"), "Statistics"),
        span(tags$i(style = "background:#fff8ec;border-color:#d5ad6b"), "You"),
        span(class = "muted", "Hover over or click a box to see what it does.")),
      div(class = "cta", actionButton("start", "Start", class = "btn-primary"),
          p(class = "muted", "Upload a synopsis or protocol, type one in, or open the example dossier.")),
      div(class = "principles", lapply(PRINCIPLES, function(x) div(tags$b(x[1]), span(x[2])))))),

  nav_panel(step_title(1, "Plan"), value = "plan", back_bar("plan"),
    layout_columns(col_widths = c(8, 4),
      card(card_body(
        div(class = "plan-head", h4("Your plan"), actionLink("plan_menu", "Choose another way to start")),
        uiOutput("plan_source"),
        textAreaInput("synopsis", NULL, "", rows = 18, width = "100%",
                      placeholder = "Type or paste the synopsis or protocol of the planned phase II cancer trial."),
        uiOutput("plan_words"),
        uiOutput("models_plan_ui"),
        div(actionButton("read", "Read the plan", class = "btn-primary")))),
      div(
        card(card_header("What the profiler looks for"),
             card_body(tags$ul(class = "plan-list", lapply(PLAN_ITEMS, tags$li)),
                       p(class = "muted", "Anything the plan leaves out is marked as not stated, and you can fill it in on the next screen."))),
        card(card_header("Example plan"),
             card_body(p(class = "muted", "A fictional single-arm trial in lung cancer after immunotherapy, for trying a live run."),
                       actionButton("ex_plan_load", "Put the example in the box", class = "btn-outline-primary")))))),

  nav_panel(step_title(2, "Profile"), value = "profile", back_bar("profile"), uiOutput("profile_ui")),
  nav_panel(step_title(3, "Match"), value = "match", back_bar("match"), uiOutput("match_ui")),
  nav_panel(step_title(4, "Dossier"), value = "dossier", back_bar("dossier"), uiOutput("dossier_ui")),
  nav_panel(tagList(span(class = "step-num", 5), textOutput("q_tab", inline = TRUE)), value = "questions", back_bar("questions"), uiOutput("questions_ui")),
  nav_panel(step_title(6, "What-if"), value = "whatif", back_bar("whatif"), uiOutput("whatif_ui")),

  nav_panel("About", value = "about",
    card(card_body(
      h5("What Precedent does"),
      p("The profiler reads the plan and quotes the passage behind every entry; a second model checks the profile, and code checks every quote word for word.",
        "Entries that are inferred, unquoted or flagged are put to you before anything is computed."),
      p("The app searches ClinicalTrials.gov for the phase II cancer trials of the chosen condition group, as their records stand that day.",
        "Code ranks the trials whose four-year window has closed:",
        "tumour words first, then the setting and line of therapy, then biomarker selection, with design as a tie-break.",
        "The matcher reads the top candidates and rates tumour and setting, line of therapy and biomarker selection as same, adjacent or different,",
        "without seeing any outcome. It marks a rating it cannot settle as a judgment call and writes a question for you.",
        "The labeller reads why each stopped trial stopped; a keyword rule and a rule check send doubtful texts to a second model."),
      p("The dossier lists the precedents with their design, assumptions and outcomes. The evidence tier says whether the close precedents (same or adjacent on tumour and line), each counted once, are numerous enough to show a failure rate.",
        "The advisor, an LLM with its own skill and a memory of the session, suggests changes to the parts of the plan the team can change.",
        "Code calls it only when a contrast between close precedents is at least indicative and favours the change, checks its text and supplies every number."),
      h5("Benchmark"),
      p("These are directions only: we will not run a benchmark until Precedent is more mature. The benchmark would ask how well Precedent predicts the recruitment outcome of a trial, compared with:"),
      tags$ol(tags$li("general-purpose language models;"), tags$li("other prediction models;"), tags$li("human judgement.")),
      p("Two directions keep a model from having read the outcomes it is asked to predict:"),
      tags$ul(class = "list-unstyled ps-3",
        tags$li(class = "mb-1", "(a) ", strong("Past trials, less advanced models."), " Models released before the outcomes of the trial pool were public, used with web search off, cannot have read an outcome."),
        tags$li("(b) ", strong("Trials still recruiting, most advanced models."), " Any model can be used, the newest included, because these trials have no outcome to read yet.")),
      h5("Known limits of this draft"),
      tags$ul(
        tags$li("Registry fields come from the records as they stand today, not as they stood when each trial started; the site count of a stopped trial may be the final, shorter list."),
        tags$li("ClinicalTrials.gov changes every day, so the same plan can find other trials later. Each dossier keeps the date of its search, the search itself and the trials found."),
        tags$li("Planned enrollment is left out of the similarity weights: finished trials report actual enrollment, which reflects the outcome."),
        tags$li("Trials with every site in China enter no rate, because most of their records end in unknown status."),
        tags$li("The ranking that decides which trials are read was checked on 259 development pairs from three matcher tests only."),
        tags$li("Every step starts on Claude Opus 5.5. The matcher and the second reader were tested on it; the other five steps were tested on smaller Claude models, which can be chosen under Change models. Claude Opus 5.6 can be chosen too; it has not been run on the development pairs."),
        tags$li("Text taken from a PDF loses the layout of tables; check it in the plan box before reading the plan.")),
      h5("Wording"),
      p("Precedents describe what happened to trials like the plan. Differences between precedents are associations in the registry, not effects of a design choice.")))),
  nav_spacer(),
  nav_item(uiOutput("status_pill"))
)

server <- function(input, output, session) {
  rv <- reactiveValues(pr = NULL, state = NULL, adv = NULL, sp = NULL, cost = NULL, adv_cost = NULL, elig_extra = list(),
                       plan_src = NULL, upload_msg = NULL, skip_tab_menu = FALSE, detail_nct = NULL,
                       pstep = "pool", pdone = character(0), psnap = NULL, agents = PRECEDENT$agents, sp_agents = NULL,
                       groups = NULL, groups_error = NULL, search_again = 0)

  output$status_pill <- renderUI({
    txt <- if (PRECEDENT$llm_mode == "mock") "Mock mode: synthetic readings, no model calls"
           else if (PRECEDENT$llm_mode == "cache") "Cache mode: cached readings only"
           else if (isTRUE(rv$state$meta$example)) "Example dossier: fictional plan"
    if (!is.null(txt)) span(class = "pill", txt)
  })

  # ---- moving between the stages --------------------------------------------------------
  # Going back changes nothing by itself: what was read, confirmed and built stays. Within the profile, back
  # reopens the section before; from the first section, or once all three are confirmed, it opens the plan.
  go_to <- function(tab) { nav_select("tabs", tab); session$sendCustomMessage("pfstep", "") }
  lapply(setdiff(names(STAGES), c("home", "profile")), function(s) observeEvent(input[[paste0("back_", s)]], go_to(stage_before(s))))
  section_before <- function() { i <- match(rv$pstep, PROFILE_SECTIONS, nomatch = 1); if (i > 1) PROFILE_SECTIONS[i - 1] }
  observe({ k <- section_before(); updateActionButton(session, "back_profile", label = back_label(if (is.null(k)) STAGES[["plan"]] else PROFILE_STEPS[[k]])) })
  observeEvent(input$back_profile, { k <- section_before(); if (is.null(k)) go_to("plan") else edit_section(k) })

  # ---- models (R/models.R) ---------------------------------------------------------------
  # One window sets the model of every step. It is linked from each place that shows a cost; the
  # choice holds for the session and applies from the next call.
  models_line <- function(id) p(class = "muted mb-2", sprintf("Models: %s. ", agents_label(rv$agents)), actionLink(id, "Change models"))
  output$models_plan_ui <- renderUI(models_line("models_plan"))
  output$models_match_ui <- renderUI(models_line("models_match"))
  output$models_whatif_ui <- renderUI(models_line("models_whatif"))
  models_modal <- function() modalDialog(title = "Models", size = "l", easyClose = TRUE,
    p("Every step starts on Claude Opus 5.5. (tested) marks the model a step was tested with; for five of the seven steps that is a smaller model, which costs less. Claude Opus 5.6 is newer; its readings have not been checked on this task."),
    div(class = "model-sets",
      actionButton("md_set_opus55", "Opus 5.5 for every step", class = "btn-outline-primary btn-sm"),
      actionButton("md_set_opus56", "Opus 5.6 for every step", class = "btn-outline-primary btn-sm"),
      actionButton("md_set_tested", "Tested models", class = "btn-outline-primary btn-sm")),
    div(lapply(names(MODEL_STEPS), function(s) div(class = "model-row",
      div(strong(MODEL_STEPS[[s]][1]), span(class = "muted", MODEL_STEPS[[s]][2])),
      selectInput(paste0("md_", s), NULL, model_options(s), selected = rv$agents[[s]]$model, selectize = FALSE, width = "100%")))),
    div(class = "mt-3", textOutput("models_cost")),
    p(class = "muted small mt-2 mb-0", "A plan already read keeps its profile until you read it again."),
    footer = tagList(modalButton("Cancel"), actionButton("md_save", "Use these models", class = "btn-primary")))
  chosen_models <- reactive({
    ch <- lapply(setNames(nm = names(MODEL_STEPS)), function(s) input[[paste0("md_", s)]])
    agents_with(ch[!vapply(ch, is.null, TRUE)])
  })
  output$models_cost <- renderText({
    n <- input$n_cand %||% 20; r <- input$n_reads %||% 1; w <- plan_word_count(input$synopsis); if (!w) w <- 600; a <- chosen_models()
    sprintf("A dossier of %s trials costs about $%.2f, every step included%s.", n, dossier_total_cost(n, r, a, w),
            if (identical(a, PRECEDENT$tested_agents)) "" else sprintf("; about $%.2f on the tested models", dossier_total_cost(n, r, PRECEDENT$tested_agents, w)))
  })
  lapply(c("models_plan", "models_match", "models_whatif"), function(id) observeEvent(input[[id]], showModal(models_modal())))
  fill_models <- function(agents) for (s in names(MODEL_STEPS)) updateSelectInput(session, paste0("md_", s), selected = agents[[s]]$model)
  observeEvent(input$md_set_opus55, fill_models(agents_all("claude-opus-5-5")))
  observeEvent(input$md_set_opus56, fill_models(agents_all("claude-opus-5-6")))
  observeEvent(input$md_set_tested, fill_models(PRECEDENT$tested_agents))
  observeEvent(input$md_save, {
    rv$agents <- chosen_models(); removeModal()
    showNotification(sprintf("Models: %s, from the next call.", agents_label(rv$agents)), type = "message", duration = 6)
  })

  # ---- landing page and the start menu --------------------------------------------------
  observeEvent(input$start, {
    rv$skip_tab_menu <- TRUE
    nav_select("tabs", "plan")
    rv$upload_msg <- NULL
    showModal(start_modal())
  })
  observeEvent(input$tabs, {
    if (isTRUE(rv$skip_tab_menu)) { rv$skip_tab_menu <- FALSE; return() }
    if (identical(input$tabs, "plan") && !nzchar(trimws(input$synopsis %||% "")) && is.null(rv$pr)) showModal(start_modal())
  }, ignoreInit = TRUE)
  observeEvent(input$plan_menu, showModal(start_modal()))

  observeEvent(input$opt_type, {
    removeModal()
    rv$plan_src <- list(type = "typed")
    session$sendCustomMessage("focus", "synopsis")
  })

  # A registered trial as the plan (nct_plan_text, R/dossier.R). The record's text does not carry
  # its own NCT number, so the number is kept in plan_src and excluded from the precedents; the
  # era then ends the year before the trial started, so its precedents are trials its planners could see.
  observeEvent(input$nct_load, {
    nct <- toupper(trimws(input$plan_nct %||% ""))
    if (!grepl("^NCT[0-9]{8}$", nct)) { showNotification("Enter an NCT number such as NCT01234567.", type = "warning"); return() }
    res <- tryCatch(withProgress(message = paste("Fetching", nct, "from ClinicalTrials.gov"), value = 0.5, nct_plan_text(nct)),
                    error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    req(res)
    updateTextAreaInput(session, "synopsis", value = res$text)
    rv$plan_src <- list(type = "registered trial", nct = nct, start = res$start, name = paste("ClinicalTrials.gov record", nct),
                        pages = NA, words = plan_word_count(res$text))
    removeModal()
    nav_select("tabs", "plan")
    showNotification(sprintf("Took the record of %s%s. Check the text, then read the plan.", nct,
                             if (!is.na(res$start)) sprintf(" (started %s)", format(res$start, "%B %Y")) else ""), duration = 8)
  })
  era_end_default <- function() {   # a registered trial: the year before it started
    s <- rv$plan_src; latest <- latest_start_year(Sys.Date())
    if (identical(s$type, "registered trial") && !is.null(s$start) && !is.na(s$start))
      max(PRECEDENT$start_year_from, min(latest, as.integer(format(s$start, "%Y")) - 1L)) else latest
  }
  plan_nct <- function() { s <- rv$plan_src; if (identical(s$type, "registered trial")) s$nct else character(0) }

  observeEvent(input$plan_file, {
    f <- input$plan_file; req(f)
    res <- tryCatch(plan_text_from_file(f$datapath, f$name), error = function(e) conditionMessage(e))
    if (is.character(res)) { showModal(start_modal(res)); return() }
    updateTextAreaInput(session, "synopsis", value = res$text)
    rv$plan_src <- res
    removeModal()
    nav_select("tabs", "plan")
    showNotification(sprintf("Took %s words from %s. Check the text, then read the plan.", format(res$words, big.mark = ","), res$name), duration = 8)
  })

  output$plan_source <- renderUI({
    s <- rv$plan_src
    if (is.null(s) || is.null(s$name)) return(NULL)
    div(class = "src-note", strong(s$name), sprintf(" (%s%s words). ", if (!is.na(s$pages)) sprintf("%d page%s, ", s$pages, if (s$pages == 1) "" else "s") else "",
                                                     format(s$words, big.mark = ",")),
        if (identical(s$type, "registered trial")) "The registry has no field for the statistical assumptions or the accrual period. Add them to the text if you know them."
        else "Check the text against the document. Tables lose their layout, and you can cut parts that are not the plan.")
  })
  output$plan_words <- renderUI({
    w <- plan_word_count(input$synopsis)
    if (!w) return(NULL)
    tagList(
      p(class = "muted", sprintf("%s words.%s", format(w, big.mark = ","),
        if (PRECEDENT$llm_mode == "live") sprintf(" Reading the plan takes two model calls, about $%.2f.", plan_read_cost(w, rv$agents)) else "")),
      if (w > PLAN_LONG_WORDS) div(class = "alert alert-warning small",
        "The profiler reads the whole text. A full protocol costs more to read and buries the plan's key entries; keeping the synopsis and the eligibility sections gives a cheaper and more focused reading."))
  })

  observeEvent(input$ex_plan_load, {
    updateTextAreaInput(session, "synopsis", value = read_plan_file(EXAMPLE_PLAN))
    rv$plan_src <- list(type = "example plan")
  })

  # ---- example dossier (no model calls) ----------------------------------------------
  observeEvent(input$load_example, {
    removeModal()
    ex <- tryCatch(readRDS(file.path("examples", "example_dossier.rds")),
                   error = function(e) { showNotification("The example dossier file is missing.", type = "error"); NULL })
    req(ex)
    st <- refresh_dossier(ex$state)   # recomputes the display columns with the current code; no model calls
    st$meta$example <- TRUE
    rv$pr <- list(profile = st$profile, source = st$synopsis, read_at = Sys.time(), verifier_log = NULL, verifier_ok = TRUE,
                  questions = data.frame(id = character(), field = character(), question = character(), stringsAsFactors = FALSE))
    rv$state <- st; rv$adv <- ex$adv; rv$sp <- NULL; rv$elig_extra <- list(); rv$plan_src <- list(type = "example dossier")
    rv$psnap <- st$profile; rv$pdone <- PROFILE_SECTIONS; rv$pstep <- "done"
    rv$groups <- data.frame(mesh_id = st$plan$group_id, term = st$plan$group_term, n_trials = NA, direct = FALSE); rv$groups_error <- NULL
    rv$cost <- list(calls = 0, cost = 0); rv$adv_cost <- list(calls = 0, cost = 0)
    updateTextAreaInput(session, "synopsis", value = st$synopsis)
    go_to("dossier")
    showNotification("Example dossier opened; no model calls were made.", duration = 6)
  })

  # ---- 1 plan -> profiler and verifier -------------------------------------------
  observeEvent(input$read, {
    if (!nzchar(trimws(input$synopsis %||% ""))) { showNotification("Type, paste or upload the plan first.", type = "warning"); return() }
    before <- nrow(usage_rows())
    res <- tryCatch(withProgress(message = "Profiler and checker reading the plan", value = 0.3, profile_plan(input$synopsis, rv$agents)),
                    error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    req(res)
    look_up_groups(c(.s(res$profile$mesh_term), .s(res$profile$mesh_broader)))
    res$read_at <- Sys.time()   # the same reading twice still gives a fresh form, without the entries typed before
    rv$pr <- res; rv$state <- NULL; rv$adv <- NULL; rv$sp <- NULL; rv$elig_extra <- list()
    rv$psnap <- res$profile; rv$pdone <- character(0); rv$pstep <- "pool"
    cst <- run_cost(before)
    showNotification(sprintf("Profile ready (%d call%s, $%.4f). %d item%s to check.", cst$calls, if (cst$calls == 1) "" else "s",
                             cst$cost, nrow(res$questions), if (nrow(res$questions) == 1) "" else "s"), type = "message")
    go_to("profile")
  })

  # ---- 2 profile -------------------------------------------------------------------
  quote_marks <- function(qs, src) lapply(unlist(qs), function(q) { ok <- quote_in_source(q, src)
    span(span(class = if (ok) "ok" else "bad", if (ok) "\u2713 " else "\u2717 not found: "), em(sprintf("\u201c%s\u201d ", q))) })
  # An entry the plan does not state shows as an empty box, or as "Not stated" in a list; never as its code.
  field_input <- function(p0, src, f) {
    e <- p0[[f]]; id <- paste0("pf_", f); lab <- FIELD_LABELS_V3[[f]]
    val <- if (f == "countries") paste(stated(e$values), collapse = "; ") else .s(e$value)
    none <- "Not stated in the plan"
    qs <- unlist(e$quotes)
    inp <- if (f %in% names(VALUE_LABELS)) selectInput(id, lab, value_choices(f), selected = val, width = "100%")
           else if (f %in% LONG_FIELDS) textAreaInput(id, lab, c(stated(val), "")[1], rows = 2, width = "100%", placeholder = none, autoresize = TRUE)
           else textInput(id, lab, c(stated(val), "")[1], width = "100%", placeholder = none)
    if (f == "sponsor_class") inp <- tagList(inp, div(class = "q", "Sponsors are compared in these three groups. ClinicalTrials.gov files universities and hospitals under \u201cOther\u201d."))
    tagList(inp, div(class = "q", status_badge(e$status), " ",
      if (!length(qs)) span("No passage quoted.")
      else quote_marks(qs, src),
      if (nzchar(.s(e$note))) span(class = "muted", paste0(" Note: ", plain_codes(.s(e$note), f)))))
  }

  # The profile is confirmed one section at a time: patient pool, design and planning,
  # eligibility. The left side shows the open section, the right side the sections already
  # confirmed (rv$psnap, a copy taken at each confirmation). The match page opens only after the
  # three sections, so code ranks trials against a confirmed profile only.
  # Every section stays in the page and is hidden by output$pstep ("done" once all are confirmed),
  # so edits survive a change of section.
  output$pstep <- renderText(rv$pstep)
  outputOptions(output, "pstep", suspendWhenHidden = FALSE)
  profile_done <- function() all(PROFILE_SECTIONS %in% rv$pdone)

  open_questions <- function(key) {
    qq <- rv$pr$questions
    setdiff(qq$id[question_section(qq$field) == key], input[[paste0("pq_", key)]] %||% character(0))
  }
  # TRUE when every question of the section is ticked; otherwise says so.
  questions_settled <- function(key) {
    n <- length(open_questions(key))
    if (n) showNotification(sprintf("Tick the %d item%s at the top of this section first.", n, if (n == 1) "" else "s"), type = "warning", duration = 8)
    !n
  }
  question_box <- function(qq, key) {
    qq <- qq[question_section(qq$field) == key, ]
    if (!nrow(qq)) return(NULL)
    div(class = "ask mb-3", tags$h6(sprintf("Please check %d item%s", nrow(qq), if (nrow(qq) == 1) "" else "s")),
      p(class = "muted", "The profiler could not settle these entries with confidence. Check or correct each one against your text, then tick it."),
      checkboxGroupInput(paste0("pq_", key), NULL, choiceNames = lapply(seq_len(nrow(qq)), function(i)
        HTML(sprintf("<b>%s</b>: %s", field_label(qq$field[i]), htmltools::htmlEscape(qq$question[i])))),
        choiceValues = qq$id, width = "100%"))
  }
  # Form on the left, confirmed sections on the right; shared by the profile and match pages.
  with_side <- function(left, title, side) layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)), left,
    card(class = "pf-side", fill = FALSE, card_header(title),
         card_body(id = paste0(side, "_body"), class = "pf-side-body", fillable = FALSE, min_height = "120px", max_height = "calc(100vh - 195px)",
                   uiOutput(side))))

  output$profile_ui <- renderUI({
    pr <- rv$pr
    if (is.null(pr)) return(card(card_body(p("Read a plan first."))))
    p0 <- pr$profile; qq <- pr$questions
    section <- function(key, note, ...) conditionalPanel(sprintf("output.pstep == '%s'", key),
      card(card_header(PROFILE_STEPS[[key]]), card_body(p(class = "muted", note), question_box(qq, key), ...)))
    confirm <- function(key) div(class = "text-end mt-2", actionButton(paste0("pf_ok_", key), "Confirm", class = "btn-primary px-4"))
    tagList(
      uiOutput("pf_steps"),
      with_side(title = "Confirmed so far", side = "pf_side", left = div(
        section("pool", "The matcher compares these entries with each registered trial.",
          lapply(POOL_FIELDS, function(f) field_input(p0, pr$source, f)), confirm("pool")),
        section("design", "Code compares these entries, and the dossier shows them next to each precedent.",
          lapply(DESIGN_FIELDS, function(f) field_input(p0, pr$source, f)),
          div(actionButton("sp_find", "Match the sponsor to registry names (one model call)")),
          uiOutput("sp_ui"), confirm("design")),
        section("elig", "Untick a restriction to leave it out, or add one the profiler missed.",
          uiOutput("elig_ui"),
          layout_columns(col_widths = c(4, 6, 2),
            selectInput("el_cat", "Add a restriction", setNames(ELIG_CATEGORIES_V3, ELIG_LABELS[ELIG_CATEGORIES_V3])),
            textAreaInput("el_text", "Criterion", rows = 2, width = "100%", autoresize = TRUE),
            div(style = "margin-top:32px", actionButton("el_add", "Add"))),
          confirm("elig")),
        conditionalPanel("output.pstep == 'done'", card(card_header("Profile confirmed"), card_body(
          p("All three sections are confirmed. To change one, choose Edit on the right."),
          div(class = "text-end", actionButton("to_match", "Continue to Match", class = "btn-primary px-4"))))))))
  })

  output$pf_steps <- renderUI({
    div(class = "pf-steps", lapply(seq_along(PROFILE_SECTIONS), function(i) { k <- PROFILE_SECTIONS[i]
      done <- k %in% rv$pdone
      div(class = paste("pf-step", if (k == rv$pstep) "on" else if (done) "done"), if (done) "\u2713 " else paste0(i, ". "), PROFILE_STEPS[[k]]) }))
  })

  # The confirmed sections, each with an Edit link. `pre` keeps the ids of the two pages apart.
  confirmed_sections <- function(pre) {
    pr <- rv$pr; p <- rv$psnap; req(pr, p)
    done <- intersect(PROFILE_SECTIONS, rv$pdone)
    if (!length(done)) return(p(class = "muted mb-0", "Each section you confirm is kept here."))
    # an edited entry no longer rests on the passage the profiler quoted, so none is shown
    quotes <- function(e) if (length(unlist(e$quotes)) && !identical(e$status, "user")) div(class = "pf-quote", quote_marks(e$quotes, pr$source))
    entry <- function(f) div(class = "pf-item", div(class = "pf-l", FIELD_LABELS_V3[[f]], " ", status_badge(p[[f]]$status)),
                             div(plan_value(p, f)), quotes(p[[f]]))
    body <- function(k) switch(k,
      pool = lapply(POOL_FIELDS, entry),
      design = tagList(lapply(DESIGN_FIELDS, entry),
        if (!is.null(rv$sp) && length(input$sp_names)) div(class = "pf-item", div(class = "pf-l", "Registry names counted as the sponsor"), paste(input$sp_names, collapse = "; "))),
      elig = { items <- p$eligibility$items
        if (!length(items)) p(class = "muted", "No restriction kept.")
        else lapply(items, function(it) div(class = "pf-item", div(class = "pf-l", elig_label(.s(it$category))),
                                            div(.s(it$criterion)))) })
    lapply(done, function(k) div(class = "pf-sec", id = paste0(pre, "_sec_", k),
      div(class = "pf-sec-h", span(PROFILE_STEPS[[k]]), actionLink(paste0(pre, "_edit_", k), "Edit")), body(k)))
  }
  output$pf_side <- renderUI(confirmed_sections("pf"))
  output$match_side <- renderUI(confirmed_sections("mt"))

  edit_section <- function(k) {
    rv$pdone <- setdiff(rv$pdone, k); rv$pstep <- k
    go_to("profile")
  }
  lapply(PROFILE_SECTIONS, function(k) {
    observeEvent(input[[paste0("pf_ok_", k)]], {
      req(rv$pr)
      if (!questions_settled(k)) return()
      f <- switch(k, pool = POOL_FIELDS, design = DESIGN_FIELDS, elig = "eligibility")
      s <- rv$psnap; s[f] <- confirmed_profile()[f]; rv$psnap <- s
      rv$pdone <- union(rv$pdone, k)
      rv$pstep <- c(setdiff(PROFILE_SECTIONS, rv$pdone), "done")[1]
      if (rv$pstep == "done") nav_select("tabs", "match")
      session$sendCustomMessage("pfstep", paste0("pf_sec_", k))
    })
    observeEvent(input[[paste0("pf_edit_", k)]], edit_section(k))
    observeEvent(input[[paste0("mt_edit_", k)]], edit_section(k))
  })
  observeEvent(input$to_match, go_to("match"))
  observeEvent(input$to_profile, go_to("profile"))

  # The eligibility list renders on its own: adding a restriction re-renders only the list,
  # keeps the ticks already set and ticks the new item; the rest of the profile keeps its edits.
  output$elig_ui <- renderUI({
    pr <- rv$pr; req(pr)
    items <- c(pr$profile$eligibility$items %||% list(), rv$elig_extra)
    el_names <- lapply(seq_along(items), function(i) { it <- items[[i]]; qs <- unlist(it$quotes)
      ok <- length(qs) && all(vapply(qs, quote_in_source, TRUE, source = pr$source))
      HTML(sprintf("<b>%s</b>: %s <span class='%s'>%s</span>", ELIG_LABELS[[.s(it$category)]] %||% .s(it$category), htmltools::htmlEscape(.s(it$criterion)),
                   if (ok) "text-success" else "text-danger", if (!length(qs)) "(added by you)" else if (ok) "\u2713 quoted" else "\u2717 quote not found")) })
    prev <- isolate(input$pf_elig)
    sel <- if (!length(rv$elig_extra) || is.null(prev)) as.character(seq_along(items)) else union(prev, as.character(length(items)))
    checkboxGroupInput("pf_elig", "Restrictions in the plan (untick one to leave it out)", choiceNames = el_names,
                       choiceValues = as.character(seq_along(items)), selected = sel, width = "100%")
  })
  observeEvent(input$el_add, {
    req(nzchar(trimws(input$el_text %||% "")))
    rv$elig_extra <- c(rv$elig_extra, list(list(category = input$el_cat, criterion = trimws(input$el_text), quotes = list())))
  })

  observeEvent(input$sp_find, {
    nm <- input$pf_sponsor_name %||% ""
    if (!nzchar(trimws(nm)) || nm == "NOT_STATED") { showNotification("Enter the sponsor name first.", type = "warning"); return() }
    sp <- rv$agents$sponsor; rv$sp_agents <- rv$agents["sponsor"]
    rv$sp <- tryCatch(withProgress(message = "Matching the sponsor", value = 0.5, pick_sponsor(nm, NULL, sp$model, sp$effort)),
                      error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
  })
  output$sp_ui <- renderUI({
    sp <- rv$sp; req(sp)
    tagList(selectizeInput("sp_names", "Registry names counted as the sponsor", choices = sp$shortlist,
                           selected = sp$matches, multiple = TRUE, width = "100%"),
            p(class = "muted", if (length(sp$related)) paste("Related, not counted:", paste(sp$related, collapse = "; ")) else "No related names."),
            p(class = "muted", sp$reason))
  })

  confirmed_profile <- reactive({
    pr <- rv$pr; p <- pr$profile
    # An entry counts as edited only when its words differ: an empty box is "not stated", and spacing does not matter.
    for (f in setdiff(c(POOL_FIELDS, DESIGN_FIELDS), "countries")) {
      v <- input[[paste0("pf_", f)]]; if (is.null(v)) next
      v <- if (length(stated(trimws(v)))) trimws(v) else "NOT_STATED"
      if (!identical(norm_ws(v), norm_ws(c(stated(p[[f]]$value), "NOT_STATED")[1]))) { p[[f]]$value <- v; p[[f]]$status <- "user"; p[[f]]$note <- "Edited by the user." }
    }
    cv <- input$pf_countries
    if (!is.null(cv)) { vals <- stated(trimws(strsplit(cv, ";", fixed = TRUE)[[1]]))
      if (!identical(vals, stated(p$countries$values))) { v <- if (length(vals)) vals else "NOT_STATED"
        p$countries$values <- as.list(v); p$countries$value <- paste(v, collapse = "; "); p$countries$status <- "user" } }
    p <- group_sponsor(p)   # a sponsor name the user typed can name a cooperative group
    items <- c(p$eligibility$items %||% list(), rv$elig_extra)
    keep <- as.integer(input$pf_elig %||% character(0))
    p$eligibility$items <- items[keep[keep >= 1 & keep <= length(items)]]
    p
  })

  # ---- 3 match ---------------------------------------------------------------------
  # Which trials are compared with the plan: the user sets the condition group, the era and the number
  # of trials to read, and code ranks. The page is rendered with each new profile, also while its tab is
  # hidden, and stays in the browser, so the choices survive a return to the profile.
  # The conditions to choose from are looked up on ClinicalTrials.gov when the plan is read (find_groups,
  # R/search.R); a look-up that fails leaves a message and the box to search for another condition.
  look_up_groups <- function(terms) {
    rv$groups_error <- NULL
    rv$groups <- tryCatch(withProgress(message = "Looking up the condition on ClinicalTrials.gov", value = 0.5, find_groups(terms)),
                          error = function(e) { rv$groups_error <- conditionMessage(e); NULL })
  }
  group_choices <- function(g) if (NROW(g)) setNames(g$mesh_id, paste0(g$term, ifelse(is.na(g$n_trials), "", sprintf(" (%s trials%s)",
    format(g$n_trials, big.mark = ",", trim = TRUE), ifelse(g$direct, " filed under this term itself", ""))))) else character(0)
  observeEvent(input$mesh_find, {
    if (!nzchar(trimws(input$mesh_new %||% ""))) { showNotification("Enter a condition first.", type = "warning"); return() }
    old <- rv$groups; look_up_groups(input$mesh_new); new <- rv$groups
    if (!NROW(new)) { showNotification(rv$groups_error %||% "No phase II cancer trial was found for this condition. Try another word for it.", type = "warning", duration = 10); rv$groups <- old; return() }
    rv$groups <- rbind(new, old[!old$mesh_id %in% new$mesh_id, ]); rv$groups_error <- NULL
    updateSelectInput(session, "mesh", choices = group_choices(rv$groups), selected = new$mesh_id[1])
  })
  output$match_ui <- renderUI({
    pr <- rv$pr
    if (is.null(pr)) return(card(card_body(p("Read a plan and confirm its profile first."))))
    p0 <- pr$profile
    choices <- group_choices(isolate(rv$groups))
    with_side(title = "Confirmed profile", side = "match_side", left = div(
      conditionalPanel("output.pstep != 'done'", card(card_header("Confirm the profile first"), card_body(
        p("Trials are ranked against your confirmed profile. ", textOutput("match_wait", inline = TRUE)),
        div(actionButton("to_profile", "Confirm the profile", class = "btn-primary"))))),
      conditionalPanel("output.pstep == 'done'", card(card_header("Choose the trials to compare with your plan"), card_body(
        p("The app searches ClinicalTrials.gov for the trials of the condition group, code ranks them by how well they fit your plan, and the matcher reads only the closest ones. You set the condition group, the years and how many to read. No model is called until you press the button at the bottom."),
        div(uiOutput("match_funnel"), uiOutput("match_note")),
        question_box(pr$questions, "match"),
        div(class = "match-sec", tags$h6("Condition group"),
          selectInput("mesh", NULL, choices, width = "100%"),
          p(class = "muted", sprintf("The cancer your plan is compared within, as a MeSH term of ClinicalTrials.gov. The profiler proposed \u201c%s\u201d (broader: \u201c%s\u201d).", .s(p0$mesh_term), .s(p0$mesh_broader))),
          uiOutput("group_note"),
          tags$details(class = "mt-1", open = if (!length(choices)) NA, tags$summary(class = "muted", "None of these fits? Search for another condition"),
            div(class = "mt-2", style = "display:flex;gap:8px",   # with no group found, the box holds the profiler's term, to search again or to change
                textInput("mesh_new", NULL, if (!length(choices)) c(stated(p0$mesh_term), "")[1] else "", placeholder = "Esophageal Neoplasms", width = "100%"),
                actionButton("mesh_find", "Search", class = "btn-outline-primary", style = "height:36px;padding:0 18px")))),
        div(class = "match-sec", tags$h6("Precedent era"),
          sliderInput("era", "Trials of the group that started in", min = 1990, max = latest_start_year(Sys.Date()),
                      value = c(PRECEDENT$start_year_from, isolate(era_end_default())), step = 1, sep = "", ticks = FALSE, width = "100%"),
          uiOutput("era_ui")),
        div(class = "match-sec", tags$h6("Trials for the matcher"),
          p(class = "muted", "Code ranks the trials in the era by how well their registry text fits your profile. Tumour words count most; next come whether the trial treats the cancer, its stage and the line of therapy; then biomarker, with design to break ties. The matcher reads the top of the list and rates each trial as same, adjacent or different from your plan, without seeing how the trial ended. The ranking compares words, so a relevant trial described in other words can be missed; a larger number widens the search."),
          layout_columns(col_widths = c(6, 6),
            numericInput("n_cand", "Trials the matcher will read", 20, min = 3, max = 100),
            numericInput("n_reads", "Reads per trial", 1, min = 1, max = 3)),
          textOutput("call_estimate"), uiOutput("models_match_ui")),
        div(class = "text-end mt-2", actionButton("run", "Match and build the dossier", class = "btn-primary px-4")))))))
  })
  outputOptions(output, "match_ui", suspendWhenHidden = FALSE)
  output$match_wait <- renderText(paste0("Still to confirm: ", paste(tolower(PROFILE_STEPS[setdiff(PROFILE_SECTIONS, rv$pdone)]), collapse = ", "), "."))

  # The trials of the chosen group, searched on ClinicalTrials.gov when the profile is confirmed and then kept
  # in memory (search_group, R/search.R); a text when the search failed.
  group_reg <- reactive({
    rv$search_again; req(rv$pr, nzchar(input$mesh %||% ""), profile_done())
    withProgress(message = "Searching ClinicalTrials.gov", value = 0, tryCatch(
      search_group(input$mesh, function(stage, v) setProgress(value = v, detail = stage)), error = conditionMessage))
  })
  observeEvent(input$search_again, rv$search_again <- rv$search_again + 1)
  output$group_note <- renderUI({
    if (!is.null(rv$groups_error) && !NROW(rv$groups)) return(p(class = "text-danger", rv$groups_error))
    if (!NROW(rv$groups)) return(p(class = "text-danger", "ClinicalTrials.gov has no phase II cancer trial under these terms. Search for another condition."))
    g <- group_reg(); req(is.list(g)); s <- g$search; out <- s$found - s$in_scope
    p(class = "muted", sprintf("Searched on %s: %s interventional phase II trials%s; trials that are also phase I or phase III are left out.%s", format(as.Date(substr(s$searched_at, 1, 10)), "%d %B %Y"),
        format(s$in_scope, big.mark = ","), if (out) sprintf(", after %d without a cancer were dropped", out) else "",
        if (s$term_itself_only) sprintf(" With the cancers below it, this term has more than %s trials, so only those filed under the term itself were searched.", format(SEARCH_MAX, big.mark = ",")) else ""))
  })

  # Precedent era (R/era.R): which trials of the condition group can be precedents, and which of
  # them code ranks highest, for the matcher to read. Code only, on the trials held in memory, so the
  # page follows its controls at no cost. The sponsor matches, if found, enter the ranking as in the run.
  # Code ranks every scorable trial of the group once per profile, group and sponsor match; the
  # era and the number of reads then only filter and cut that order, which gives the same trials
  # as ranking within the era (checked on the example, 2026-12-20), so the slider costs nothing.
  group_rank <- reactive({
    pr <- rv$pr; reg <- group_reg(); req(is.list(reg))
    prof <- rv$psnap; sponsors <- if (!is.null(rv$sp)) input$sp_names
    self <- unique(c(plan_nct(), regmatches(pr$source, gregexpr("NCT[0-9]{8}", pr$source))[[1]]))
    withProgress(message = "Ranking the condition group", value = 0.5, {
      if (length(sponsors)) reg <- with_sponsors(reg, sponsors)
      plan <- plan_from_profile(prof, reg, input$mesh, sponsors)
      grp <- group_ncts(reg, input$mesh)
      list(ranked = retrieve_candidates(reg, plan, Inf, prof, exclude = self)$cand, own = any(self %in% grp), as_of = reg$as_of,
           tr = reg$trials[reg$trials$nct %in% setdiff(grp, self), ])
    })
  })
  era_preview <- reactive({
    g <- group_rank(); req(input$n_cand)
    sy <- resolve_start_years(input$era %||% c(PRECEDENT$start_year_from, NA), g$as_of)
    cand <- head(g$ranked[in_start_years(g$ranked$start_date, sy), ], input$n_cand)
    list(as_of = g$as_of, sy = sy, rc = list(cand = cand), tr = g$tr, own = g$own, cnt = start_year_counts(g$tr, cand$nct))
  })
  output$match_funnel <- renderUI({
    g <- group_reg()
    if (is.character(g)) return(div(class = "alert alert-warning", g, " ", actionLink("search_again", "Search again")))
    e <- era_preview(); cnt <- e$cnt
    div(class = "funnel",
      fstat(nrow(e$tr), paste0("trials in the condition group", if (e$own) ", your plan's own record left out")), farrow,
      fstat(sum(cnt$scorable), "with a closed four-year window and a known status"), farrow,
      fstat(sum(cnt$scorable[cnt$year >= e$sy[["from"]] & cnt$year <= e$sy[["to"]]]), paste("started", start_years_label(e$sy))), farrow,
      fstat(nrow(e$rc$cand), "ranked closest to your plan, for the matcher to read", hl = TRUE))
  })
  # A finished dossier keeps the trials it was built from, whatever the controls show now.
  output$match_note <- renderUI({
    st <- rv$state; if (is.null(st)) return(NULL)
    pick <- era_preview()$rc$cand$nct
    if (setequal(pick, st$cand$nct)) return(NULL)
    div(class = "src-note", sprintf("The open dossier was built from another selection of %d trials, which shares %d with the %d chosen here. Build the dossier again to use the selection on this page.",
                                    nrow(st$cand), length(intersect(pick, st$cand$nct)), length(pick)))
  })
  output$era_ui <- renderUI({
    e <- era_preview(); cnt <- e$cnt; sy <- e$sy; latest <- latest_start_year(e$as_of)
    share <- function(k) { n <- sum(cnt$scorable[k] - cnt$missing[k]); f <- sum(cnt$failed[k]); if (n) sprintf("%.1f%% failed to recruit (%d of %d)", 100 * f / n, f, n) }
    s_in <- share(cnt$year >= sy[["from"]] & cnt$year <= sy[["to"]]); s_before <- share(cnt$year < sy[["from"]])
    rd <- as.integer(format(e$rc$cand$start_date, "%Y"))
    tagList(
      div(class = "era-legend",
        span(tags$i(style = "background:#1d5f9e"), "for the matcher to read"), span(tags$i(style = "background:#a9cdec"), "in the era, not selected"),
        span(tags$i(style = "background:#d5dbe2"), "outside the era"),
        span(tags$i(style = "background:#fff;border:1px dashed #9aa6b2"), sprintf("started after %d: still inside the four-year window", latest))),
      era_chart_svg(cnt, sy, latest),
      p(class = "small muted mb-1",
        if (is.null(s_in)) "No trial of the group that started in these years has a known outcome."
        else sprintf("Among the group's trials with a known outcome, %s of those that started %s%s.", s_in, start_years_label(sy),
                     if (is.null(s_before)) "" else sprintf(", and %s of those that started before %d", s_before, sy[["from"]])),
        "Across the registry the share is near 3% for trials that started up to 2004 and near 10% from 2008 on, so older records would pull the rates down; the default era starts in 2008."),
      p(class = "small muted", if (length(rd)) sprintf("The trials for the matcher started %d to %d, median %d.", min(rd), max(rd), as.integer(stats::median(rd))),
        "The base rate the precedents are pooled toward uses the same years. Hover over a bar for its counts."))
  })

  output$call_estimate <- renderText({
    req(input$n_cand, input$n_reads)
    if (PRECEDENT$llm_mode != "live") return("No model calls in this mode.")
    sprintf("About %d matcher calls on %s and one labeller call per stopped candidate: roughly $%.2f at live prices, and a few minutes.",
            as.integer(input$n_cand * input$n_reads), model_name(rv$agents$matcher$model), dossier_cost_estimate(input$n_cand, input$n_reads, agents = rv$agents))
  })

  observeEvent(input$run, {
    req(rv$pr)
    if (!profile_done()) { showNotification("Confirm the three profile sections first.", type = "warning"); return() }
    if (!nzchar(input$mesh %||% "")) { showNotification("Choose a condition group first.", type = "warning"); return() }
    if (!questions_settled("match")) return()
    reg <- group_reg(); if (is.character(reg)) { showNotification(reg, type = "error", duration = 10); return() }
    prof <- rv$psnap
    before <- nrow(usage_rows())
    st <- tryCatch(withProgress(message = "Building the dossier", value = 0, {
      sp <- if (!is.null(rv$sp) && identical(rv$sp$name, input$pf_sponsor_name)) modifyList(rv$sp, list(matches = input$sp_names %||% character(0))) else NULL
      run_dossier(reg, prof, input$mesh, synopsis = rv$pr$source, n_candidates = input$n_cand, n_reads = input$n_reads, sponsor_pick = sp,
                  start_years = input$era %||% c(PRECEDENT$start_year_from, NA), exclude = plan_nct(),
                  agents = modifyList(rv$agents, c(rv$pr$agents, if (!is.null(sp)) rv$sp_agents)),   # the dossier names the models that did each step
                  progress = function(stage, v, d) setProgress(value = v, message = stage, detail = d))
    }), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
    req(st)
    st$profile_confirmations <- rv$pr$questions
    rv$state <- st; rv$adv <- NULL
    rv$cost <- run_cost(before)
    go_to("dossier")
    nq <- nrow(st$questions %||% data.frame())
    if (nq) showNotification(sprintf("%d question%s for you on the Questions tab.", nq, if (nq == 1) "" else "s"), type = "warning", duration = 8)
  })

  # ---- 4 dossier --------------------------------------------------------------------
  output$dossier_ui <- renderUI({
    st <- rv$state
    if (is.null(st)) return(card(card_body(p("Confirm the profile and build the dossier on the Match page, or open the example dossier from the plan page."))))
    ev <- st$evidence; o <- ev$overall; t <- st$result$trials
    tagList(
      if ((st$failed_calls %||% 0) > 0) div(class = "alert alert-danger", sprintf(
        "%d matcher call%s failed. Their attributes show as not read and count as adjacent (0.5) in the weights; build the dossier again to retry them.",
        st$failed_calls, if (st$failed_calls == 1) "" else "s")),
      div(class = "tier-card mb-3",
        div(class = "eyebrow", "Precedents"),
        div(class = "funnel",
          fstat(st$counts$group, "trials in the condition group"), farrow,
          fstat(st$counts$at_risk, if (is.null(st$meta$start_years)) "with a closed four-year window and a known status"
                else sprintf("started %s, with a closed four-year window and a known status", start_years_label(st$meta$start_years))), farrow,
          fstat(ev$n_read, "ranked highest and read by the matcher"), farrow,
          fstat(ev$n_close, "close precedents: same or adjacent on tumour and line", hl = TRUE)),
        if (ev$n_no_reason) p(class = "muted mb-0", sprintf("%d close precedent%s stopped with no usable reason and %s left out of the tier.", ev$n_no_reason,
                                                            if (ev$n_no_reason == 1) "" else "s", if (ev$n_no_reason == 1) "is" else "are")),
        div(class = "tier-row",
          div(div(class = "eyebrow", "Evidence tier"), div(class = "tier-value", TIER_WORDS[[o$tier]])),
          div(class = "tier-right",
            div(class = "tier-scale", lapply(names(TIER_WORDS), function(k) div(class = if (k == o$tier) "on", TIER_WORDS[[k]]))),
            p(class = "mb-0", paste0(TIER_TEXT[[o$tier]], if (o$tier == "too_few") ": read the precedents one by one." else "."),
              span(class = "muted", sprintf(" From the %d close precedent%s with a known outcome, each counted once.", ev$n_close, if (ev$n_close == 1) "" else "s")))))),
      layout_columns(col_widths = c(7, 5),
        card(card_header("How the close precedents ended"),
             card_body(outcome_pie(ev$breakdown, setNames(t$title, t$nct)), p(class = "muted small mt-3 mb-0", OUTCOME_NOTE))),
        card(card_header("Your plan as profiled"),
             card_body(tags$ul(class = "plan-list", lapply(c(POOL_FIELDS, "primary_endpoint", "statistical_assumptions", "enrollment", "accrual_months", "sites"),
               function(k) tags$li(strong(paste0(FIELD_LABELS_V3[[k]], ": ")), plan_value(st$profile, k))),
               tags$li(strong("Eligibility restrictions: "), { e <- profile_elig_categories(st$profile)
                 if (length(e)) paste(ELIG_LABELS[e], collapse = "; ") else span(class = "muted", "none listed") }))))),
      card(card_header("Precedents, ranked by weight (most similar first)"),
           card_body(
             div(class = "click-hint", HTML(ICONS$pointer), span(strong("Click any row"), " to open what Precedent read about that trial: the matcher's readings with their quotes, the stated reason for stopping, the registry details, and overrides.")),
             DT::DTOutput("trials_tbl"),
             p(class = "muted small mt-2 mb-0", "A blue mark before the NCT number: a close precedent, counted in the evidence tier. Levels come from the matcher; ? marks a judgment call and * a level you set.",
               WEIGHT_NOTE))),
      card(card_header("Overrides and downloads"),
           card_body(tableOutput("override_log"),
           div(downloadButton("download_report", "Report (HTML, printable)"),
               downloadButton("download_dossier", "Dossier table (CSV)"),
               downloadButton("download_dictionary", "Data dictionary (CSV)"),
               downloadButton("download_state", "All readings and numbers (JSON)")))),
      p(class = "muted", sprintf("Ranking: %s. Matcher %s (%s), %d read%s per candidate. Registry data of %s. Run time %.0f s; this run: %d API calls, about $%.3f.",
        gsub("_", " ", st$meta$ranking), model_name(st$meta$agents$matcher$model), paste(st$meta$agents$matcher$effort, "effort"), st$meta$n_reads, if (st$meta$n_reads == 1) "" else "s",
        substr(st$meta$registry_timestamp, 1, 10), st$seconds, rv$cost$calls %||% 0, rv$cost$cost %||% 0)))
  })

  trials_view <- reactive({
    t <- rv$state$result$trials
    g <- outcome_group_of(t)
    open_now <- !t$status %in% c("COMPLETED", "TERMINATED", "WITHDRAWN")
    data.frame(
      NCT = paste0('<span class="nw">', sprintf('<span class="close-mark%s"%s></span>', ifelse(t$close %in% TRUE, " on", ""),
                           ifelse(t$close %in% TRUE, ' title="Close precedent: counted in the evidence tier"', "")), nct_link(t$nct), "</span>"),
      Title = paste0(htmltools::htmlEscape(ifelse(nchar(t$title) > 90, paste0(substr(t$title, 1, 89), "\u2026"), t$title)),
                     ifelse(t$included, "", '<span class="excl-tag">excluded by you</span>')),
      Weight = weight_bar(t$weight),
      Outcome = outcome_cell(t, g),
      Tumour = level_boxes(t, "ind"), Line = level_boxes(t, "line"), Biomarker = level_boxes(t, "bio"),
      Purpose = purpose_label(t$purpose %||% rep(NA_character_, nrow(t))),
      Eligibility = .elig_words(t),
      Start = .na_word(t$start), Sponsor = .na_word(SPONSOR_TYPE_LABELS[t$sponsor_type]), Sites = .na_word(t$sites),
      Enrolled = ifelse(is.na(t$enrolled), ifelse(open_now, "not yet reported", "not available"), as.character(t$enrolled)),
      `Primary outcome` = primary_outcome_cell(t$primary_outcomes %||% rep(NA_character_, nrow(t))),
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$trials_tbl <- DT::renderDT({
    req(rv$state)
    # A click on a row (not on the NCT link) sends the trial's NCT number, read from the row itself,
    # so the pop-up opens the trial that was clicked whatever the sort order or page.
    v <- trials_view()
    # A table set to the full width (DataTables needs it with horizontal scrolling): without it,
    # on a wide screen the rows stop short of the card and drift from the header.
    cont <- tags$table(class = "display", style = "width:100%", tags$thead(tags$tr(lapply(names(v), tags$th))))
    DT::datatable(v, container = cont, escape = FALSE, selection = "none", rownames = FALSE,
                  callback = DT::JS("table.on('click', 'tbody tr', function(e){ if ($(e.target).closest('a').length) return;",
                                    "var m = $(this).find('td').first().text().match(/NCT[0-9]{8}/); if (!m) return;",
                                    "Shiny.setInputValue('trial_click', m[0], {priority: 'event'}); });"),
                  options = list(pageLength = 20, lengthMenu = c(10, 20, 50, 100), scrollX = TRUE, autoWidth = TRUE,
                                 order = list(list(2, "desc")), dom = "rt<'dt-foot'lip>",   # no search box; page controls below
                                 # columns: 0 NCT, 1 Title, 2 Weight, 3 Outcome, 4-6 levels, 7 Purpose, 8 Eligibility,
                                 # 9 Start, 10 Sponsor, 11 Sites, 12 Enrolled, 13 Primary outcome
                                 # Weight sorts highest first only: a click on its header restores the ranking instead of reversing it.
                                 columnDefs = list(list(type = "html-num", orderSequence = list("desc"), targets = 2), list(className = "nw", targets = c(0, 2, 4, 5, 6, 9)),
                                                   list(width = "230px", targets = 1), list(width = "190px", targets = 3),
                                                   list(width = "280px", targets = 8), list(width = "340px", targets = 13))))
  }, server = FALSE)   # sorted in the browser, where the Weight column sorts as a number; server-side sorting
                       # compared the cells' HTML as text and put 1.00 below 0.11

  # ---- trial pop-up: what Precedent read --------------------------------------------
  observeEvent(input$trial_click, {
    n <- as.character(input$trial_click)
    req(length(n) == 1, n %in% rv$state$result$trials$nct)
    rv$detail_nct <- n
    showModal(modalDialog(uiOutput("detail_body"), size = "xl", easyClose = TRUE, footer = modalButton("Close")))
  })

  output$detail_body <- renderUI({
    nct <- rv$detail_nct; st <- rv$state; req(nct, st)
    all_t <- st$result$trials; t <- all_t[all_t$nct == nct, ]; req(nrow(t) == 1)
    g <- outcome_group_of(t)
    rd <- st$readings[st$readings$nct == nct, ]; rd <- rd[order(rd$attr, rd$read), ]
    lab <- if (!is.null(st$labels)) st$labels[st$labels$nct == nct, ] else NULL
    n_reads <- st$meta$n_reads %||% 1
    reading_row <- function(a) {
      ra <- rd[rd$attr == a, ]
      if (a == "elig") return(tags$tr(tags$td(strong(ATTR_WORDS[[a]])),
        tags$td(class = "small", .elig_words(t)), tags$td(HTML(sprintf('<span class="lv lv-notread" style="border-style:solid">distance %.2f</span>', t$d_elig))),
        tags$td(class = "small muted", "Code compares the trial's restriction categories with the plan's: 0 when they match, 1 when none do.")))
      used <- level_word(if (isTRUE(t[[paste0("read_", a)]])) t[[paste0("d_", a)]] else NA)
      user <- grepl(a, t$user_rated %||% "", fixed = TRUE)
      k <- which(ra$level %in% used)[1]; if (is.na(k)) k <- 1
      q <- if (nrow(ra)) ra$quote[k] else NA
      tags$tr(
        tags$td(strong(ATTR_WORDS[[a]])),
        tags$td(HTML(read_badges(ra$level))),
        tags$td(HTML(level_boxes(t, a)), div(class = "small muted", if (user) "set by you" else if (n_reads > 1) sprintf("middle of the %d reads", n_reads) else "one read"),
                if (any(ra$settled %in% "judgment_call")) div(class = "small jc", "judgment call")),
        tags$td(class = "small", if (nrow(ra)) ra$reason[k],
                if (!is.na(q) && nzchar(q)) div(class = "quote", sprintf("\u201c%s\u201d", substr(q, 1, 220)),
                  span(class = if (isTRUE(ra$quote_ok[k])) "text-success" else "text-danger", if (isTRUE(ra$quote_ok[k])) " \u2713 found in the record" else if (is.na(ra$quote_ok[k])) "" else " \u2717 not found")),
                if (nrow(ra) && nzchar(ra$question[k] %||% "")) div(class = "jc", paste("Question:", ra$question[k]))))
    }
    rr <- dossier_reference_rows(t)
    tagList(
      div(class = "dt-head",
        h4(HTML(sprintf("%s: %s", nct_link(nct), htmltools::htmlEscape(t$title)))),
        div(class = "dt-meta",
          HTML(sprintf('<span class="nw"><span class="ou-dot" style="background:%s"></span>%s</span>', OUTCOME_COLOURS[[g$family]], OUTCOME_FAMILY_WORDS[[g$family]])),
          span(class = "nw", "Weight ", HTML(weight_bar(c(t$weight, max(all_t$weight, na.rm = TRUE)))[1])),
          if (t$close %in% TRUE) span(class = "pill-close", "Close precedent: counted in the evidence tier"),
          if (!t$included) span(class = "excl-tag", "excluded by you"))),
      layout_columns(col_widths = c(4, 8),
        tagList(
          div(class = "reason-box",
            div(class = "eyebrow", "How the trial ended"),
            p(class = "mb-1", strong(paste0(OUTCOME_FAMILY_WORDS[[g$family]], if (!g$family %in% c("done", "open")) ": " else "")),
              if (!g$family %in% c("done", "open")) reason_label(t, g)),
            if (!is.na(t$why_stopped) && nzchar(t$why_stopped)) p(class = "mb-1", em(sprintf("\u201c%s\u201d", t$why_stopped)))
            else if (g$family %in% c("done", "open")) p(class = "small muted mb-1", "No stop reason: the trial did not stop.")
            else p(class = "small muted mb-1", "No reason stated in the registry."),
            if (!is.na(t$label_source)) p(class = "small muted mb-0", sprintf("Label from the %s%s.", t$label_source,
              if (!is.null(lab) && nrow(lab) && nzchar(.s(lab$rule_flags[1]))) sprintf("; the rule check flagged rule %s", gsub(";", ", ", lab$rule_flags[1])) else ""))),
          div(class = "ov-box",
            h6("Override"),
            selectInput("ov_attr", "Attribute", setNames(c("ind", "line", "bio"), ATTR_WORDS[c("ind", "line", "bio")]), width = "100%"),
            selectInput("ov_level", "Level", c("same", "adjacent", "different"), width = "100%"),
            textInput("ov_reason", "Reason (logged)", width = "100%"),
            div(actionButton("ov_apply", "Set level", class = "btn-primary btn-sm"), " ",
                actionButton("ov_exclude", if (t$included) "Exclude this trial" else "Include this trial again", class = "btn-outline-secondary btn-sm")),
            p(class = "small muted mt-2 mb-0", "Every override reruns the pooling, and the advisor if you asked it, and is logged."))),
        tagList(
          h6("Read by the matcher, which never saw the outcome"),
          tags$table(class = "table table-sm rd-table",
            tags$thead(tags$tr(tags$th("Attribute"), tags$th(if (n_reads > 1) sprintf("%d reads", n_reads) else "Read"), tags$th("Level used"), tags$th("Reason and passage quoted from the trial's record"))),
            tags$tbody(lapply(c("ind", "line", "bio", "elig"), reading_row))),
          p(class = "small muted", "S, A and D mark reads of same, adjacent and different. Code checked each quoted passage word for word against the record."))),
      h6(class = "mt-2", "Registry details"),
      div(class = "reg-grid", lapply(seq_len(nrow(rr)), function(k) div(class = "reg-item",
        div(class = "reg-l", rr$label[k], if (rr$role[k] != "reference") span(class = "reg-role", rr$role[k])),
        div(class = if (rr$value[k] == "not available") "reg-v muted" else "reg-v", substr(rr$value[k], 1, 300))))),
      p(class = "small muted mt-2 mb-0", "A tag after a field names its role in the model; the other fields are for reference only."))
  })
  # The advisor run behind the button and behind every change to the dossier. Code decides
  # whether a call is made (run_dossier_advisor): none when no contrast is at least indicative
  # and in favour of a change, none when the contrasts it reads are unchanged since its last run.
  # Every run is logged in the dossier, and the log is the advisor's memory of the session.
  advise <- function(st, trigger, progress, prev = rv$adv) {
    before <- nrow(usage_rows())
    a <- tryCatch(withProgress(message = progress, value = 0.5, run_dossier_advisor(st, prev = prev, agents = rv$agents)),
                  error = function(e) { showNotification(paste("The advisor could not be run:", conditionMessage(e)), type = "error", duration = 15); NULL })
    if (is.null(a)) return(NULL)
    k <- run_cost(before); a$cost <- k$cost
    rv$adv <- a
    rv$adv_cost <- list(calls = (rv$adv_cost$calls %||% 0) + k$calls, cost = (rv$adv_cost$cost %||% 0) + k$cost)
    if (a$status == "called") st$meta$agents$advisor <- rv$agents$advisor
    rv$state <- log_advisor_run(st, a, trigger)
    a
  }
  adv_note <- function(a) if (a$status == "called") sprintf(ADV_NOTE[["called"]], a$cost) else ADV_NOTE[[a$status]]
  ADV_NOTE <- c(called = "the advisor reread it (one call, about $%.3f)",
                kept = "the contrasts the advisor reads did not change, so its advice stands (no call)",
                not_called = "no contrast is now at least indicative and in favour of a change, so the advisor was not called and its earlier suggestions were withdrawn")
  # A change to the dossier (override, exclusion, answer) reruns the pooling and, once the
  # advisor has been asked, the advisor too (user decision 2026-12-20).
  set_state <- function(st, what) {
    rv$state <- st
    if (is.null(rv$adv)) { showNotification(paste0(what, "; the dossier and the evidence tier were recomputed."), type = "message"); return(invisible()) }
    a <- advise(st, paste("after the user's change:", what), "Advisor checking the updated dossier")
    if (is.null(a)) { rv$adv <- NULL; return(invisible()) }
    showNotification(paste0(what, "; the dossier and the evidence tier were recomputed, and ", adv_note(a), "."),
                     type = "message", duration = 10)
  }
  observeEvent(input$ov_apply, { nct <- rv$detail_nct; req(nct)
    set_state(dossier_override(rv$state, nct, "level", input$ov_attr, input$ov_level, input$ov_reason),
              sprintf("%s set to %s for %s", ATTR_WORDS[[input$ov_attr]], input$ov_level, nct)) })
  observeEvent(input$ov_exclude, { nct <- rv$detail_nct; req(nct)
    inc <- rv$state$result$trials$included[rv$state$result$trials$nct == nct]
    set_state(dossier_override(rv$state, nct, if (inc) "exclude" else "include", reason = input$ov_reason),
              sprintf("%s %s", nct, if (inc) "excluded" else "included again")) })
  output$override_log <- renderTable({
    lg <- rv$state$overrides$log
    if (is.null(lg)) data.frame(Note = "No overrides yet. Every override reruns the pooling and the advisor, and is logged here.") else lg
  })
  output$download_report <- downloadHandler(
    filename = function() sprintf("precedent_dossier_%s.html", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) writeLines(dossier_report_html(rv$state, rv$adv), file, useBytes = TRUE))
  output$download_dossier <- downloadHandler(
    filename = function() sprintf("precedent_dossier_%s.csv", format(Sys.time(), "%Y%m%d_%H%M")),
    content = function(file) utils::write.csv(rv$state$result$trials, file, row.names = FALSE))
  output$download_dictionary <- downloadHandler(filename = function() "precedent_data_dictionary.csv",
    content = function(file) utils::write.csv(DOSSIER_FIELDS, file, row.names = FALSE))
  output$download_state <- downloadHandler(
    filename = function() sprintf("precedent_dossier_%s.json", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) writeLines(export_dossier(rv$state), file, useBytes = TRUE))

  # ---- 5 questions for the user --------------------------------------------------------
  output$q_tab <- renderText({
    n <- nrow(rv$state$questions %||% data.frame())
    if (n) sprintf("Questions (%d)", n) else "Questions"
  })
  output$questions_ui <- renderUI({
    st <- rv$state
    if (is.null(st)) return(card(card_body(p("Build a dossier first."))))
    q <- st$questions
    tagList(
      card(card_header("Questions the models could not settle"),
        card_body(if (is.null(q)) tagList(p("No open questions."), div(actionButton("to_whatif", "Continue to What-if", class = "btn-primary"))) else tagList(
          p(class = "muted", sprintf("At most %d questions, about the %d precedents shown first, most similar first. Your answer replaces the model's reading and is logged. A question left at Not yet stays open.",
                                     PRECEDENT$consult_cap, PRECEDENT$dossier_show)),
          lapply(seq_len(nrow(q)), function(i) {
            r <- q[i, ]; t <- st$result$trials[st$result$trials$nct == r$nct, ]
            div(class = "ask",
              h6(HTML(sprintf("%s %s: %s", nct_link(r$nct), htmltools::htmlEscape(substr(t$title, 1, 90)),
                              if (r$stage == "match") ATTR_WORDS[[r$attr]] else "stop reason"))),
              p(strong(r$question)),
              p(class = "reason", if (r$stage == "match") paste("Matcher:", r$context) else paste0("Stated reason: \u201c", r$context, "\u201d")),
              if (r$stage == "match")
                radioButtons(paste0("qa_", r$id), sprintf("Current level: %s", r$current), inline = TRUE,
                             choices = c("Not yet" = "skip", "Keep" = "keep", "same", "adjacent", "different"), selected = "skip")
              else selectInput(paste0("qa_", r$id), sprintf("Current label: %s", gsub("|", " / ", gsub("_", " ", r$current), fixed = TRUE)),
                               c("Not yet" = "skip", "Keep" = "keep", setNames(names(LABEL_ANSWERS), LABEL_ANSWERS)), selected = "skip", width = "100%"),
              textInput(paste0("qn_", r$id), "Note (optional, logged)", width = "100%"))
          }),
          actionButton("qa_save", "Save answers and continue to What-if", class = "btn-primary")))),
      card(card_header("Answers so far"),
           card_body(if (is.null(st$consult_log)) p(class = "muted", "None yet.") else tableOutput("consult_tbl"),
           if (!is.null(st$profile_confirmations) && nrow(st$profile_confirmations))
             p(class = "muted", sprintf("Profile items you confirmed before the run: %s.", paste(field_label(st$profile_confirmations$field), collapse = ", "))))))
  })
  observeEvent(input$qa_save, {
    st <- rv$state; q <- st$questions; req(q)
    n_ans <- 0
    for (i in seq_len(nrow(q))) {
      a <- input[[paste0("qa_", q$id[i])]] %||% "skip"
      if (identical(a, "skip")) next   # unanswered: stays open and is not logged
      st <- answer_question(st, q[i, ], a, input[[paste0("qn_", q$id[i])]] %||% "")
      n_ans <- n_ans + 1
    }
    if (!n_ans) { showNotification("Choose an answer, or Keep, for at least one question.", type = "warning"); return() }
    set_state(st, sprintf("%d answer%s saved", n_ans, if (n_ans == 1) "" else "s"))
    left <- NROW(rv$state$questions)
    if (left) showNotification(sprintf("%d question%s still open on the Questions tab.", left, if (left == 1) " is" else "s are"), duration = 8)
    go_to("whatif")
  })
  observeEvent(input$to_whatif, go_to("whatif"))
  output$consult_tbl <- renderTable(rv$state$consult_log[, c("stage", "nct", "attr", "before", "answer", "note")])

  # ---- 6 what-if ---------------------------------------------------------------------
  output$whatif_ui <- renderUI({
    st <- rv$state
    if (is.null(st)) return(card(card_body(p("Build a dossier first."))))
    ctr <- dossier_contrasts(st)
    shown <- if (is.null(ctr)) NULL else ctr[ctr$signal != "thin", , drop = FALSE]
    if (!is.null(shown)) shown <- shown[order(match(shown$signal, c("better", "same", "worse")), shown$diff_obs), , drop = FALSE]
    thin <- if (is.null(ctr)) NULL else ctr[ctr$signal == "thin", , drop = FALSE]
    n_ok <- NROW(advisable_contrasts(ctr))
    side <- function(r, n, lo, hi) tagList(sprintf("%s, %d trial%s", fmt_pct(r, 0), n, if (n == 1) "" else "s"),
                                           div(class = "muted", sprintf("95%% interval %s to %s", fmt_pct(lo, 0), fmt_pct(hi, 0))))
    tagList(
      card(card_header("Close precedents that share a feature of the plan against close precedents that differ (computed by code)"),
        card_body(
          if (is.null(ctr)) p("No changeable feature of the plan could be contrasted among these precedents.") else tagList(
            if (nrow(shown)) tags$table(class = "table table-sm small align-middle",
              tags$thead(tags$tr(tags$th("Change"), tags$th("Failure share as planned"), tags$th("Failure share with the change"),
                                 tags$th("Difference, change minus as planned"), tags$th("Tier"))),
              tags$tbody(lapply(seq_len(nrow(shown)), function(i) with(shown[i, ], tags$tr(class = paste0("ct-", signal),
                tags$td(change),
                tags$td(side(planned_rate, planned_n, planned_lo, planned_hi)),
                tags$td(side(changed_rate, changed_n, changed_lo, changed_hi)),
                tags$td(diff_pill(diff_obs, signal), div(class = "muted", sprintf("95%% interval %+.0f to %+.0f points", 100 * diff_lo, 100 * diff_hi))),
                tags$td(gsub("_", " ", tier))))))) else p("No contrast is at least indicative."),
            if (nrow(thin)) p(class = "small muted", strong("Too thin to read, so left out: "),
              paste0(paste0(sub("^Relax or drop the ", "", thin$change), " (", thin$planned_n, " as planned, ", thin$changed_n, " changed)", collapse = "; "), "."))),
        p(class = "muted", "Failure shares among close precedents, each counted once. A contrast is read when both sides are at least indicative (95% interval no wider than 50 points).",
          "Green rows, where the precedents that made the change failed to recruit less often, go to the advisor; red rows and rows with no difference do not.",
          "Trials that differ on one feature differ on others; these are associations, not effects of a change."))),
      card(card_header("Advisor", span(class = "muted small ms-2", "an LLM with its own skill and a memory of this session")),
        card_body(
          p(class = "small muted", "Code calls the advisor only for green contrasts, and tells it what it suggested earlier and what you changed since.",
            "After any change you make, code checks the contrasts again: it makes no call when none is green, or when the green ones are as before."),
          uiOutput("models_whatif_ui"),
          if (is.null(rv$adv)) {
            if (n_ok) actionButton("adv_run", sprintf("Ask the advisor about %d green contrast%s (one call on %s, about $%.2f)", n_ok, if (n_ok == 1) "" else "s",
                                                      model_name(rv$agents$advisor$model), call_cost("advisor", rv$agents)), class = "btn-primary")
            else div(class = "alert alert-light", "No contrast is at least indicative and in favour of a change, so the advisor is not called.",
                     "If you change an assumption on the Dossier or Questions screen and a contrast turns green, the button appears here.")
          } else if (n_ok && !identical(rv$agents$advisor$model, st$meta$agents$advisor$model))   # the advice was written by another model than the one now set
            div(class = "mb-2", actionButton("adv_run", sprintf("Ask again on %s (one call, about $%.2f)", model_name(rv$agents$advisor$model), call_cost("advisor", rv$agents)), class = "btn-outline-primary")),
          uiOutput("adv_out"))))
  })
  observeEvent(input$adv_run, {
    st <- rv$state; req(st)
    a <- advise(st, "asked by the user", "Advisor reading the dossier", prev = NULL)
    req(a)
    if (a$status != "called") showNotification(paste0(toupper(substr(adv_note(a), 1, 1)), substring(adv_note(a), 2), "."), type = "message", duration = 8)
  })
  output$adv_out <- renderUI({
    a <- rv$adv; req(a)
    a$status <- a$status %||% "called"   # advice saved before draft 3.3
    lg <- rv$state$advisor_log
    memory <- if (!is.null(lg) && nrow(lg)) tagList(h6(class = "mt-3", "Session memory (what the advisor is told on its next run)"),
      tags$ol(class = "small", lapply(seq_len(nrow(lg)), function(i) tags$li(
        sprintf("%s, %s: %s", substr(lg$time[i], 12, 16), lg$trigger[i],
                if (lg$status[i] == "called") sprintf("called, about $%.3f", lg$cost[i]) else ADVISOR_STATUS_WORDS[[lg$status[i]]])))),
      p(class = "small muted", sprintf("It also reads the overrides (%d so far) and the answers (%d so far) logged in this dossier.",
                                       NROW(rv$state$overrides$log), NROW(rv$state$consult_log))))
    cost <- p(class = "muted", sprintf("Advisor: %d API call%s, about $%.3f.", rv$adv_cost$calls %||% 0, if ((rv$adv_cost$calls %||% 0) == 1) "" else "s", rv$adv_cost$cost %||% 0))
    if (a$status == "not_called") return(tagList(
      div(class = "alert alert-light", "No contrast is now at least indicative and in favour of a change, so the advisor was not called and has no suggestion."),
      memory, cost))
    tb <- a$table; ck <- a$check
    if (!is.null(tb)) tb <- tb[tb$signal %in% "better", , drop = FALSE]   # never show a change the precedents do not favour
    tagList(
      if (a$status == "kept") p(class = "small muted", "The green contrasts are as at the advisor's last run, so its advice below stands; no call was made."),
      h6("Summary"), p(advisor_words(.s(a$out$summary))),
      if (nzchar(ck$summary_flags)) div(class = "alert alert-warning", paste("Code check of the summary:", ck$summary_flags)),
      h6("Suggestions"),
      if (is.null(tb) || !nrow(tb)) p("The advisor proposed no change; its summary says why.") else
        tags$table(class = "table table-sm small",
          tags$thead(tags$tr(tags$th(style = "width:22%", "Change"), tags$th("Precedents (code)"), tags$th("Rationale"), tags$th("Cost to weigh"),
                             tags$th("Guidance"), tags$th("Code checks"))),
          tags$tbody(lapply(seq_len(nrow(tb)), function(i) tags$tr(
            tags$td(div(class = "muted", field_words(tb$field[i])), tb$change[i], div(class = "muted mt-1", tb$support[i])),
            tags$td(class = "nw", div(diff_pill(tb$diff_obs[i], tb$signal[i])),
                    div(class = "mt-1", sprintf("%s with the change (%d trials)", fmt_pct(tb$changed_rate[i], 0), tb$changed_n[i])),
                    div(sprintf("%s as planned (%d trials)", fmt_pct(tb$planned_rate[i], 0), tb$planned_n[i])),
                    div(class = "muted", sprintf("95%% interval %+.0f to %+.0f points", 100 * tb$diff_lo[i], 100 * tb$diff_hi[i])),
                    if (nzchar(tb$precedents[i])) div(class = "muted", tb$precedents[i])),
            tags$td(tb$rationale[i]), tags$td(tb$cost[i]), tags$td(tb$guidance[i]),
            tags$td(class = if (tb$checks[i] == "passed") "text-success" else "text-danger", tb$checks[i]))))),
      if (length(a$out$context_notes)) tagList(h6("Context (fixed parts of the plan)"),
        tags$ul(lapply(a$out$context_notes, function(z) tags$li(strong(paste0(field_words(.s(z$field)), ": ")), advisor_words(.s(z$note)))))),
      if (nzchar(ck$context_flags)) div(class = "alert alert-warning", ck$context_flags),
      if (length(a$out$questions_for_team)) tagList(h6("Questions for the team"), tags$ul(lapply(a$out$questions_for_team, function(z) tags$li(advisor_words(.s(z)))))),
      memory, cost)
  })
}

shinyApp(ui, server)
