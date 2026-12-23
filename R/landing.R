# Workflow diagram of the landing page (2026-12-20), redrawn from the Stage 1 mockup for the
# current pipeline and laid out left to right. Boxes carry a title and who acts; hovering or
# clicking a box shows what the step does. HTML boxes on an SVG layer of arrows, so the
# explanations work without JavaScript.

WF_W <- 1180; WF_H <- 268; WF_NODE_W <- 124; WF_NODE_H <- 62
.wf_gap <- (WF_W - 8 * WF_NODE_W) / 7
.wf_x <- function(col) (col - 1) * (WF_NODE_W + .wf_gap)
WF_MAIN_Y <- 98; WF_UP_Y <- 52; WF_DOWN_Y <- 144; WF_LOW_Y <- 222

# col: column 1 to 8; y: centre of the box; kind: input, ai, you, code, stat, output.
WORKFLOW_NODES <- list(
  list(id = "in", col = 1, y = WF_MAIN_Y, kind = "input", title = "Input", sub = "synopsis or protocol",
       tip = "Upload a PDF or Word file, or type or paste the plan. Nothing is sent to a model until you choose Read the plan."),
  list(id = "prof", col = 2, y = WF_MAIN_Y, kind = "ai", title = "1 Profiler", sub = "AI agents",
       tip = "The profiler turns the plan into a profile and quotes the passage behind every entry. A second model, the verifier, checks the profile, and code checks every quote word for word."),
  list(id = "you1", col = 3, y = WF_MAIN_Y, kind = "you", title = "2 You", sub = "confirm or edit",
       tip = "Entries that are inferred, unquoted or flagged are put to you before anything is computed. You can edit any entry, and add or drop eligibility restrictions."),
  list(id = "ret", col = 4, y = WF_MAIN_Y, kind = "code", title = "3 Retrieve", sub = "code",
       tip = "On the Match page you set the condition group and the start years. The app searches ClinicalTrials.gov for the group's phase II cancer trials, and code ranks those whose four-year window has closed: tumour words first, then setting, line of therapy, biomarker selection and design."),
  list(id = "match", col = 5, y = WF_UP_Y, kind = "ai", title = "4a Matcher", sub = "AI agent",
       tip = "Rates each of the top-ranked trials as same, adjacent or different from your plan on tumour and setting, line of therapy and biomarker selection, with a quote from the trial's record. It never sees how a trial ended. A rating it cannot settle becomes a question for you."),
  list(id = "lab", col = 5, y = WF_DOWN_Y, kind = "ai", title = "4b Labeller", sub = "AI agent",
       tip = "Reads why each stopped trial stopped, and never sees your plan. A keyword rule and a rule check send doubtful texts to a stronger model."),
  list(id = "pool", col = 6, y = WF_MAIN_Y, kind = "stat", title = "5 Pooling", sub = "statistics",
       tip = "Code turns the ratings into similarity weights, counts the close precedents (same or adjacent on tumour and line), sets the evidence tier, and compares close precedents that made a different design choice."),
  list(id = "adv", col = 7, y = WF_MAIN_Y, kind = "ai", title = "6 Advisor", sub = "AI agent with memory",
       tip = "An LLM with its own skill and a memory of the session. Code calls it only when close precedents that made a change to the plan failed to recruit less often, and the comparison is at least indicative; with no such comparison there is no call. It turns a comparison into a change with steps. Code supplies the numbers beside each suggestion and looks up every value in its text."),
  list(id = "out", col = 8, y = WF_MAIN_Y, kind = "output", title = "Dossier", sub = "evidence and tier",
       tip = "The precedents with their design, outcome and stated reason, how the close precedents ended, the evidence tier and the checked suggestions. Downloadable as a printable report."),
  list(id = "you2", col = 8, y = WF_LOW_Y, kind = "you", title = "7 You", sub = "review and decide",
       tip = "Answer the questions the models could not settle, override a rating or exclude a trial. Every change is logged and reruns the pooling and the advisor."))

WORKFLOW_CSS <- "
.wfd{position:relative;width:1180px;height:268px;margin:0 auto;text-align:left}
.wfd svg{position:absolute;left:0;top:0;overflow:visible}
.wfd-node{position:absolute;width:124px;height:62px;border:1.6px solid;border-radius:10px;display:flex;flex-direction:column;align-items:center;justify-content:center;
  text-align:center;cursor:pointer;transition:box-shadow .15s,transform .15s;outline:0}
.wfd-node:hover,.wfd-node:focus{box-shadow:0 4px 14px rgba(16,36,58,.16);transform:translateY(-1px);z-index:5}
.wfd-node b{font-size:1rem;line-height:1.15}.wfd-node small{font-size:.74rem;color:#4a5a6b;line-height:1.2;margin-top:2px}
.wfd-input,.wfd-output{background:#fff;border:2.6px solid #10243a}
.wfd-ai{background:#f0f7fd;border-color:#75adda}.wfd-code{background:#f6f8fa;border-color:#9eaab6}
.wfd-stat{background:#fef1f6;border-color:#e583a4}.wfd-you{background:#fff8ec;border-color:#d5ad6b}
.wfd-tip{display:none;position:absolute;top:calc(100% + 10px);left:50%;transform:translateX(-50%);width:260px;background:#fff;border:1px solid #dbe6ef;
  border-radius:10px;box-shadow:0 8px 24px rgba(16,36,58,.16);padding:10px 12px;font-size:.82rem;line-height:1.45;color:#10243a;text-align:left;z-index:20;cursor:default}
.wfd-tip b{display:block;font-size:.85rem;margin-bottom:3px}
.wfd-node.edge-r .wfd-tip{left:auto;right:0;transform:none}.wfd-node.edge-l .wfd-tip{left:0;transform:none}
.wfd-node.tip-up .wfd-tip{top:auto;bottom:calc(100% + 10px)}
.wfd-node:hover .wfd-tip,.wfd-node:focus .wfd-tip{display:block}
.wfd-label{position:absolute;font-size:.74rem;color:#4a5a6b;text-align:center;line-height:1.3}
.wfd-hint{font-size:.82rem;color:#5b6876;margin:4px 0 0}
@media (max-width:1240px){.wfd{zoom:.82}}@media (max-width:1000px){.wfd{zoom:.66}}
"

workflow_diagram <- function() {
  w <- WF_NODE_W; h <- WF_NODE_H; x <- .wf_x; g <- .wf_gap
  nd <- setNames(WORKFLOW_NODES, vapply(WORKFLOW_NODES, `[[`, "", "id"))
  L <- function(n) x(nd[[n]]$col); R <- function(n) x(nd[[n]]$col) + w; Y <- function(n) nd[[n]]$y
  arrow <- function(pts, dashed = FALSE) sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="1.8"%s marker-end="url(#wfd-head%s)"/>',
    paste(sprintf("%.1f,%.1f", pts[, 1], pts[, 2]), collapse = " "), if (dashed) "#8d9cae" else "#1d76c2",
    if (dashed) ' stroke-dasharray="6 5"' else "", if (dashed) "-d" else "")
  P <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
  mid45 <- R("ret") + g / 2; mid56 <- R("match") + g / 2; xo <- L("out") + w / 2; xp <- L("pool") + w / 2
  lines <- c(
    arrow(P(R("in"), Y("in"), L("prof") - 2, Y("prof"))),
    arrow(P(R("prof"), Y("prof"), L("you1") - 2, Y("you1"))),
    arrow(P(R("you1"), Y("you1"), L("ret") - 2, Y("ret"))),
    arrow(P(R("ret"), Y("ret"), mid45, Y("ret"), mid45, Y("match"), L("match") - 2, Y("match"))),
    arrow(P(mid45, Y("ret"), mid45, Y("lab"), L("lab") - 2, Y("lab"))),
    arrow(P(R("match"), Y("match"), mid56, Y("match"), mid56, Y("pool"), L("pool") - 2, Y("pool"))),
    arrow(P(R("lab"), Y("lab"), mid56, Y("lab"), mid56, Y("pool") + 0.1, L("pool") - 2, Y("pool"))),
    arrow(P(R("pool"), Y("pool"), L("adv") - 2, Y("adv"))),
    arrow(P(R("adv"), Y("adv"), L("out") - 2, Y("out"))),
    arrow(P(xo, Y("out") + h / 2, xo, Y("you2") - h / 2 - 2)),
    arrow(P(L("you2"), Y("you2"), xp, Y("you2"), xp, Y("pool") + h / 2 + 2), dashed = TRUE))
  defs <- paste0('<defs>',
    '<marker id="wfd-head" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#1d76c2"/></marker>',
    '<marker id="wfd-head-d" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#8d9cae"/></marker></defs>')
  svg <- sprintf('<svg width="%d" height="%d" aria-hidden="true">%s%s</svg>', WF_W, WF_H, defs, paste(lines, collapse = ""))
  nodes <- lapply(WORKFLOW_NODES, function(n) {
    cls <- paste0("wfd-node wfd-", n$kind, if (n$col == 1) " edge-l" else if (n$col >= 7) " edge-r" else "", if (n$y == WF_LOW_Y) " tip-up" else "")
    htmltools::tags$div(class = cls, tabindex = "0", role = "button", `aria-label` = paste0(n$title, ": ", n$tip),
      style = sprintf("left:%.1fpx;top:%.1fpx", x(n$col), n$y - h / 2),
      htmltools::tags$b(n$title), htmltools::tags$small(n$sub),
      htmltools::tags$div(class = "wfd-tip", htmltools::tags$b(paste0(n$title, ": ", n$sub)), n$tip))
  })
  loop_lab <- htmltools::tags$div(class = "wfd-label", style = sprintf("left:%.1fpx;top:%.1fpx;width:%.1fpx", xp + 8, WF_LOW_Y + 5, L("you2") - xp - 16),
                                  "your answers and overrides rerun the pooling and the advisor")
  htmltools::tags$div(class = "wfd", htmltools::HTML(svg), nodes, loop_lab)
}
