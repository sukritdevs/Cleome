# UX helper functions — sourced by app.R before modules
# Evidence base: Nielsen (1994) usability heuristics; Wroblewski (2012) mobile UX;
# Lidwell et al. (2003) Universal Principles of Design; Norman (2013) Design of Everyday Things

# ── Stale Results Banner ──────────────────────────────────────────────────────
# Shows when a module's results were computed from a prior estimation run.
# Nielsen Heuristic #1: visibility of system status — users must always know
# whether displayed results reflect the current data state.
stale_banner <- function(module_label = "These results") {
  div(
    class = "alert alert-warning d-flex align-items-center gap-2 py-2 mb-3",
    bsicons::bs_icon("exclamation-triangle-fill", class = "flex-shrink-0"),
    div(
      tags$b("Results may be out of date. "),
      tags$span(class = "text-muted",
        paste0(module_label, " were computed from a previous network estimation. ",
               "Re-run to reflect the current network."))
    )
  )
}

# ── Skeleton Loading Card ─────────────────────────────────────────────────────
# Placeholder that occupies space while content is being computed.
# Empirical basis: Visnovsky et al. (2020) found skeleton screens reduce
# perceived wait time by ~15-20% vs blank space (see also Wroblewski, 2012).
skeleton_card <- function(lines = 4, height_px = 18) {
  div(
    class = "card border-0 bg-light mt-2 p-3",
    lapply(seq_len(lines), function(i) {
      w <- if (i == lines) "60%" else "100%"
      div(
        class = "skeleton-line mb-2",
        style = paste0("width:", w, "; height:", height_px, "px;")
      )
    })
  )
}

# ── Next Step Card ────────────────────────────────────────────────────────────
# After each step completes, prompt the user toward the next step.
# Norman (2013): affordances and signifiers — the next action must be obvious.
# Progressive disclosure (Lidwell et al., 2003) keeps the interface focused.
next_step_card <- function(next_label, next_tab, context = NULL) {
  div(
    class = "alert alert-success d-flex align-items-center justify-content-between mt-4 py-2 gap-3",
    div(
      class = "d-flex align-items-center gap-2",
      bsicons::bs_icon("arrow-right-circle-fill", class = "text-success flex-shrink-0"),
      div(
        tags$b("Recommended next: "), next_label,
        if (!is.null(context)) tags$span(class = "d-block text-muted small mt-1", context)
      )
    ),
    tags$button(
      class = "btn btn-sm btn-success text-white flex-shrink-0",
      style = "cursor:pointer;",
      type  = "button",
      onclick = sprintf(
        "Shiny.setInputValue('pn_navigate_to', '%s', {priority:'event'});",
        next_tab
      ),
      "Go there →"
    )
  )
}

# ── Copy-to-Clipboard Button ──────────────────────────────────────────────────
# Attaches a small clipboard icon button to any text value.
# Nielsen Heuristic #7: flexibility and efficiency of use — power users need
# direct copy access to statistics without manual text selection.
copy_button <- function(input_id, value_expr_str, label = "") {
  tags$button(
    class = "btn btn-xs btn-outline-secondary ms-1 copy-btn",
    `data-copy-source` = input_id,
    onclick = sprintf(
      "var v = document.getElementById('%s');
       var t = v ? (v.innerText || v.value || '') : '%s';
       navigator.clipboard.writeText(t.trim()).then(function(){
         var btn = event.currentTarget;
         btn.classList.add('btn-success');
         btn.classList.remove('btn-outline-secondary');
         setTimeout(function(){ btn.classList.remove('btn-success'); btn.classList.add('btn-outline-secondary'); }, 1200);
       });",
      input_id, value_expr_str
    ),
    bsicons::bs_icon("clipboard", size = "0.85em"),
    if (nchar(label) > 0) tags$span(class = "ms-1", label)
  )
}

# ── Tooltip Icon (inline, for slider labels) ──────────────────────────────────
# Replaces verbose inline text blocks with a hoverable ⓘ icon.
# Cognitive load theory (Sweller, 1988): extraneous information around controls
# competes with germane load; moving it to on-demand tooltips reduces interference.
tip_icon <- function(tooltip_text) {
  tags$span(
    class = "pn-tip ms-1",
    title = tooltip_text,
    `data-bs-toggle` = "tooltip",
    `data-bs-placement` = "right",
    bsicons::bs_icon("info-circle", size = "0.82em", class = "text-muted")
  )
}

# ── Slider with integrated tooltip label ─────────────────────────────────────
slider_tip <- function(inputId, label, tooltip, ...) {
  tagList(
    sliderInput(
      inputId,
      label = tagList(label, tip_icon(tooltip)),
      ...
    )
  )
}

# ── MGM unsigned-edge caveat ─────────────────────────────────────────────────
# For a Mixed Graphical Model, edges touching a categorical variable with >2
# levels have no defined sign (mgm returns magnitude only). Signed measures
# (Expected Influence, bridge Expected Influence) and the positive/negative
# edge colouring are therefore only partially meaningful for such networks.
# Returns an alert div when the current network is an MGM that actually
# contains such edges, otherwise NULL. `what` names the affected quantity for
# the sentence, e.g. "Expected Influence" or "Edge colours".
mgm_unsigned_note <- function(rv, what = "Signed measures") {
  if (!isTRUE((rv$network_method %||% "") == "mgm")) return(NULL)
  ec <- rv$mgm_edge_colors
  has_unsigned <- !is.null(ec) && any(tolower(as.character(ec)) %in% c("gray", "grey", "#bfbfbf", "darkgray"))
  if (!has_unsigned) return(NULL)
  div(
    class = "alert alert-info py-2 small mt-2",
    bsicons::bs_icon("info-circle"),
    sprintf(" This network contains edges involving a categorical variable, which have no defined sign in a mixed graphical model. %s that depend on edge sign treat those edges as positive magnitude only — interpret them with that in mind.", what)
  )
}

# ── Step progress strip (rendered in app.R server) ────────────────────────────
# Returns the HTML for one step pill in the progress strip.
step_pill <- function(number, label, is_done, tab_value) {
  dot_cls <- paste("step-dot", if (is_done) "done" else "pending")
  tags$a(
    href    = "#",
    class   = paste("step-pill d-inline-flex align-items-center gap-1 text-decoration-none me-1 mb-1",
                    if (is_done) "text-success" else "text-muted"),
    onclick = sprintf(
      "var el=document.querySelector('[data-value=\"%s\"]'); if(el){el.click();} else {var bs=document.querySelector('.dropdown-item[data-value=\"%s\"]'); if(bs) bs.click();} return false;",
      tab_value, tab_value
    ),
    div(class = dot_cls, number),
    tags$span(class = "step-label", label)
  )
}
