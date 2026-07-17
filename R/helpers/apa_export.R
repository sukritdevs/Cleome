
  opening <- paste0(
    "Psychological network analysis was employed to examine the structure of ",
    "associations among ", pvar, " variables (N = ", n, ")."
  )
  missing_sent <- if (!is.null(md)) {
    paste0("Missing data were handled using ", md$choice, ".",
           if (nchar(md$rationale %||% "") > 0) paste0(" ", md$rationale) else "")
  } else NULL

  para1 <- paste(Filter(Negate(is.null), list(opening, missing_sent, est_sent)), collapse = " ")
