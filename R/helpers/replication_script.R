
  add("# Cleome: R replication script\n",
      "# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n",
      "# Dataset: ", rv$data_name %||% "(unnamed)", "  |  Method: ", method %||% "no network estimated yet",
      "  |  N = ", p$n %||% "?", ", p = ", p$p %||% "?", "\n",
      "# Only the analyses run in the app session are included, with the settings that were used.\n",
      "# Every value below (including plot settings) is taken from the session; edit as needed.\n\n")
