
# Full analysis report (HTML; the PDF export renders this same HTML).
#
# Publication-oriented: numbered APA-style tables, embedded figures, the
# structured Methods draft, interpretation notes with hyperlinked citations, the
# decision trail, software versions and a reference list. Sections appear only
# when requested AND available. The function returns a character vector of HTML
# lines (first "<!DOCTYPE html><html><head>", last "</body></html>").

REPORT_SECTION_CHOICES <- c(
  "Methods (structured draft)"       = "methods",
  "Network summary and figure"       = "summary",
  "Strongest edges"                  = "edges",
  "Centrality"                       = "centrality",
  "Accuracy and stability"           = "stability",
  "Communities"                      = "communities",
  "Bridge centrality"                = "bridge",
  "Predictability"                   = "predictability",
  "Directed acyclic graph (DAG)"     = "dag",
  "Analysis decisions (decision log)" = "decisions"
)
