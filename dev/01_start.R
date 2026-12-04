# Cleome — one-time setup for this golem-structured package.
#
# This project was retrofitted from an existing large Shiny app (v3), not
# started from golem::create_golem() — DESCRIPTION's Imports/Suggests were
# hand-migrated from v3's own DESCRIPTION (see repo root), not regenerated
# from scratch. Do not run usethis::use_description() or
# attachment::create_dependencies_file() blind here; either will miss
# packages only referenced inside character strings (e.g.
# requireNamespace("pcalg")) and may reformat the carefully-commented
# Suggests block. If you want attachment's help, run it in check mode only
# and hand-reconcile the diff against the existing DESCRIPTION.

golem::set_golem_options()
usethis::use_package_doc()

# Already set up (kept here as a record, not to be re-run):
#   usethis::use_testthat(edition = 3)   — tests/testthat/ already exists
#   git — deliberately NOT initialized in this project (user's choice)
