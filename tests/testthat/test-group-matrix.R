# Group comparison matrix (R/helpers_group_matrix.R, inst/extdata/group_matrix_template.html)

make_two_groups <- function(n1 = 300, n2 = 260, seed = 1) {
  set.seed(seed)
  sim <- function(n, g, link) { s <- rnorm(n); data.frame(Group = g, Stress = s, Anxiety = .6 * s + rnorm(n, sd = .8),
                                                           Sleep = link * s + rnorm(n, sd = .8), Support = rnorm(n)) }
  rbind(sim(n1, "A", -.6), sim(n2, "B", .4))
}

test_that("cor parts match stats::cor and cor.test", {
  d <- make_two_groups()[, c("Stress", "Anxiety", "Sleep")]
  p <- gm_cor_parts(d)
  expect_equal(p$r, unname(cor(d)))
  expect_equal(p$p[1, 2], cor.test(d$Stress, d$Anxiety)$p.value, tolerance = 1e-8)
  expect_true(all(is.na(diag(p$p))))
  expect_equal(p$n[1, 2], nrow(d))
})

test_that("group_matrix_data tests the difference with Fisher's z and flags the planted difference", {
  d <- make_two_groups()
  x <- group_matrix_data(d, c("Stress", "Anxiety", "Sleep", "Support"), "Group")
  expect_equal(x$groups, c("A", "B"))
  ra <- cor(d[d$Group == "A", 2:5])[3, 1]; rb <- cor(d[d$Group == "B", 2:5])[3, 1]
  z <- (atanh(ra) - atanh(rb)) / sqrt(1 / (300 - 3) + 1 / (260 - 3))
  expect_equal(x$pdiff[3, 1], 2 * pnorm(-abs(z)), tolerance = 1e-8)
  expect_lt(x$pdiff[3, 1], .001)           # Sleep x Stress differs by construction
  expect_gt(x$pdiff[4, 1], .01)            # Support x Stress does not
  expect_equal(x$pdiff, t(x$pdiff))
  expect_error(group_matrix_data(rbind(d, transform(d[1:10, ], Group = "C")), c("Stress", "Anxiety"), "Group"), "exactly two")
  x2 <- group_matrix_data(rbind(d, transform(d[1:50, ], Group = "C")), c("Stress", "Anxiety", "Sleep"), "Group", groups = c("A", "B"))
  expect_equal(x2$groups, c("A", "B"))
})

test_that("multiple-comparison adjustment only touches the lower triangle and keeps symmetry", {
  p <- matrix(c(NA, .01, .02, .01, NA, .03, .02, .03, NA), 3)
  adj <- group_matrix_adjust(p, "holm")
  expect_equal(adj, t(adj))
  expect_true(all(adj[lower.tri(adj)] >= p[lower.tri(p)]))
  expect_equal(group_matrix_adjust(p, "none"), p)
  expect_equal(sort(adj[lower.tri(adj)]), sort(p.adjust(p[lower.tri(p)], "holm")))
})

test_that("group_matrix_from_nct maps edge p-values onto the matrix and keeps the stated Holm note", {
  w1 <- matrix(c(0, .3, .1, .3, 0, .2, .1, .2, 0), 3, dimnames = list(c("a", "b", "c"), c("a", "b", "c")))
  w2 <- w1; w2[2, 1] <- w2[1, 2] <- .05
  nct <- list(einv.pvals = data.frame(Var1 = c("a", "a", "b"), Var2 = c("b", "c", "c"), `p-value` = c(.004, .6, .9), `Test statistic E` = c(.25, .01, .0), check.names = FALSE))
  x <- group_matrix_from_nct(w1, w2, nct, c("G1", "G2"))
  expect_equal(x$pdiff[2, 1], .004); expect_equal(x$pdiff[1, 2], .004); expect_equal(x$pdiff[3, 2], .9)
  expect_match(x$adjust_note, "Holm")
  expect_equal(x$a$r, unname(w1))
})

test_that("the page embeds valid JSON, a unique id, translated strings and survives awkward labels", {
  d <- make_two_groups()
  x <- group_matrix_data(d, c("Stress", "Anxiety", "Sleep"), "Group", labels = c("Stress </script><b>", "Anx & co", "Sleep \"x\""))
  h1 <- group_matrix_html(x, title = "A <title> & more"); h2 <- group_matrix_html(x)
  expect_false(grepl("__DATA__|__TITLE__|__ID__|__LANG__", h1))
  expect_false(grepl("</script><b>", h1, fixed = TRUE))             # escaped, cannot close the script
  expect_match(h1, "A &lt;title&gt; &amp; more", fixed = TRUE)
  id1 <- regmatches(h1, regexpr("gm-[a-z0-9]{8}", h1)); id2 <- regmatches(h2, regexpr("gm-[a-z0-9]{8}", h2))
  expect_false(identical(id1, id2))
  json <- sub("(?s).*var D = (\\{.*?\\});\\s*var UI.*", "\\1", h1, perl = TRUE)
  parsed <- jsonlite::fromJSON(gsub("<\\/", "</", json, fixed = TRUE), simplifyVector = FALSE)
  expect_equal(length(parsed$labels), 3); expect_equal(parsed$groups[[1]], "A")
  expect_equal(parsed$ui$difference, "Difference")
  es <- group_matrix_html(x, lang = "es")
  expect_match(es, "Diferencia", fixed = TRUE)
  f <- tempfile(fileext = ".html"); group_matrix_html(x, file = f)
  expect_true(file.exists(f)); expect_gt(file.size(f), 5000)
})

test_that("widget strings exist in both languages", {
  en <- group_matrix_ui_strings("en"); es <- group_matrix_ui_strings("es")
  expect_equal(names(en), names(es))
  expect_true(all(nzchar(unlist(en)))); expect_false(identical(en$difference, es$difference))
  expect_false(any(grepl("^gm_", unlist(en))))   # no raw keys leaked
})

test_that("the iframe tag carries the page and is sandboxed", {
  x <- group_matrix_data(make_two_groups(), c("Stress", "Anxiety", "Sleep"), "Group")
  tg <- group_matrix_iframe(group_matrix_html(x), 3)
  html <- as.character(tg)
  expect_match(html, "<iframe"); expect_match(html, "sandbox=\"allow-scripts\""); expect_match(html, "srcdoc=")
})
