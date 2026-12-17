test_that("normal plotting works without errors", {
  tmp <- tempfile()
  png(tmp)

  f1 <- euler(c("A" = 10, "B" = 5, "A&B" = 2))

  expect_silent(plot(
    f1,
    fills = list(fill = c("black", "blue"), alpha = 0.3),
    labels = list(font = 4)
  ))

  expect_silent(plot(f1))
  expect_silent(plot(f1, legend = TRUE, quantities = TRUE))
  expect_silent(plot(f1, legend = FALSE, quantities = TRUE))
  expect_silent(plot(f1, legend = TRUE, labels = FALSE))
  expect_silent(plot(f1, labels = c("asdf", "qwer")))
  expect_silent(plot(f1, labels = str2expression(c("A", "B"))))
  expect_silent(plot(f1, labels = list(labels = str2expression(c("A", "B")))))
  expect_silent(plot(f1, main = "Hello"))
  expect_silent(plot(f1, expression = "phi[1]"))
  expect_silent(plot(f1, edges = c("white", "blue")))
  expect_silent(plot(f1, bg = "grey95"))
  expect_silent(plot(f1, bg = list(fill = "grey95", alpha = 0.8)))
  expect_silent(plot(f1, quantities = list(type = "percent")))
  expect_silent(plot(f1, quantities = list(type = "counts")))
  expect_silent(plot(f1, quantities = list(type = c("percent", "counts"))))
  expect_silent(plot(f1, quantities = list(type = c("counts", "percent"))))
  expect_silent(plot(
    f1,
    quantities = list(labels = c(A = "foo", B = "bar", "A&B" = "baz"))
  ))
  expect_silent(plot(
    f1,
    quantities = c(A = "foo", "A&B" = "baz")
  ))

  expect_error(plot(f1, quantities = list(type = c("asdf"))))
  expect_error(plot(
    f1,
    quantities = list(labels = c("foo", A = "bar"))
  ))
  expect_error(plot(
    f1,
    quantities = c("foo", A = "bar")
  ))
  p_named_fill <- plot(
    f1,
    fills = c(A = "black"),
    labels = FALSE,
    quantities = FALSE,
    edges = FALSE,
    legend = FALSE
  )
  fill_children <- p_named_fill$children$canvas.grob$children$diagram.grob.1$children
  fill_cols <- vapply(
    fill_children,
    function(g) {
      if (inherits(g, "gTree")) g$children[[1]]$gp$fill else g$gp$fill
    },
    character(1)
  )
  expect_equal(unname(fill_cols[1]), "black")
  expect_false(all(fill_cols == "black"))

  p_named_pattern <- plot(
    f1,
    fills = TRUE,
    patterns = c(A = "stripes"),
    labels = FALSE,
    quantities = FALSE,
    edges = FALSE,
    legend = FALSE
  )
  pattern_children <- p_named_pattern$children$canvas.grob$children$diagram.grob.1$children
  pattern_count <- sum(vapply(
    pattern_children,
    function(g) {
      inherits(g, "gTree") && length(g$children) > 1L
    },
    logical(1)
  ))
  expect_equal(pattern_count, 1L)

  p_named_pattern_union <- plot(
    f1,
    fills = TRUE,
    patterns = list(type = c(A = "stripes"), mode = "union"),
    labels = FALSE,
    quantities = FALSE,
    edges = FALSE,
    legend = FALSE
  )
  pattern_children_union <- p_named_pattern_union$children$canvas.grob$children$diagram.grob.1$children
  pattern_count_union <- sum(vapply(
    pattern_children_union,
    function(g) {
      inherits(g, "gTree") && length(g$children) > 1L
    },
    logical(1)
  ))
  expect_equal(pattern_count_union, 0L)

  expect_error(plot(
    f1,
    fills = list(fill = c("red", "blue", "green", "black"))
  ))
  bad_named_fills <- c("black", "blue")
  names(bad_named_fills) <- c("A", "")
  expect_error(plot(f1, fills = bad_named_fills))
  expect_error(plot(f1, fills = list(fill = c(A = "black"), mode = "asdf")))
  bad_named_patterns <- c("stripes", NA_character_)
  names(bad_named_patterns) <- c("A", "")
  expect_error(plot(f1, patterns = bad_named_patterns))
  expect_error(plot(
    f1,
    patterns = list(type = c(A = "stripes"), mode = "asdf")
  ))
  expect_error(plot(
    f1,
    patterns = list(type = c("stripes", NA, "stripes", NA))
  ))

  grid <- expand.grid(
    labels = c(TRUE, FALSE),
    quantities = c(TRUE, FALSE),
    legend = c(TRUE, FALSE),
    fills = c(TRUE, FALSE),
    edges = c(TRUE, FALSE)
  )

  for (i in seq_len(nrow(grid))) {
    expect_silent(plot(
      f1,
      labels = grid$labels[!!i],
      quantities = grid$quantities[!!i],
      legend = grid$legend[!!i],
      fills = grid$fills[!!i],
      edges = grid$edges[!!i]
    ))
  }

  dat <- data.frame(
    Liberal = sample(c(TRUE, FALSE), size = 100, replace = TRUE),
    Conservative = sample(c(TRUE, TRUE, FALSE), size = 100, replace = TRUE),
    Gender = sample(c("Men", "Women"), size = 100, replace = TRUE),
    Nation = sample(c("Sweden", "Denmark"), size = 100, replace = TRUE)
  )

  f2 <- euler(dat[, 1:3], by = list(Gender))
  f3 <- euler(dat, by = list(Gender, Nation))

  expect_silent(plot(
    f2,
    edges = list(fill = "transparent", lty = c(1, 2), lwd = c(1, 2))
  ))

  grid <- expand.grid(
    side = c(NA, "right", "left", "top", "bottom"),
    main = c("Title", FALSE),
    stringsAsFactors = FALSE
  )

  for (i in seq_len(nrow(grid))) {
    if (is.na(grid$side[i])) {
      legend <- FALSE
    } else {
      legend <- list(side = grid$side[i])
    }

    expect_silent(plot(f1, legend = legend, main = grid$main[!!i]))
    expect_silent(plot(f2, legend = legend, main = grid$main[!!i]))
    expect_silent(plot(f3, legend = legend, main = grid$main[!!i]))
  }

  f4 <- euler(c(A = 1))
  expect_silent(plot(f4))

  dev.off()
  unlink(tmp)
})

test_that("plotting zero-fits works", {
  tmp <- tempfile()
  png(tmp)

  s <- c(a = 0, b = 0)
  expect_is(plot(euler(s)), "gTree")
  dev.off()
  unlink(tmp)
})

test_that("exterior label placement strategies work", {
  tmp <- tempfile()
  png(tmp)

  # The tiny intersection forces its quantity label outside the region.
  f <- euler(c(A = 50, B = 40, "A&B" = 0.1))

  for (placement in c("straight", "elbow", "interior")) {
    expect_silent(plot(
      f,
      quantities = TRUE,
      labels = list(placement = !!placement)
    ))
  }

  for (placement in c("raycast", "force_directed", "matched")) {
    expect_warning(
      plot(f, quantities = TRUE, labels = list(placement = !!placement)),
      'Use "straight" instead',
      fixed = TRUE
    )
  }

  quantity_labels <- list(
    labels = c("A&B" = paste(rep("overlap", 15), collapse = " "))
  )
  for (placement in c("straight", "interior")) {
    print(plot(
      f,
      quantities = quantity_labels,
      labels = list(placement = placement)
    ))
    grid::grid.force()
    grobs <- grid::grid.ls(print = FALSE)$name
    expect_identical("tag.quantity.3" %in% grobs, placement == "straight")
  }

  expect_error(
    plot(f, quantities = TRUE, labels = list(placement = "asdf")),
    "Unknown placement strategy"
  )

  dev.off()
  unlink(tmp)
})

test_that("boundary leaders leave the attachment outline visible", {
  fit <- euler(c(A = 30, B = 24, "A&B" = 0.1), shape = "circle")
  pdf(NULL, width = 6, height = 4)
  on.exit(dev.off())
  draw_leader <- function(...) {
    diagram <- plot(fit, quantities = TRUE, ...)
    grid::grid.newpage()
    grid::grid.draw(diagram)
    grid::grid.force()
    grid::grid.get("tag.leader.3")
  }

  leader <- draw_leader(edges = list(lwd = 4))
  expect_equal(leader$gp$col, "#6b7280")
  expect_equal(leader$gp$lty, 1)
  expect_equal(leader$gp$alpha, 0.6)
  expect_equal(leader$gp$lwd, 2)
  expect_false(is.null(leader$vp))

  no_outline <- draw_leader(edges = FALSE)
  expect_null(no_outline$vp)
  expect_equal(no_outline$x, leader$x)
  expect_equal(no_outline$y, leader$y)

  interior <- draw_leader(labels = list(tether = "poi", leader = list(lty = 2)))
  expect_null(interior$vp)
  expect_false(identical(interior$y[1L], leader$y[1L]))
  expect_equal(interior$gp$lty, 2)
})

test_that("stripe fill patterns can be added", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(c(A = 10, B = 8, "A&B" = 3))
  expect_silent(plot(
    f,
    fills = list(
      fill = c("grey90", "grey90")
    ),
    patterns = list(type = "stripes", angle = 30)
  ))

  dev.off()
  unlink(tmp)
})

test_that("set-level pattern types propagate to intersections", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(c(A = 10, B = 8, "A&B" = 3))
  p <- plot(
    f,
    fills = list(fill = c("grey90", "grey90")),
    patterns = list(
      type = c("stripes", NA),
      angle = c(25, 0),
      col = "black",
      lwd = 1
    ),
    labels = FALSE,
    quantities = FALSE,
    edges = FALSE,
    legend = FALSE
  )

  g <- p$children$canvas.grob$children$diagram.grob.1$children
  expect_true(any(grepl("^set\\.pattern\\.grob\\.", names(g))))

  dev.off()
  unlink(tmp)
})

test_that("legacy fill pattern arguments still work with deprecation warning", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(c(A = 10, B = 8, "A&B" = 3))
  expect_warning(
    plot(
      f,
      fills = list(
        fill = c("grey90", "grey90"),
        pattern = "stripes",
        angle = 30,
        pattern_col = "black",
        pattern_lwd = 0.8
      )
    ),
    "deprecated"
  )

  dev.off()
  unlink(tmp)
})

test_that("legend keys support patterns", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(c(A = 10, B = 8, "A&B" = 3))
  expect_silent(
    p <- plot(
      f,
      fills = list(fill = c("grey90", "grey90")),
      patterns = list(type = "stripes", col = "black", lwd = 0.8),
      legend = TRUE,
      quantities = FALSE
    )
  )

  legend_grob <- p$children$legend.grob
  point_cells <- legend_grob$children[vapply(
    legend_grob$children,
    function(cell) {
      inherits(cell$children[[1]], "gTree")
    },
    logical(1)
  )]

  expect_true(length(point_cells) > 0)

  dev.off()
  unlink(tmp)
})

test_that("legend styles follow retained sets rather than intersections", {
  tmp <- tempfile()
  png(tmp)

  fit <- euler(c(A = 10, B = 0, C = 8, "A&C" = 3))
  expect_silent(
    p <- plot(
      fit,
      fills = list(
        fill = c("red", "blue", "green", "purple"),
        alpha = c(0.3, 0.4, 0.5, 0.6)
      ),
      patterns = list(
        type = c("none", "stripes", "stripes", "none"),
        col = c("black", "gray", "orange", "yellow"),
        alpha = c(0.4, 0.5, 0.6, 0.7)
      ),
      legend = TRUE
    )
  )

  cells <- p$children$legend.grob$children
  expect_length(cells, 4L)
  expect_equal(cells[[2L]]$children[[1L]]$label, "A")
  expect_equal(cells[[4L]]$children[[1L]]$label, "C")

  first_key <- cells[[1L]]$children[[1L]]$children
  second_key <- cells[[3L]]$children[[1L]]$children
  expect_length(first_key, 1L)
  expect_equal(first_key[[1L]]$gp$fill, "red")
  expect_equal(first_key[[1L]]$gp$alpha, 0.3)
  expect_length(second_key, 2L)
  expect_equal(second_key[[1L]]$gp$fill, "green")
  expect_equal(second_key[[1L]]$gp$alpha, 0.5)
  expect_equal(second_key[[2L]]$gp$fill, "orange")
  expect_equal(second_key[[2L]]$gp$alpha, 0.6)

  dev.off()
  unlink(tmp)
})

test_that("quantity formatters can be customized", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(c(A = 10, B = 8, "A&B" = 3), input = "disjoint")

  p <- plot(
    f,
    quantities = list(
      type = "percent",
      format = list(fun = round, digits = 1)
    )
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(unname(q[c("A", "B", "A&B")]), c("47.6 %", "38.1 %", "14.3 %"))

  p <- plot(
    f,
    quantities = list(
      type = "counts",
      format = list(fun = round, digits = -1)
    )
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(unname(q[c("A", "B", "A&B")]), c("10", "10", "0"))

  p <- plot(
    f,
    quantities = list(
      type = "percent",
      total = 100,
      format = list(fun = round, digits = 1)
    )
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(unname(q[c("A", "B", "A&B")]), c("10 %", "8 %", "3 %"))

  p <- plot(
    f,
    quantities = list(
      type = "fraction",
      total = 100,
      format = list(fun = round, digits = 2)
    )
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(unname(q[c("A", "B", "A&B")]), c("0.1", "0.08", "0.03"))

  p <- plot(
    f,
    quantities = list(
      type = c("counts", "fraction"),
      total = 100,
      format = list(fun = round, digits = 2)
    )
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(
    unname(q[c("A", "B", "A&B")]),
    c("10 (0.1)", "8 (0.08)", "3 (0.03)")
  )

  expect_error(plot(f, quantities = list(format = 1)))
  expect_error(plot(f, quantities = list(format = list(fun = 1))))
  expect_error(plot(f, quantities = list(total = 0)))

  dev.off()
  unlink(tmp)
})

test_that("quantities$template controls rendered text", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(c(A = 10, B = 8, "A&B" = 3), input = "disjoint")

  p <- plot(
    f,
    quantities = list(template = "{counts}\n{percent}")
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(
    unname(q[c("A", "B", "A&B")]),
    c("10\n48 %", "8\n38 %", "3\n14 %")
  )

  p <- plot(
    f,
    quantities = list(template = "n={counts} ({percent})")
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(
    unname(q[c("A", "B", "A&B")]),
    c("n=10 (48 %)", "n=8 (38 %)", "n=3 (14 %)")
  )

  # Template overrides type.
  p <- plot(
    f,
    quantities = list(type = "counts", template = "{percent}")
  )
  q <- p$data$centers$quantities
  names(q) <- rownames(p$data$centers)
  expect_equal(unname(q[c("A", "B", "A&B")]), c("48 %", "38 %", "14 %"))

  expect_error(
    plot(f, quantities = list(template = "{counts} ({foo})")),
    "Unknown placeholder"
  )
  expect_error(
    plot(f, quantities = list(template = c("{counts}", "{percent}"))),
    "single string"
  )

  dev.off()
  unlink(tmp)
})

test_that("error_plot functions normally", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(organisms)

  expect_silent(error_plot(f))
  expect_silent(error_plot(
    f,
    pal = grDevices::colorRampPalette(c("red", "blue"))
  ))
  expect_silent(error_plot(f, quantities = FALSE))
  expect_silent(error_plot(f, edges = FALSE))

  dev.off()
  unlink(tmp)
})

test_that("plots with euler lists works", {
  tmp <- tempfile()
  png(tmp)

  f1 <- euler(fruits[, 1:5], by = age)
  f2 <- euler(fruits[, 1:5], by = list(age, sex))

  expect_silent(plot(f1, legend = TRUE, strips = FALSE))
  expect_silent(plot(f2, strips = list(cex = 2, fontface = "bold")))
  expect_silent(plot(f1))

  dev.off()
  unlink(tmp)
})

test_that("strip labels can be customized", {
  tmp <- tempfile()
  png(tmp)

  f <- euler(fruits[, 1:5], by = list(age, sex))

  p <- plot(
    f,
    strips = list(
      labels = list(
        top = c("Women", "Men"),
        left = c("Children", "Adults")
      )
    )
  )
  expect_equal(p$children$strip.top.grob$label, c("Women", "Men"))
  expect_equal(p$children$strip.left.grob$label, c("Children", "Adults"))

  top_named <- c(male = "Men", female = "Women")
  left_named <- c(adult = "Adults", child = "Children")
  p_named <- plot(
    f,
    strips = list(labels = list(top = top_named, left = left_named))
  )
  expect_equal(p_named$children$strip.top.grob$label, c("Women", "Men"))
  expect_equal(p_named$children$strip.left.grob$label, c("Children", "Adults"))

  top_expr <- str2expression(c("alpha[1]", "beta[2]"))
  left_expr <- str2expression(c("gamma", "delta"))
  p_expr <- plot(
    f,
    strips = list(labels = list(top = top_expr, left = left_expr))
  )
  expect_equal(p_expr$children$strip.top.grob$label, top_expr)
  expect_equal(p_expr$children$strip.left.grob$label, left_expr)

  expect_error(
    plot(f, strips = list(labels = list(top = "Women"))),
    "`strips\\$labels\\$top` must have length 2"
  )
  expect_error(
    plot(f, strips = list(labels = "foo")),
    "`strips\\$labels` must be a list"
  )
  expect_error(
    plot(f, strips = list(labels = list("Women", "Men"))),
    "`strips\\$labels` must be a named list"
  )
  expect_error(
    plot(
      f,
      strips = list(labels = list(top = c(female = "Women", "Men")))
    ),
    "must be fully named"
  )
  expect_error(
    plot(
      f,
      strips = list(labels = list(top = c(female = "Women", female = "Men")))
    ),
    "must have unique names"
  )
  expect_error(
    plot(
      f,
      strips = list(labels = list(top = c(female = "Women", foo = "Men")))
    ),
    "unknown level names"
  )
  expect_error(
    plot(f, strips = list(labels = list(top = c(female = "Women")))),
    "must provide labels for all levels"
  )

  dev.off()
  unlink(tmp)
})

test_that("venn plotting prefers eulerr class dispatch", {
  tmp <- tempfile()
  png(tmp)

  f <- venn(c(A = 10, B = 5, "A&B" = 2))
  expect_is(f, "eulerr_venn")
  expect_silent(plot(f))

  dev.off()
  unlink(tmp)
})

test_that("empty singleton sets do not override overlap fill colors", {
  tmp <- tempfile()
  png(tmp)

  fit <- euler(c(
    A = 0,
    B = 16,
    C = 12,
    "A&B" = 25,
    "A&C" = 39,
    "B&C" = 1,
    "A&B&C" = 40
  ))
  p <- plot(
    fit,
    fills = list(fill = c("#E41A1C", "#377EB8", "#4DAF4A")),
    labels = FALSE,
    quantities = FALSE,
    edges = FALSE,
    legend = FALSE
  )

  g <- p$children$canvas.grob$children$diagram.grob.1$children
  fills <- vapply(
    g[grepl("^fills\\.grob\\.", names(g))],
    function(x) if (length(x$gp$fill) == 0) NA_character_ else x$gp$fill,
    character(1)
  )

  expect_equal(unname(fills[["fills.grob.4"]]), "#AF5E6A")
  expect_equal(unname(fills[["fills.grob.5"]]), "#AE7E31")

  dev.off()
  unlink(tmp)
})

test_that("legacy plot.venn warns", {
  tmp <- tempfile()
  png(tmp)

  f <- venn(c(A = 10, B = 5, "A&B" = 2))
  expect_warning(plot.venn(f), "deprecated")

  dev.off()
  unlink(tmp)
})

test_that("rotate parameter works", {
  tmp <- tempfile()
  png(tmp)

  fit <- euler(c(A = 10, B = 5, "A&B" = 3))
  expect_silent(plot(fit, rotate = 0))
  expect_silent(plot(fit, rotate = 90))
  expect_silent(plot(fit, rotate = 45))
  expect_silent(plot(fit, rotate = -30))

  dev.off()
  unlink(tmp)
})

test_that("by_group applies per-panel overrides", {
  tmp <- tempfile()
  png(tmp)

  fit <- euler(fruits[, 1:4], by = list(sex))

  # Helper: extract the colors used by quantity textGrobs in panel `i`.
  panel_quantity_cols <- function(g, i) {
    panel <- g$children$canvas.grob$children[[i]]
    tags <- panel$children$tags$children
    out <- character(0)
    for (tag in tags) {
      for (child in tag$children) {
        if (
          inherits(child, "text") &&
            grepl("^tag\\.quantity\\.", child$name)
        ) {
          out <- c(out, child$gp$col)
        }
      }
    }
    unique(out)
  }

  # Per-panel overrides for `quantities`
  g <- plot(
    fit,
    quantities = list(
      by_group = list(
        male = list(col = "blue"),
        female = list(col = "red")
      )
    )
  )
  female_idx <- which(names(fit) == "female")
  male_idx <- which(names(fit) == "male")
  expect_equal(panel_quantity_cols(g, female_idx), "red")
  expect_equal(panel_quantity_cols(g, male_idx), "blue")

  # Top-level value applies to panels not listed in `by_group`
  g <- plot(
    fit,
    quantities = list(
      col = "gray",
      by_group = list(male = list(col = "blue"))
    )
  )
  expect_equal(panel_quantity_cols(g, female_idx), "gray")
  expect_equal(panel_quantity_cols(g, male_idx), "blue")

  # Multi-`by` uses dotted keys (factor levels joined by ".")
  fit2 <- euler(fruits, by = list(sex, age))
  g <- plot(
    fit2,
    quantities = list(
      col = "darkgreen",
      by_group = list("male.adult" = list(col = "navy"))
    )
  )
  ma_idx <- which(names(fit2) == "male.adult")
  fa_idx <- which(names(fit2) == "female.adult")
  expect_equal(panel_quantity_cols(g, ma_idx), "navy")
  expect_equal(panel_quantity_cols(g, fa_idx), "darkgreen")

  # All five params accept `by_group` without error
  expect_silent(plot(
    fit,
    fills = list(by_group = list(male = list(fill = "steelblue"))),
    edges = list(by_group = list(male = list(lwd = 2))),
    labels = list(by_group = list(male = list(col = "purple"))),
    quantities = list(by_group = list(male = list(col = "purple"))),
    patterns = list(
      type = "stripes",
      by_group = list(male = list(angle = 60))
    )
  ))

  dev.off()
  unlink(tmp)
})

test_that("by_group rejects invalid input", {
  fit <- euler(fruits[, 1:4], by = list(sex))

  # Unknown panel key
  expect_error(
    plot(fit, quantities = list(by_group = list(bogus = list(col = "red")))),
    "unknown keys"
  )

  # Structural field
  expect_error(
    plot(
      fit,
      quantities = list(by_group = list(male = list(type = "percent")))
    ),
    "cannot be overridden per panel"
  )

  # by_group without `by =`
  fit_plain <- euler(c(A = 1, B = 2, "A&B" = 1))
  expect_error(
    plot(
      fit_plain,
      quantities = list(by_group = list(any = list(col = "red")))
    ),
    "requires a diagram fit with `by ="
  )

  # Override is not a list
  expect_error(
    plot(fit, quantities = list(by_group = list(male = "red"))),
    "must be a list"
  )

  # by_group itself unnamed
  expect_error(
    plot(fit, quantities = list(by_group = list(list(col = "red")))),
    "fully named list"
  )
})

test_that("annotations render as a third stacked text element", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
  })

  tag_text_grobs <- function(tag, kind) {
    nm_prefix <- paste0("tag.", kind, ".")
    out <- list()
    for (child in tag$children) {
      if (inherits(child, "text") && startsWith(child$name, nm_prefix)) {
        out[[length(out) + 1L]] <- child
      }
    }
    out
  }

  fit <- euler(c(A = 10, B = 5, "A&B" = 3))
  p <- plot(
    fit,
    quantities = TRUE,
    annotations = c(A = "mean=35", "A&B" = "n=3")
  )

  # The centers data.frame carries the per-region annotation text.
  expect_equal(p$data$centers["A", "annotations"], "mean=35")
  expect_equal(p$data$centers["A&B", "annotations"], "n=3")
  expect_true(is.na(p$data$centers["B", "annotations"]))

  tags <- p$children$canvas.grob$children$diagram.grob.1$children$tags$children
  combos <- vapply(tags, function(t) t$combo_key %||% "", character(1))

  # A: all three slots populated
  a <- tags[[which(combos == "A")]]
  expect_true(isTRUE(a$has_label))
  expect_true(isTRUE(a$has_quantity))
  expect_true(isTRUE(a$has_annotation))
  expect_length(tag_text_grobs(a, "annotation"), 1L)
  expect_equal(tag_text_grobs(a, "annotation")[[1L]]$label, "mean=35")

  # B: no annotation requested -> nullGrob placeholder
  b <- tags[[which(combos == "B")]]
  expect_false(isTRUE(b$has_annotation))
  expect_length(tag_text_grobs(b, "annotation"), 0L)

  # A&B: quantity at anchor, annotation below (no label)
  ab <- tags[[which(combos == "A&B")]]
  expect_false(isTRUE(ab$has_label))
  expect_true(isTRUE(ab$has_quantity))
  expect_true(isTRUE(ab$has_annotation))
})

test_that("annotations accept named-vector shorthand and list with styling", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
  })

  fit <- euler(c(A = 10, B = 5, "A&B" = 3))

  # Shorthand named vector
  p1 <- plot(fit, annotations = c(A = "a"))
  # Equivalent list form
  p2 <- plot(fit, annotations = list(labels = c(A = "a")))

  expect_equal(p1$data$centers$annotations, p2$data$centers$annotations)

  # List form with gpar override
  p3 <- plot(
    fit,
    annotations = list(labels = c(A = "a"), col = "purple", cex = 1.5)
  )
  ann_tag <- p3$children$canvas.grob$children$diagram.grob.1$children$tags$children[[
    1L
  ]]
  expect_equal(ann_tag$annotation_gp$col, "purple")
  expect_equal(ann_tag$annotation_gp$cex, 1.5)
})

test_that("annotation anchor falls back when quantity or label is absent", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
  })

  fit <- euler(c(A = 10, B = 5, "A&B" = 3))

  # quantity off, label on -> label is the anchor, annotation stacks below it
  p_no_quant <- plot(
    fit,
    quantities = FALSE,
    labels = TRUE,
    annotations = c(A = "note")
  )
  tags <- p_no_quant$children$canvas.grob$children$diagram.grob.1$children$tags$children
  combos <- vapply(tags, function(t) t$combo_key %||% "", character(1))
  a <- tags[[which(combos == "A")]]
  expect_true(isTRUE(a$has_label))
  expect_false(isTRUE(a$has_quantity))
  expect_true(isTRUE(a$has_annotation))

  # labels off, quantities off -> annotation IS the anchor
  p_solo <- plot(
    fit,
    quantities = FALSE,
    labels = FALSE,
    annotations = c(A = "only")
  )
  tags <- p_solo$children$canvas.grob$children$diagram.grob.1$children$tags$children
  combos <- vapply(tags, function(t) t$combo_key %||% "", character(1))
  a <- tags[[which(combos == "A")]]
  expect_false(isTRUE(a$has_label))
  expect_false(isTRUE(a$has_quantity))
  expect_true(isTRUE(a$has_annotation))
})

test_that("by_group panel overrides apply to annotations", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
  })

  panel_annotation_cols <- function(g, i) {
    panel <- g$children$canvas.grob$children[[i]]
    tags <- panel$children$tags$children
    out <- character(0)
    for (tag in tags) {
      for (child in tag$children) {
        if (
          inherits(child, "text") &&
            grepl("^tag\\.annotation\\.", child$name)
        ) {
          out <- c(out, child$gp$col)
        }
      }
    }
    unique(out)
  }

  fit <- euler(fruits[, 1:4], by = list(sex))
  female_idx <- which(names(fit) == "female")
  male_idx <- which(names(fit) == "male")

  g <- plot(
    fit,
    quantities = TRUE,
    annotations = list(
      labels = c(banana = "tropical"),
      by_group = list(
        female = list(col = "purple"),
        male = list(col = "navy")
      )
    )
  )
  expect_equal(panel_annotation_cols(g, female_idx), "purple")
  expect_equal(panel_annotation_cols(g, male_idx), "navy")
})

test_that("annotations reject unnamed and non-character input", {
  fit <- euler(c(A = 1, B = 1, "A&B" = 1))
  expect_error(
    plot(fit, annotations = c("foo", "bar")),
    "fully named character vector"
  )
  expect_error(
    plot(fit, annotations = list(labels = c(A = 1, B = 2))),
    "must be a character vector"
  )
  # by_group requires `by =`
  expect_error(
    plot(fit, annotations = list(by_group = list(any = list(col = "red")))),
    "requires a diagram fit with `by ="
  )
})

test_that("eulergrams can be composed with | and /", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
  })

  p1 <- plot(euler(c(A = 1, B = 8, "A&B" = 1)))
  p2 <- plot(euler(c(A = 1, C = 1, "A&C" = 1)))
  p3 <- plot(euler(c(X = 3, Y = 2, "X&Y" = 1)))

  horiz <- p1 | p2
  expect_s3_class(horiz, "eulergram")
  expect_equal(horiz$name, "euler.composed")
  expect_length(horiz$children, 2L)
  expect_equal(horiz$children[[1]]$vp$layout.pos.col[1], 1L)
  expect_equal(horiz$children[[2]]$vp$layout.pos.col[1], 3L)
  expect_equal(horiz$vp$layout$ncol, 3L)
  expect_equal(horiz$vp$layout$nrow, 1L)

  vert <- p1 / p2
  expect_s3_class(vert, "eulergram")
  expect_equal(vert$vp$layout$nrow, 3L)
  expect_equal(vert$vp$layout$ncol, 1L)
  expect_equal(vert$children[[1]]$vp$layout.pos.row[1], 1L)
  expect_equal(vert$children[[2]]$vp$layout.pos.row[1], 3L)

  nested <- (p1 | p2) / p3
  expect_s3_class(nested, "eulergram")
  expect_equal(nested$vp$layout$nrow, 3L)
  inner <- nested$children[[1]]$children[[1]]
  expect_s3_class(inner, "eulergram")
  expect_equal(inner$vp$layout$ncol, 3L)

  expect_silent({
    grid::grid.newpage()
    grid::grid.draw(nested)
  })
})

test_that("same-direction compositions flatten into equal panels", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
  })

  p1 <- plot(euler(c(A = 1, B = 8, "A&B" = 1)))
  p2 <- plot(euler(c(A = 1, C = 1, "A&C" = 1)))
  p3 <- plot(euler(c(X = 3, Y = 2, "X&Y" = 1)))
  p4 <- plot(euler(c(M = 2, N = 2, "M&N" = 1)))

  # A chain of `|` collapses into one row of four equal-width panels
  # (slots: panel, gap, panel, gap, panel, gap, panel).
  chain <- p1 | p2 | p3 | p4
  expect_length(chain$children, 4L)
  expect_equal(chain$vp$layout$ncol, 7L)
  expect_equal(chain$vp$layout$nrow, 1L)
  cols <- vapply(chain$children, function(x) x$vp$layout.pos.col[1], integer(1))
  expect_equal(unname(cols), c(1L, 3L, 5L, 7L))
  widths <- chain$vp$layout$widths
  expect_equal(grid::unitType(widths)[c(1, 3, 5, 7)], rep("null", 4))

  # Parenthesized same-direction groups flatten equivalently.
  nested_same <- (p1 | p2) | (p3 | p4)
  expect_length(nested_same$children, 4L)
  expect_equal(nested_same$vp$layout$ncol, 7L)

  # Mixing directions preserves sub-groups: `(p1 | p2) / p3` stays binary.
  mixed <- (p1 | p2) / p3
  expect_equal(mixed$vp$layout$nrow, 3L)
  expect_length(mixed$children, 2L)
  inner <- mixed$children[[1]]$children[[1]]
  expect_equal(inner$vp$layout$ncol, 3L)

  expect_silent({
    grid::grid.newpage()
    grid::grid.draw(chain)
  })
})

test_that("composition spacing follows eulerr_options()", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
    eulerr_options(composition = list(spacing = grid::unit(1, "lines")))
  })

  p1 <- plot(euler(c(A = 1, B = 1, "A&B" = 1)))
  p2 <- plot(euler(c(C = 1, D = 1, "C&D" = 1)))

  eulerr_options(composition = list(spacing = grid::unit(2, "cm")))
  composed <- p1 | p2
  widths <- composed$vp$layout$widths
  expect_match(as.character(widths[2]), "2")
  expect_equal(grid::unitType(widths)[2], "cm")
})

test_that("canvas margin follows eulerr_options()", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
    eulerr_options(margin = grid::unit(6, "pt"))
  })

  fit <- euler(c(A = 1, B = 1, "A&B" = 1))

  canvas_width_pt <- function() {
    p <- plot(fit)
    w <- p$children$canvas.grob$vp$width
    grid::convertWidth(w, "pt", valueOnly = TRUE)
  }

  eulerr_options(margin = grid::unit(2, "pt"))
  narrow <- canvas_width_pt()

  eulerr_options(margin = grid::unit(20, "pt"))
  wide_margin <- canvas_width_pt()

  # A larger margin reserves more space, leaving a narrower canvas.
  expect_lt(wide_margin, narrow)
})

test_that("composing non-eulergram operands fails", {
  tmp <- tempfile()
  png(tmp)
  on.exit({
    dev.off()
    unlink(tmp)
  })

  p1 <- plot(euler(c(A = 1, B = 1, "A&B" = 1)))

  expect_error(p1 | 1, "Both operands must be `eulergram`")
  expect_error(p1 / "x", "Both operands must be `eulergram`")
})
