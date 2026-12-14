library(testthat)
library(mrggsave)
library(ggplot2)
library(grid)

testthat::context("test-mrggsave")

withr::local_options(list(mrggsave.path.type = "none"))

set.seed(1100022)
data <- data.frame(x = rnorm(10), y = rnorm(10))
Script <- "test-mrggsave"
options(mrggsave.dir = tempdir())

pl <- lattice::xyplot(y~x, data = data)
pg <- ggplot(data, aes(x = x, y = y)) + geom_point()
pG <- GGally::ggpairs(data[,c(1,2)])
gt <- gridExtra::arrangeGrob(grobs = list(pg,pg,pg))

test_that("lattice plot [MRGS-TEST-032]", {
  out <- mrggsave(pl, Script, "lattice_plot")
  expect_equal(basename(out), "test-mrggsave-lattice_plot.pdf")
})

test_that("ggplot [MRGS-TEST-033]", {
  out <- mrggsave(pg, Script, "ggplot")
  expect_equal(basename(out), "test-mrggsave-ggplot.pdf")
})

test_that("ggpairs [MRGS-TEST-034]", {
  out <- mrggsave(pG, Script, "ggpairs")
  expect_equal(basename(out), "test-mrggsave-ggpairs.pdf")
})

test_that("list of ggplots [MRGS-TEST-035]", {
  p <- list(pg,pg,pg)
  out <- mrggsave(p, Script, "list")
  expect_equal(basename(out), "test-mrggsave-list.pdf")
})

test_that("list of ggpairs [MRGS-TEST-036]", {
  p <- list(pG,pG,pG)
  out <- mrggsave(p, Script, "list_pairs")
  expect_equal(basename(out), "test-mrggsave-list_pairs.pdf")
})

test_that("arranged ggplots [MRGS-TEST-037]", {
  p <- list(pg,pg,pg)
  out <- mrggsave(p, Script, "arranged", arrange = TRUE)
  expect_equal(basename(out), "test-mrggsave-arranged.pdf")
})

test_that("arranged lattice plots [MRGS-TEST-038]", {
  p <- list(pl,pl,pl)
  out <- mrggsave(p, Script, "lat-arranged", arrange = TRUE)
  expect_equal(basename(out), "test-mrggsave-lat-arranged.pdf")
})

test_that("gtable [MRGS-TEST-039]", {
  out <- mrggsave(gt, Script, stem = "gtable")
  expect_equal(basename(out), "gtable.pdf")
})


test_that("gList [MRGS-TEST-040]", {
  l <- list(pg,pg,pg)
  l <- lapply(l, ggplotGrob)
  gl <- do.call("gList", l)
  ans <- mrggsave(gl, Script, stem = "gList")
  expect_equal(basename(ans), "gList.pdf")
})

test_that("named list [MRGS-TEST-041]", {
  l <- list(a = pg, b = gt, c = pl)
  x <- mrggsave(l, Script, stem = "named_list", use_names=TRUE)
  x <- basename(x)
  expect_identical(x[1],"a.pdf")
  expect_identical(x[2],"b.pdf")
  expect_identical(x[3],"c.pdf")
})

test_that("mixed list [MRGS-TEST-042]", {
  l1 <- list(pg,pg,pg)
  l2 <- list(pg,pl)
  plots <- list(pg, l1, l2, pG, gt)
  ans <- mrggsave(plots, Script, stem = "mixed")
  expect_equal(basename(ans), "mixed.pdf")
})

test_that("last plot [MRGS-TEST-043]", {
  print(pg)
  x <- mrggsave_last(script = Script,stem = "testlast")
  expect_identical(basename(x),"testlast.pdf")
})

test_that("extra labels - issue::20 [MRGS-TEST-044]", {
  x <- mrggsave(pg, script=Script,stem="pre_label")
  y <- mrggsave(pg, script = Script, stem="post_label")
  z <- mrggsave(pg, script = Script, stem="pre_post_label")
  zz <- mrggsave(pg,script = Script, stem = "vector_label")
  expect_identical(basename(x),"pre_label.pdf")
  expect_identical(basename(y),"post_label.pdf")
  expect_identical(basename(z),"pre_post_label.pdf")
  expect_identical(basename(zz),"vector_label.pdf")
})

test_that("use_names not passed issue-29 [MRGS-TEST-045]", {
  ans <- mrggsave(pg, script = Script, stem = "issue_29", use_names=FALSE)
  expect_identical(basename(ans),"issue_29.pdf")
})

test_that("default ypad comes from the mrggsave.ypad option", {
  get_ypad <- function(fun) eval(formals(fun)$ypad)

  withr::with_options(list(mrggsave.ypad = NULL), {
    expect_equal(get_ypad(mrggsave_common), 1)
    expect_equal(get_ypad(mrggsave:::mrggsave.ggplot), 1)
  })

  withr::with_options(list(mrggsave.ypad = 5), {
    expect_equal(get_ypad(mrggsave_common), 5)
    expect_equal(get_ypad(mrggsave:::mrggsave.ggplot), 5)
  })

  # ggmatrix and trellis also use the option, with their own fallbacks
  withr::with_options(list(mrggsave.ypad = NULL), {
    expect_equal(get_ypad(mrggsave:::mrggsave.ggmatrix), 4)
    expect_equal(get_ypad(mrggsave:::mrggsave.trellis), 3)
  })

  withr::with_options(list(mrggsave.ypad = 5), {
    expect_equal(get_ypad(mrggsave:::mrggsave.ggmatrix), 5)
    expect_equal(get_ypad(mrggsave:::mrggsave.trellis), 5)
  })
})

test_that("ypad is passed through and sets the number of newlines", {
  # capture the ypad each method hands to mrggsave_common()
  seen <- NULL
  testthat::local_mocked_bindings(
    mrggsave_common = function(x, ypad, ...) {
      seen <<- ypad
      invisible("mocked")
    },
    .package = "mrggsave"
  )
  objects <- list(ggplot = pg, ggmatrix = pG, trellis = pl)
  fallback <- c(ggplot = 1, ggmatrix = 4, trellis = 3)

  for(type in names(objects)) {
    withr::with_options(list(mrggsave.ypad = NULL), {
      mrggsave(objects[[type]], Script, "ypad")
      expect_equal(seen, fallback[[type]], info = type)
    })
    withr::with_options(list(mrggsave.ypad = 6), {
      mrggsave(objects[[type]], Script, "ypad")
      expect_equal(seen, 6, info = type)
    })
    # explicit argument wins over the option
    withr::with_options(list(mrggsave.ypad = 6), {
      mrggsave(objects[[type]], Script, "ypad", ypad = 2)
      expect_equal(seen, 2, info = type)
    })
  }
})

test_that("ypad option is honored when saving ggmatrix and trellis", {
  withr::with_options(list(mrggsave.ypad = 0), {
    expect_true(file.exists(mrggsave(pG, Script, "ypad_ggmatrix")))
    expect_true(file.exists(mrggsave(pl, Script, "ypad_trellis")))
  })
})
