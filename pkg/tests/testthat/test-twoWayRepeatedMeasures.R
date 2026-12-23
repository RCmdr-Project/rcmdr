skip_if_no_tcltk_display <- function() {
  if (!isTRUE(capabilities("tcltk")) || !requireNamespace("tcltk", quietly = TRUE)) {
    testthat::skip("Tcl/Tk is not available")
  }
  if (.Platform$OS.type == "unix" &&
      !grepl("^darwin", R.version$os) &&
      !nzchar(Sys.getenv("DISPLAY"))) {
    testthat::skip("No X11 DISPLAY available for Tk tests")
  }
  probe <- tryCatch(tcltk::tktoplevel(), error = function(e) e)
  if (inherits(probe, "error")) {
    testthat::skip(paste("Tk display is unavailable:", conditionMessage(probe)))
  }
  try(tcltk::tkdestroy(probe), silent = TRUE)
}

setup_rcmdr_dialog_test <- function(data_name, data_df, numeric_vars, dialog_name, dialog_values) {
  ns <- asNamespace("Rcmdr")
  old_opts <- options(Rcmdr = list(check.packages = FALSE))

  had_data <- exists(data_name, envir = .GlobalEnv, inherits = FALSE)
  old_data <- if (had_data) get(data_name, envir = .GlobalEnv, inherits = FALSE) else NULL
  had_env <- exists(".RcmdrEnv", envir = .GlobalEnv, inherits = FALSE)
  old_env <- if (had_env) get(".RcmdrEnv", envir = .GlobalEnv, inherits = FALSE) else NULL

  orig_doIt <- get("doItAndPrint", envir = ns)
  was_locked_doIt <- bindingIsLocked("doItAndPrint", ns)
  orig_msg <- get("Message", envir = ns)
  was_locked_msg <- bindingIsLocked("Message", ns)

  cw <- NULL
  doIt_modified <- FALSE
  msg_modified <- FALSE

  cleanup <- function() {
    if (doIt_modified) {
      if (bindingIsLocked("doItAndPrint", ns)) unlockBinding("doItAndPrint", ns)
      assign("doItAndPrint", orig_doIt, envir = ns)
      if (was_locked_doIt) lockBinding("doItAndPrint", ns)
      doIt_modified <<- FALSE
    }

    if (msg_modified) {
      if (bindingIsLocked("Message", ns)) unlockBinding("Message", ns)
      assign("Message", orig_msg, envir = ns)
      if (was_locked_msg) lockBinding("Message", ns)
      msg_modified <<- FALSE
    }

    if (!is.null(cw)) {
      try(tcltk::tkdestroy(cw), silent = TRUE)
      cw <<- NULL
    }

    if (had_data) {
      assign(data_name, old_data, envir = .GlobalEnv)
    } else if (exists(data_name, envir = .GlobalEnv, inherits = FALSE)) {
      rm(list = data_name, envir = .GlobalEnv)
    }

    if (had_env) {
      assign(".RcmdrEnv", old_env, envir = .GlobalEnv)
    } else if (exists(".RcmdrEnv", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".RcmdrEnv", envir = .GlobalEnv)
    }

    options(old_opts)
  }

  ok <- FALSE
  on.exit(if (!ok) cleanup(), add = TRUE)

  assign(data_name, data_df, envir = .GlobalEnv)

  ns$manageRcmdrEnv()
  desc <- readLines(file.path(find.package("Rcmdr"), "DESCRIPTION")[1])
  ns$setupRcmdrOptions(desc)
  ns$createIcons()
  ns$setupFonts()
  ns$putRcmdr("tkwait.dialog", FALSE)

  cw <- tcltk::tktoplevel()
  tcltk::tkwm.withdraw(cw)
  ns$putRcmdr("commanderWindow", cw)
  ns$putRcmdr("title.color", "blue")
  ns$putRcmdr("crisp.dialogs", FALSE)
  ns$putRcmdr("console.output", TRUE)
  ns$putRcmdr("use.markdown", FALSE)
  ns$putRcmdr("use.knitr", FALSE)
  ns$putRcmdr(".activeDataSet", data_name)
  ns$putRcmdr(".activeModel", NULL)
  ns$putRcmdr("numeric", numeric_vars)
  ns$putRcmdr("factors", character(0))
  ns$putRcmdr("variables", numeric_vars)
  ns$putRcmdr("twoLevelFactors", character(0))
  dvals <- list()
  dvals[[dialog_name]] <- dialog_values
  ns$putRcmdr("dialog.values", dvals)
  ns$putRcmdr("retain.selections", TRUE)

  captured <- character(0)
  if (was_locked_doIt) unlockBinding("doItAndPrint", ns)
  assign("doItAndPrint", function(command, log = TRUE, rmd = log) {
    captured <<- c(captured, command)
    invisible(NULL)
  }, envir = ns)
  doIt_modified <- TRUE

  if (was_locked_msg) unlockBinding("Message", ns)
  assign("Message", function(...) invisible(NULL), envir = ns)
  msg_modified <- TRUE

  ok <- TRUE
  list(
    cleanup = cleanup,
    get_commands = function() captured
  )
}

test_that("twoWayRepeatedMeasures orders responses by row for repeatedMeasuresPlot", {
  skip_if_no_tcltk_display()

  work1 <- data.frame(
    bright1 = c(109, 132, 167, 143, 158, 129, 132, 147, 121, 111),
    bright2 = c(212, 213, 243, 254, 213, 222, 211, 245, 231, 222),
    dark1   = c(19, 23, 14, 9, 6, 32, 24, 13, 22, 31),
    dark2   = c(34, 33, 33, 45, 32, 56, 76, 22, 43, 48)
  )

  rm_mat <- matrix("", 5, 5)
  rm_mat[1, 1:2] <- c("bright1", "bright2")
  rm_mat[2, 1:2] <- c("dark1", "dark2")

  ctx <- setup_rcmdr_dialog_test(
    data_name = "work1",
    data_df = work1,
    numeric_vars = names(work1),
    dialog_name = "twoWayRepeatedMeasures",
    dialog_values = list(
      initial.rm = rm_mat,
      initial.rhs = "",
      initial.testStatistic = "Pillai",
      initial.test = "multivariate",
      initial.plot = 1,
      initial.print = 1,
      initial.bsfactors = NULL,
      initial.tab = 0,
      initial.colLevel = c("noisy", "quiet", "Column-3", "Column-4", "Column-5"),
      initial.rowLevel = c("bright", "dark", "Row-3", "Row-4", "Row-5"),
      initial.wsrowfactorName = "Bright",
      initial.wscolfactorName = "Noisy",
      initial.trace = "<auto>",
      initial.xvar = "<auto>",
      initial.response = "score"
    )
  )
  on.exit(ctx$cleanup(), add = TRUE)

  Rcmdr:::twoWayRepeatedMeasures()
  dlg <- tail(as.character(tcltk::tkwinfo("children", ".")), 1)
  tcltk::tkevent.generate(dlg, "<Return>")
  tcltk::tcl("update")

  cmds <- ctx$get_commands()
  expect_length(cmds, 2)

  anova_res <- eval(parse(text = cmds[1]), envir = .GlobalEnv)
  expect_s3_class(anova_res, "Anova.mlm")

  # Evaluate repeatedMeasuresPlot with plot.means = FALSE and verify printed tables
  plot_call <- parse(text = cmds[2])[[1]]
  plot_call$plot.means <- FALSE
  printed <- paste(capture.output(eval(plot_call, envir = .GlobalEnv)), collapse = "\n")
  sections <- strsplit(printed, "Standard deviations of score", fixed = TRUE)[[1]]
  expect_length(sections, 2)

  means_section <- sections[1]
  sd_section <- sections[2]

  # Expected row-major layout:
  #        Noisy noisy quiet
  # bright       134.9 226.6
  # dark          19.3  42.2
  expect_match(means_section, "Noisy\\s+noisy\\s+quiet")
  expect_match(means_section, "bright\\s+134\\.9\\s+226\\.6")
  expect_match(means_section, "dark\\s+19\\.3\\s+42\\.2")

  expect_match(sd_section, "Noisy\\s+noisy\\s+quiet")
  expect_match(sd_section, "bright\\s+19\\.0406\\d*\\s+15\\.7987\\d*")
  expect_match(sd_section, "dark\\s+8\\.7692\\d*\\s+15\\.3608\\d*")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  capture.output(plot_obj <- eval(parse(text = cmds[2]), envir = .GlobalEnv))
  expect_s3_class(plot_obj, "trellis")
})

test_that("twoWayRepeatedMeasures handles non-square 2x3 designs correctly", {
  skip_if_no_tcltk_display()

  df23 <- data.frame(
    r1c1 = c(10, 12, 14),
    r1c2 = c(20, 22, 24),
    r1c3 = c(30, 32, 34),
    r2c1 = c(40, 42, 44),
    r2c2 = c(50, 52, 54),
    r2c3 = c(60, 62, 64)
  )

  rm_mat <- matrix("", 5, 5)
  rm_mat[1, 1:3] <- c("r1c1", "r1c2", "r1c3")
  rm_mat[2, 1:3] <- c("r2c1", "r2c2", "r2c3")

  ctx <- setup_rcmdr_dialog_test(
    data_name = "df23",
    data_df = df23,
    numeric_vars = names(df23),
    dialog_name = "twoWayRepeatedMeasures",
    dialog_values = list(
      initial.rm = rm_mat,
      initial.rhs = "",
      initial.testStatistic = "Pillai",
      initial.test = "multivariate",
      initial.plot = 0,
      initial.print = 1,
      initial.bsfactors = NULL,
      initial.tab = 0,
      initial.colLevel = c("c1", "c2", "c3", "Column-4", "Column-5"),
      initial.rowLevel = c("r1", "r2", "Row-3", "Row-4", "Row-5"),
      initial.wsrowfactorName = "RowFac",
      initial.wscolfactorName = "ColFac",
      initial.trace = "<auto>",
      initial.xvar = "<auto>",
      initial.response = "score"
    )
  )
  on.exit(ctx$cleanup(), add = TRUE)

  Rcmdr:::twoWayRepeatedMeasures()
  dlg <- tail(as.character(tcltk::tkwinfo("children", ".")), 1)
  tcltk::tkevent.generate(dlg, "<Return>")
  tcltk::tcl("update")

  cmds <- ctx$get_commands()
  expect_length(cmds, 2)

  printed <- paste(capture.output(eval(parse(text = cmds[2]), envir = .GlobalEnv)), collapse = "\n")
  expect_match(printed, "ColFac\\s+c1\\s+c2\\s+c3")
  expect_match(printed, "r1\\s+12\\s+22\\s+32")
  expect_match(printed, "r2\\s+42\\s+52\\s+62")
})

test_that("oneWayRepeatedMeasures computes expected cell means", {
  skip_if_no_tcltk_display()

  df1 <- data.frame(
    t1 = c(10, 12, 14),
    t2 = c(20, 22, 24),
    t3 = c(30, 32, 34)
  )

  ctx <- setup_rcmdr_dialog_test(
    data_name = "df1",
    data_df = df1,
    numeric_vars = names(df1),
    dialog_name = "oneWayRepeatedMeasures",
    dialog_values = list(
      initial.rm = c("t1", "t2", "t3", rep("", 5)),
      initial.level = c("a", "b", "c", paste0("Level-", 4:8)),
      initial.rhs = "",
      initial.testStatistic = "Pillai",
      initial.test = "multivariate",
      initial.plot = 0,
      initial.print = 1,
      initial.bsfactors = NULL,
      initial.tab = 0,
      initial.wsfactorName = "Trials",
      initial.trace = "<auto>",
      initial.xvar = "<auto>",
      initial.response = "score"
    )
  )
  on.exit(ctx$cleanup(), add = TRUE)

  Rcmdr:::oneWayRepeatedMeasures()
  dlg <- tail(as.character(tcltk::tkwinfo("children", ".")), 1)
  tcltk::tkevent.generate(dlg, "<Return>")
  tcltk::tcl("update")

  cmds <- ctx$get_commands()
  expect_length(cmds, 2)

  printed <- paste(capture.output(eval(parse(text = cmds[2]), envir = .GlobalEnv)), collapse = "\n")
  expect_match(printed, "\\ba\\s+\\bb\\s+\\bc\\b")
  expect_match(printed, "\\b12\\s+\\b22\\s+\\b32\\b")
})
