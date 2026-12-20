# ============================================================
# pairsim: 参加者の画面(一対比較と評定)
#   起動: shiny::runApp() → http://.../?exp=<実験の ID>
# ============================================================

# ---- パッケージ ----------------------------------------------
pacman::p_load(shiny, yaml)

options(pairsim.root = normalizePath(".", mustWork = FALSE))
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

# ---- 画面 ----------------------------------------------------
ui <- shiny::fluidPage(
  shiny::tags$head(
    shiny::tags$link(rel = "stylesheet", href = "pairsim.css"),
    shiny::tags$script(src = "pairsim.js")
  ),
  shiny::uiOutput("page"),
  shiny::div(id = "ps-box")
)

# ---- サーバ --------------------------------------------------
server <- function(input, output, session) {
  rv <- shiny::reactiveValues(stage = "loading", cfg = NULL, pid = NULL,
                              trials = NULL, i = 0, rate_order = NULL, j = 0)

  # ---- 実験を読む ---------------------------------------------
  shiny::observe({
    q <- shiny::parseQueryString(session$clientData$url_search)
    exp_id <- if (!is.null(q$exp)) q$exp else "demo"
    cfg <- tryCatch(read_experiment(exp_id), error = function(e) e)
    if (inherits(cfg, "error")) {
      rv$stage <- "error"
      rv$error <- conditionMessage(cfg)
      return()
    }
    # 画像は実験のフォルダの img/ からだけ配る
    img_dir <- file.path(cfg$dir, "img")
    if (dir.exists(img_dir)) shiny::addResourcePath(paste0("stim_", exp_id), img_dir)
    cfg$stimuli$src <- ifelse(nzchar(cfg$stimuli$image),
                              paste0("stim_", exp_id, "/", cfg$stimuli$image), "")
    rv$cfg <- cfg
    rv$stage <- "start"
  }) |> shiny::bindEvent(session$clientData$url_search, once = TRUE)

  stim_of <- function(id) {
    s <- rv$cfg$stimuli[rv$cfg$stimuli$id == id, ]
    return(list(label = s$label, image = s$src))
  }

  # ---- 各ページ -----------------------------------------------
  output$page <- shiny::renderUI({
    cfg <- rv$cfg
    switch(rv$stage,
      loading = shiny::p("読み込み中です。"),
      error = shiny::div(class = "alert alert-danger", rv$error),
      start = shiny::div(
        style = "max-width: 720px; margin: 2rem auto;",
        shiny::h3(cfg$title),
        shiny::HTML(gsub("\n", "<br>", htmltools::htmlEscape(cfg$instructions))),
        shiny::hr(),
        shiny::textInput("code", "参加者コード(指示があれば)", ""),
        if (nzchar(cfg$passcode)) shiny::passwordInput("pass", "パスコード", ""),
        shiny::checkboxInput("agree", "説明を読み，参加に同意します", FALSE),
        shiny::actionButton("start", "はじめる", class = "btn-primary"),
        shiny::textOutput("start_msg")
      ),
      known = shiny::div(
        style = "max-width: 720px; margin: 2rem auto;",
        shiny::h4("知っているものに印をつけてください"),
        shiny::div(class = "ps-known",
                   shiny::checkboxGroupInput("known", NULL,
                                             choices = stats::setNames(cfg$stimuli$id, cfg$stimuli$label))),
        shiny::actionButton("known_next", "次へ", class = "btn-primary")
      ),
      rate_intro = shiny::div(
        style = "max-width: 720px; margin: 2rem auto;",
        shiny::h4("次に，一つずつ評定してください"),
        shiny::actionButton("rate_start", "はじめる", class = "btn-primary")
      ),
      end = shiny::div(
        style = "max-width: 720px; margin: 2rem auto;",
        shiny::h4("これで終わりです。ありがとうございました。"),
        shiny::p("このページを閉じてください。")
      ),
      NULL
    )
  })

  # ---- はじめる -----------------------------------------------
  shiny::observeEvent(input$start, {
    cfg <- rv$cfg
    if (!isTRUE(input$agree)) {
      output$start_msg <- shiny::renderText("同意の欄に印をつけてください。")
      return()
    }
    if (nzchar(cfg$passcode) && !identical(input$pass, as.character(cfg$passcode))) {
      output$start_msg <- shiny::renderText("パスコードが違います。")
      return()
    }
    rv$pid <- new_pid()
    k <- next_person_index(cfg$id)
    append_rows(cfg$id, rv$pid, "meta",
                data.frame(pid = rv$pid, person_index = k, code = input$code,
                           pairs = cfg$pairs, response = cfg$response,
                           started = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
    rv$trials <- assign_trials(cfg, k)
    rv$i <- 0
    if (isTRUE(cfg$known_check)) rv$stage <- "known" else begin_trials()
  })

  shiny::observeEvent(input$known_next, {
    ids <- rv$cfg$stimuli$id
    append_rows(rv$cfg$id, rv$pid, "known",
                data.frame(pid = rv$pid, stim = ids, known = as.integer(ids %in% input$known)))
    begin_trials()
  })

  # ---- 一対比較 -----------------------------------------------
  begin_trials <- function() {
    rv$stage <- "trials"
    send_trial()
  }

  send_trial <- function() {
    cfg <- rv$cfg
    rv$i <- rv$i + 1
    if (rv$i > nrow(rv$trials)) {
      session$sendCustomMessage("ps_clear", list())
      if (isTRUE(cfg$ratings) && nrow(cfg$items) > 0) rv$stage <- "rate_intro" else rv$stage <- "end"
      return()
    }
    tr <- rv$trials[rv$i, ]
    L <- stim_of(tr$left)
    R <- stim_of(tr$right)
    q <- if (cfg$pairs == "directed") cfg$question_directed else cfg$question_undirected
    q <- gsub("{left}", L$label, gsub("{right}", R$label, q, fixed = TRUE), fixed = TRUE)
    n_practice <- sum(rv$trials$repeated < 0)
    prog <- if (tr$repeated < 0) "練習" else
      sprintf("%d / %d", rv$i - n_practice, nrow(rv$trials) - n_practice)
    session$sendCustomMessage("ps_trial", list(
      trial = rv$i, left = L, right = R, question = q, progress = prog,
      response = cfg$response,
      labels = as.list(if (cfg$response == "rt") cfg$rt_labels else cfg$labels), k = cfg$likert_k,
      keys = as.list(cfg$rt_keys)
    ))
  }

  shiny::observeEvent(input$trial_done, {
    x <- input$trial_done
    if (is.null(rv$trials) || x$trial != rv$i) return()
    tr <- rv$trials[rv$i, ]
    num <- function(v) if (is.null(v)) NA_real_ else as.numeric(v)
    append_rows(rv$cfg$id, rv$pid, "pairs",
                data.frame(pid = rv$pid, trial = tr$trial, pair = tr$pair,
                           left = tr$left, right = tr$right, repeated = tr$repeated,
                           value = num(x$value), rt_first = num(x$rt_first),
                           rt_submit = num(x$rt_submit),
                           time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
    send_trial()
  })

  # ---- 評定 ---------------------------------------------------
  shiny::observeEvent(input$rate_start, {
    rv$rate_order <- sample(rv$cfg$stimuli$id)
    rv$j <- 0
    rv$stage <- "ratings"
    send_rating()
  })

  send_rating <- function() {
    cfg <- rv$cfg
    rv$j <- rv$j + 1
    if (rv$j > length(rv$rate_order)) {
      session$sendCustomMessage("ps_clear", list())
      rv$stage <- "end"
      return()
    }
    # 項目の順番も一人ひとり無作為
    items <- cfg$items[sample.int(nrow(cfg$items)), ]
    rv$item_order <- items$item
    session$sendCustomMessage("ps_rating", list(
      index = rv$j, stim = stim_of(rv$rate_order[rv$j]),
      items = unname(lapply(seq_len(nrow(items)), function(r) as.list(items[r, ]))),
      response = cfg$rating_response, k = cfg$rating_k,
      progress = sprintf("%d / %d", rv$j, length(rv$rate_order))
    ))
  }

  shiny::observeEvent(input$rating_done, {
    x <- input$rating_done
    if (is.null(rv$rate_order) || x$index != rv$j) return()
    num <- function(v) vapply(v, function(e) if (is.null(e)) NA_real_ else as.numeric(e), numeric(1))
    append_rows(rv$cfg$id, rv$pid, "ratings",
                data.frame(pid = rv$pid, order = rv$j, stim = rv$rate_order[rv$j],
                           item = rv$item_order, value = num(x$values),
                           rt_first = num(x$rt_first), rt_last = num(x$rt_last),
                           rt_submit = as.numeric(x$rt_submit),
                           time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
    send_rating()
  })
}

shiny::shinyApp(ui, server)
