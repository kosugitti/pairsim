# ============================================================
# pairsim: 管理画面(実験の立ち上げ・データの書き出し・分析)
#   起動: shiny::runApp("admin")
#   パスワードは環境変数 PAIRSIM_ADMIN_PASS(空なら確かめない)
# ============================================================

# ---- パッケージ ----------------------------------------------
pacman::p_load(shiny, yaml, smacof, MASS, DT)

root <- normalizePath(if (file.exists("R/config.R")) "." else "..", mustWork = FALSE)
options(pairsim.root = root)
for (f in list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)) {
  source(f, encoding = "UTF-8")
}

# ---- 図 ------------------------------------------------------
# 布置(第1・2次元)に属性ベクトルを矢印で重ねる
plot_conf <- function(conf, vec = NULL, labels = rownames(conf), main = "") {
  r <- max(abs(conf[, 1:2]))
  lim <- c(-1.2, 1.2) * r
  graphics::plot(conf[, 1:2], type = "n", asp = 1, xlim = lim, ylim = lim,
                 xlab = "D1", ylab = "D2", main = main)
  graphics::abline(h = 0, v = 0, col = "grey85")
  graphics::text(conf[, 1:2], labels = labels)
  if (!is.null(vec) && nrow(vec) > 0) {
    graphics::arrows(0, 0, 0.9 * r * vec$cos_D1, 0.9 * r * vec$cos_D2, col = "firebrick", length = 0.1)
    graphics::text(1.05 * r * vec$cos_D1, 1.05 * r * vec$cos_D2, vec$item, col = "firebrick")
  }
}

# ---- 画面 ----------------------------------------------------
ui <- shiny::fluidPage(
  shiny::titlePanel("pairsim 管理画面"),
  shiny::uiOutput("gate"),
  shiny::conditionalPanel(
    "output.authed",
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        width = 3,
        shiny::selectInput("exp", "実験", choices = NULL),
        shiny::actionButton("reload", "回答を読み直す"),
        shiny::hr(),
        shiny::checkboxInput("use_repeats", "繰り返しの組も平均に入れる", TRUE),
        shiny::checkboxInput("excl_unknown", "知らない刺激を含む組を外す", TRUE),
        shiny::hr(),
        shiny::h5("新しい実験"),
        shiny::textInput("new_id", "実験の ID(半角英数字)"),
        shiny::fileInput("new_zip", "config.yaml・stimuli.csv・items.csv・img/ の zip", accept = ".zip"),
        shiny::textOutput("new_msg")
      ),
      shiny::mainPanel(
        width = 9,
        shiny::tabsetPanel(
          shiny::tabPanel("状況", shiny::tableOutput("summary"), DT::DTOutput("people")),
          shiny::tabPanel(
            "データ",
            shiny::h5("縦長のデータ"),
            shiny::downloadButton("dl_pairs", "一対比較"),
            shiny::downloadButton("dl_ratings", "評定"),
            shiny::downloadButton("dl_known", "知名度"),
            shiny::h5("行列"),
            shiny::downloadButton("dl_mean", "平均の類似度行列"),
            shiny::downloadButton("dl_n", "組ごとの回答数"),
            shiny::downloadButton("dl_rt", "平均の反応時間"),
            shiny::downloadButton("dl_indiv", "一人ひとりの行列(zip)"),
            shiny::downloadButton("dl_rds", "全部(rds・三元配列つき)"),
            shiny::h5("平均の類似度行列"),
            shiny::tableOutput("mean_tab"),
            shiny::h5("繰り返しの組の安定性"),
            shiny::textOutput("reliab")
          ),
          shiny::tabPanel(
            "分析",
            shiny::fluidRow(
              shiny::column(4,
                shiny::radioButtons("mode", "分析",
                  c("類似度だけ" = "sim", "類似度＋評定(布置に重ねる)" = "overlay",
                    "類似度＋評定(同時推定)" = "joint")),
                shiny::uiOutput("model_ui"),
                shiny::numericInput("ndim", "次元数", 2, min = 1, max = 6),
                shiny::selectInput("smacof_type", "smacof の尺度水準",
                                   c("ratio", "interval", "ordinal", "mspline"), "ordinal"),
                shiny::numericInput("min_obs", "INDSCAL に入れる人の最小の組数", 10, min = 1)
              ),
              shiny::column(4, shiny::uiOutput("rating_ui")),
              shiny::column(4, shiny::actionButton("run", "実行", class = "btn-primary"))
            ),
            shiny::hr(),
            shiny::textOutput("model_note"),
            shiny::fluidRow(
              shiny::column(6, shiny::plotOutput("conf_plot", height = "480px")),
              shiny::column(6, shiny::plotOutput("extra_plot", height = "480px"))
            ),
            shiny::h5("属性ベクトル(方向余弦と重相関)"),
            shiny::textOutput("vec_source"),
            shiny::tableOutput("vec_tab"),
            shiny::h5("座標"),
            shiny::tableOutput("conf_tab"),
            shiny::h5("モデルの出力"),
            shiny::verbatimTextOutput("fit_print")
          )
        )
      )
    )
  )
)

# ---- サーバ --------------------------------------------------
server <- function(input, output, session) {
  pass <- Sys.getenv("PAIRSIM_ADMIN_PASS", unset = "")
  authed <- shiny::reactiveVal(!nzchar(pass))
  output$authed <- shiny::reactive(authed())
  shiny::outputOptions(output, "authed", suspendWhenHidden = FALSE)
  output$gate <- shiny::renderUI({
    if (authed()) return(NULL)
    shiny::tagList(shiny::passwordInput("admin_pass", "パスワード"),
                   shiny::actionButton("login", "入る"))
  })
  shiny::observeEvent(input$login, authed(identical(input$admin_pass, pass)))

  shiny::observe({
    shiny::updateSelectInput(session, "exp", choices = list_experiments())
  })

  # ---- 新しい実験 ---------------------------------------------
  shiny::observeEvent(input$new_zip, {
    id <- input$new_id
    if (!grepl("^[A-Za-z0-9_-]+$", id)) {
      output$new_msg <- shiny::renderText("ID は半角英数字・_・- だけにしてください。")
      return()
    }
    dest <- file.path(pairsim_home(), "experiments", id)
    if (dir.exists(dest)) {
      output$new_msg <- shiny::renderText("その ID の実験はもうあります。")
      return()
    }
    tmp <- tempfile()
    utils::unzip(input$new_zip$datapath, exdir = tmp)
    cfgf <- list.files(tmp, "^config\\.yaml$", recursive = TRUE, full.names = TRUE)
    if (length(cfgf) != 1) {
      output$new_msg <- shiny::renderText("zip の中に config.yaml が1つだけ要ります。")
      return()
    }
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    file.copy(list.files(dirname(cfgf), full.names = TRUE), dest, recursive = TRUE)
    msg <- tryCatch({
      cfg <- read_experiment(id)
      sprintf("作りました: 刺激 %d・組 %d・項目 %d", nrow(cfg$stimuli),
              nrow(all_pairs(cfg)), nrow(cfg$items))
    }, error = function(e) paste("設定に誤りがあります:", conditionMessage(e)))
    output$new_msg <- shiny::renderText(msg)
    shiny::updateSelectInput(session, "exp", choices = list_experiments(), selected = id)
  })

  # ---- データ -------------------------------------------------
  cfg <- shiny::reactive({
    shiny::req(input$exp)
    read_experiment(input$exp)
  })
  dat <- shiny::reactive({
    input$reload
    id <- shiny::req(input$exp)
    list(pairs = read_responses(id, "pairs"), ratings = read_responses(id, "ratings"),
         known = read_responses(id, "known"), meta = read_responses(id, "meta"))
  })
  mats <- shiny::reactive({
    shiny::req(dat()$pairs)
    build_matrices(cfg(), dat()$pairs, dat()$known, input$use_repeats, input$excl_unknown)
  })

  output$summary <- shiny::renderTable({
    c0 <- cfg()
    d <- dat()
    np <- nrow(all_pairs(c0))
    data.frame(
      項目 = c("刺激", "組", "向き", "回答の取り方", "参加者", "一対比較の回答", "全組の最少の回答数"),
      値 = c(nrow(c0$stimuli), np, c0$pairs, c0$response,
            if (is.null(d$meta)) 0 else nrow(d$meta),
            if (is.null(d$pairs)) 0 else sum(d$pairs$repeated >= 0),
            if (is.null(d$pairs)) 0 else {
              n <- mats()$n
              min(if (c0$pairs == "directed") n[row(n) != col(n)] else n[upper.tri(n)])
            })
    )
  })
  output$people <- DT::renderDT({
    d <- dat()
    shiny::req(d$meta)
    done <- if (is.null(d$pairs)) 0 else table(factor(d$pairs$pid, levels = d$meta$pid))
    rated <- if (is.null(d$ratings)) 0 else table(factor(d$ratings$pid, levels = d$meta$pid))
    cols <- intersect(c("pid", "code", "started"), names(d$meta))
    data.frame(d$meta[, cols, drop = FALSE], 一対比較 = as.integer(done),
               評定 = as.integer(rated))
  })

  csv_dl <- function(fun, name) {
    shiny::downloadHandler(
      filename = function() paste0(input$exp, "_", name, ".csv"),
      content = function(file) utils::write.csv(fun(), file, fileEncoding = "UTF-8")
    )
  }
  output$dl_pairs <- csv_dl(function() dat()$pairs, "pairs")
  output$dl_ratings <- csv_dl(function() dat()$ratings, "ratings")
  output$dl_known <- csv_dl(function() dat()$known, "known")
  output$dl_mean <- csv_dl(function() mats()$mean, "mean_similarity")
  output$dl_n <- csv_dl(function() mats()$n, "n")
  output$dl_rt <- csv_dl(function() mats()$rt_mean, "mean_rt")
  output$dl_indiv <- shiny::downloadHandler(
    filename = function() paste0(input$exp, "_individual.zip"),
    content = function(file) {
      tmp <- file.path(tempfile(), "individual")
      dir.create(tmp, recursive = TRUE)
      m <- mats()$individual
      for (p in names(m)) utils::write.csv(m[[p]], file.path(tmp, paste0(p, ".csv")))
      old <- setwd(dirname(tmp))
      on.exit(setwd(old))
      utils::zip(file, "individual", flags = "-qr")
    }
  )
  output$dl_rds <- shiny::downloadHandler(
    filename = function() paste0(input$exp, "_pairsim.rds"),
    content = function(file) saveRDS(c(mats(), list(data = dat(), config = cfg())), file)
  )
  output$mean_tab <- shiny::renderTable(mats()$mean, rownames = TRUE, digits = 1)
  output$reliab <- shiny::renderText({
    r <- repeat_reliability(dat()$pairs, mats()$directed)
    sprintf("1回目と2回目の相関 r = %.3f (%d 組)", r$overall, nrow(r$data))
  })

  # ---- 分析 ---------------------------------------------------
  output$model_ui <- shiny::renderUI({
    ch <- switch(input$mode,
      sim = model_choices(c("sym", "asym")),
      overlay = model_choices(c("sym", "asym")),
      joint = model_choices("joint"))
    shiny::selectInput("model", "モデル", ch)
  })
  output$rating_ui <- shiny::renderUI({
    if (input$mode == "sim") return(NULL)
    its <- cfg()$items$item
    shiny::tagList(
      if (input$mode == "overlay")
        shiny::checkboxGroupInput("vec_items", "属性ベクトルを当てる項目", its, its),
      shiny::selectInput("contour_item", "等高線の高さにする項目", its,
                         if ("不気味さ" %in% its) "不気味さ" else its[1]),
      shiny::numericInput("center", "評定の中立点(0 にそろえる値)",
                          if (cfg()$rating_response == "slider") 50 else (cfg()$rating_k + 1) / 2)
    )
  })

  result <- shiny::eventReactive(input$run, {
    m <- mats()
    opt <- list(ndim = input$ndim, smacof_type = input$smacof_type, min_obs = input$min_obs,
                center = input$center)
    if (input$mode == "joint") {
      d <- main_trials(dat()$pairs, input$use_repeats)
      if (input$excl_unknown) d <- drop_unknown(d, dat()$known)
      opt$pairs_long <- d
      opt$ratings <- rating_matrix(dat()$ratings, cfg(), input$contour_item)
    }
    res <- tryCatch(withCallingHandlers(
      run_model(input$model, m, opt),
      warning = function(w) {
        shiny::showNotification(conditionMessage(w), type = "warning", duration = 10)
        invokeRestart("muffleWarning")
      }), error = function(e) e)
    if (inherits(res, "error")) {
      shiny::showNotification(conditionMessage(res), type = "error", duration = NULL)
      return(NULL)
    }
    if (is.null(rownames(res$conf))) rownames(res$conf) <- m$ids
    res$conf <- res$conf[, seq_len(min(ncol(res$conf), max(2, input$ndim))), drop = FALSE]
    colnames(res$conf) <- paste0("D", seq_len(ncol(res$conf)))

    # 評定を重ねる
    if (input$mode %in% c("overlay", "joint") && !is.null(dat()$ratings)) {
      if (input$mode == "overlay" && length(input$vec_items) > 0) {
        rm <- sapply(input$vec_items, function(it) colMeans(rating_matrix(dat()$ratings, cfg(), it), na.rm = TRUE))
        rm <- matrix(rm, ncol = length(input$vec_items), dimnames = list(m$ids, input$vec_items))
        res$vec <- vector_fit(res$conf, rm)
      }
      if (input$mode == "overlay" && ncol(res$conf) >= 2) {
        R <- rating_matrix(dat()$ratings, cfg(), input$contour_item)
        res$contour <- tryCatch(contour_fit(res$conf, colMeans(R, na.rm = TRUE), input$center),
                                error = function(e) NULL)
      }
    }
    res
  })

  output$model_note <- shiny::renderText({
    r <- shiny::req(result())
    paste(r$note, collapse = " ")
  })
  output$conf_plot <- shiny::renderPlot({
    r <- shiny::req(result())
    st <- cfg()$stimuli
    plot_conf(r$conf, r$vec$table, labels = st$label[match(rownames(r$conf), st$id)], main = "布置")
  })
  output$extra_plot <- shiny::renderPlot({
    r <- shiny::req(result())
    if (!is.null(r$contour)) {
      # 題は contour_mds の plot が付けるので重ねない
      plot(r$contour)
    } else if (inherits(r$fit, "mdspace")) {
      plot(r$fit)
    }
  })
  output$vec_source <- shiny::renderText(shiny::req(result())$vec$source)
  output$vec_tab <- shiny::renderTable(shiny::req(result())$vec$table, digits = 3)
  output$conf_tab <- shiny::renderTable(shiny::req(result())$conf, rownames = TRUE, digits = 3)
  output$fit_print <- shiny::renderPrint(shiny::req(result())$fit)
}

shiny::shinyApp(ui, server)
