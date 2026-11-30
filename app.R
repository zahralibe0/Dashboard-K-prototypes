# ============================================================
# K-Prototypes Clustering - R Shiny App
# Dataset: Telco Customer Churn (bisa diganti dataset lain)
# Package utama: clustMixType (setara dengan `kmodes` di Python)
# ============================================================

library(shiny)
library(clustMixType)
library(ggplot2)
library(DT)

DEFAULT_URL <- "https://drive.google.com/uc?id=1exeBngzOO_qE0q-kqVaKyrb3VKBKiD0i&export=download"

# ------------------------------ UI ----------------------------
ui <- fluidPage(
  titlePanel("K-Prototypes Clustering (Data Campuran Numerik + Kategorik)"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Data"),
      fileInput("file", "Upload CSV", accept = ".csv"),
      actionButton("load_url", "Pakai dataset default (Telco Churn)", class = "btn-sm"),
      hr(),
      h4("2. Preprocessing"),
      uiOutput("var_ui"),
      hr(),
      h4("3. Pengaturan Model"),
      numericInput("nstart", "n_init (nstart)", value = 3, min = 1, max = 20),
      numericInput("seed", "Random seed", value = 42),
      checkboxInput("auto_lambda", "Lambda otomatis (lambdaest)", TRUE),
      conditionalPanel("!input.auto_lambda",
                       numericInput("lambda", "Lambda (bobot kategorik)", value = 1, min = 0, step = 0.1)),
      hr(),
      sliderInput("kmax", "Elbow: k maksimum", min = 3, max = 12, value = 10),
      actionButton("run_elbow", "Jalankan Elbow", class = "btn-primary"),
      br(), br(),
      numericInput("k", "Jumlah klaster (k)", value = 3, min = 2, max = 12),
      actionButton("run_cluster", "Jalankan K-Prototypes", class = "btn-success")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Data",
                 br(), verbatimTextOutput("data_info"),
                 DTOutput("tbl_raw")),
        tabPanel("Elbow",
                 br(), plotOutput("elbow_plot", height = "400px"),
                 helpText("Cari titik 'siku' di mana penurunan cost mulai melandai.")),
        tabPanel("Centroid",
                 br(), h4("Ukuran klaster"), tableOutput("tbl_size"),
                 h4("Centroid / prototype tiap klaster"),
                 helpText("Numerik = mean (skala terstandardisasi), kategorik = modus."),
                 DTOutput("tbl_centroid")),
        tabPanel("Visualisasi",
                 br(),
                 fluidRow(
                   column(4, uiOutput("xvar_ui")),
                   column(4, uiOutput("yvar_ui"))
                 ),
                 plotOutput("scatter_plot", height = "450px")),
        tabPanel("Profil Klaster",
                 br(), h4("Rata-rata variabel numerik (skala asli)"),
                 tableOutput("tbl_profile_num"),
                 hr(),
                 uiOutput("catvar_ui"),
                 plotOutput("cat_plot", height = "400px")),
        tabPanel("Download",
                 br(), p("Unduh data beserta label klaster."),
                 downloadButton("dl", "Download CSV"))
      )
    )
  )
)

# ---------------------------- SERVER --------------------------
server <- function(input, output, session) {

  raw <- reactiveVal(NULL)

  observeEvent(input$file, {
    raw(read.csv(input$file$datapath, stringsAsFactors = FALSE, check.names = FALSE))
  })

  observeEvent(input$load_url, {
    withProgress(message = "Mengunduh dataset...", {
      d <- tryCatch(read.csv(DEFAULT_URL, stringsAsFactors = FALSE, check.names = FALSE),
                    error = function(e) NULL)
    })
    if (is.null(d)) {
      showNotification("Gagal unduh dari URL. Coba upload CSV manual.", type = "error")
    } else raw(d)
  })

  # ---- pilihan variabel (dinamis, menyesuaikan dataset) ----
  output$var_ui <- renderUI({
    req(raw())
    nm <- names(raw())
    tagList(
      selectInput("id_cols", "Kolom ID (dibuang)", choices = nm, multiple = TRUE,
                  selected = intersect("customerID", nm)),
      selectInput("target_col", "Kolom target (tidak ikut clustering)",
                  choices = c("(tidak ada)", nm),
                  selected = if ("Churn" %in% nm) "Churn" else "(tidak ada)"),
      selectInput("num_cols", "Variabel numerik", choices = nm, multiple = TRUE,
                  selected = intersect(c("tenure", "MonthlyCharges", "TotalCharges"), nm)),
      helpText("Sisa kolom otomatis dianggap kategorik.")
    )
  })

  # ---- preprocessing ----
  prep <- reactive({
    req(raw(), input$num_cols)
    df <- raw()
    df <- df[, setdiff(names(df), input$id_cols), drop = FALSE]

    # paksa numerik (nilai kosong/spasi jadi NA)
    for (v in input$num_cols) df[[v]] <- suppressWarnings(as.numeric(as.character(df[[v]])))

    n_awal <- nrow(df)
    df <- df[complete.cases(df[, input$num_cols, drop = FALSE]), , drop = FALSE]
    n_hapus <- n_awal - nrow(df)

    target <- if (input$target_col == "(tidak ada)") NULL else input$target_col
    cat_cols <- setdiff(names(df), c(input$num_cols, target))
    for (v in cat_cols) df[[v]] <- as.factor(df[[v]])

    X <- df[, c(input$num_cols, cat_cols), drop = FALSE]
    X[input$num_cols] <- lapply(X[input$num_cols], function(x) as.numeric(scale(x)))

    list(df = df, X = X, num_cols = input$num_cols, cat_cols = cat_cols,
         target = target, n_hapus = n_hapus)
  })

  output$data_info <- renderPrint({
    req(raw())
    cat("Dimensi data mentah :", nrow(raw()), "baris x", ncol(raw()), "kolom\n")
    cat("Duplikasi           :", sum(duplicated(raw())), "\n")
    if (!is.null(input$num_cols) && length(input$num_cols) > 0) {
      p <- prep()
      cat("Baris dibuang (NA numerik):", p$n_hapus, "\n")
      cat("Numerik  :", paste(p$num_cols, collapse = ", "), "\n")
      cat("Kategorik:", paste(p$cat_cols, collapse = ", "), "\n")
    }
  })

  output$tbl_raw <- renderDT({
    req(raw())
    datatable(raw(), options = list(pageLength = 10, scrollX = TRUE))
  })

  # ---- elbow ----
  elbow <- eventReactive(input$run_elbow, {
    p <- prep()
    ks <- 2:input$kmax
    cost <- numeric(length(ks))
    withProgress(message = "Menghitung elbow...", value = 0, {
      for (i in seq_along(ks)) {
        set.seed(input$seed)
        m <- kproto(p$X, k = ks[i], nstart = input$nstart, verbose = FALSE,
                    lambda = if (input$auto_lambda) NULL else input$lambda)
        cost[i] <- m$tot.withinss
        incProgress(1 / length(ks), detail = paste("k =", ks[i]))
      }
    })
    data.frame(k = ks, cost = cost)
  })

  output$elbow_plot <- renderPlot({
    d <- elbow()
    ggplot(d, aes(k, cost)) +
      geom_line(color = "teal") + geom_point(color = "teal", size = 3) +
      scale_x_continuous(breaks = d$k) +
      labs(title = "Elbow Method - K-Prototypes", x = "Jumlah Klaster (k)", y = "Total Cost") +
      theme_minimal(base_size = 14)
  })

  # ---- clustering ----
  fit <- eventReactive(input$run_cluster, {
    p <- prep()
    set.seed(input$seed)
    withProgress(message = "Menjalankan K-Prototypes...", {
      m <- kproto(p$X, k = input$k, nstart = input$nstart, verbose = FALSE,
                  lambda = if (input$auto_lambda) NULL else input$lambda)
    })
    out <- p$df
    out$Cluster <- factor(m$cluster)
    Xs <- p$X; Xs$Cluster <- factor(m$cluster)
    list(model = m, data = out, scaled = Xs, p = p)
  })

  output$tbl_size <- renderTable({
    f <- fit()
    data.frame(Cluster = names(table(f$data$Cluster)),
               Jumlah = as.integer(table(f$data$Cluster)))
  })

  output$tbl_centroid <- renderDT({
    f <- fit()
    cen <- cbind(Cluster = seq_len(nrow(f$model$centers)), f$model$centers)
    num <- vapply(cen, is.numeric, logical(1))
    cen[num] <- lapply(cen[num], round, 3)
    datatable(cen, options = list(scrollX = TRUE, dom = "t"), rownames = FALSE)
  })

  # ---- scatter ----
  output$xvar_ui <- renderUI({
    req(prep())
    selectInput("xvar", "Sumbu X", choices = prep()$num_cols, selected = prep()$num_cols[min(2, length(prep()$num_cols))])
  })
  output$yvar_ui <- renderUI({
    req(prep())
    selectInput("yvar", "Sumbu Y", choices = prep()$num_cols, selected = prep()$num_cols[min(3, length(prep()$num_cols))])
  })

  output$scatter_plot <- renderPlot({
    f <- fit(); req(input$xvar, input$yvar)
    ggplot(f$scaled, aes(.data[[input$xvar]], .data[[input$yvar]], color = Cluster)) +
      geom_point(alpha = 0.6, size = 1.8) +
      scale_color_viridis_d() +
      labs(title = "Sebaran Data per Klaster (data terstandardisasi)") +
      theme_minimal(base_size = 14)
  })

  # ---- profil ----
  output$tbl_profile_num <- renderTable({
    f <- fit()
    aggregate(f$data[f$p$num_cols], by = list(Cluster = f$data$Cluster), FUN = mean)
  }, digits = 2)

  output$catvar_ui <- renderUI({
    f <- fit()
    choices <- c(f$p$cat_cols, if (!is.null(f$p$target)) f$p$target)
    selectInput("catvar", "Variabel kategorik untuk dibandingkan antar klaster",
                choices = choices, selected = if (!is.null(f$p$target)) f$p$target else choices[1])
  })

  output$cat_plot <- renderPlot({
    f <- fit(); req(input$catvar)
    d <- f$data
    d[[input$catvar]] <- as.factor(d[[input$catvar]])
    ggplot(d, aes(Cluster, fill = .data[[input$catvar]])) +
      geom_bar(position = "fill") +
      scale_y_continuous(labels = scales::percent) +
      labs(y = "Proporsi", fill = input$catvar,
           title = paste("Komposisi", input$catvar, "per klaster")) +
      theme_minimal(base_size = 14)
  })

  # ---- download ----
  output$dl <- downloadHandler(
    filename = function() "hasil_kprototypes.csv",
    content = function(file) write.csv(fit()$data, file, row.names = FALSE)
  )
}

shinyApp(ui, server)
