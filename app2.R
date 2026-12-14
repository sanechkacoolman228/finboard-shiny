# app.R — FinBoard: калькулятор сложного процента + трекер расходов
# Запуск в RStudio: открыть файл -> кнопка "Run App"

library(shiny)
library(ggplot2)
library(DT)
library(scales)

# ---------- КАЛЬКУЛЯТОР СЛОЖНОГО ПРОЦЕНТА ----------
compound_df <- function(principal, monthly, rate, years) {
  n <- years * 12
  r <- rate / 100 / 12
  bal <- numeric(n + 1); contrib <- numeric(n + 1)
  bal[1] <- principal; contrib[1] <- principal
  for (i in seq_len(n)) {
    bal[i + 1] <- bal[i] * (1 + r) + monthly
    contrib[i + 1] <- contrib[i] + monthly
  }
  data.frame(
    month = 0:n,
    year  = (0:n) / 12,
    balance  = bal,
    invested = contrib,
    growth   = bal - contrib
  )
}

# ---------- UI ----------
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background:#0a0e16; color:#e6edf7; font-family: system-ui, sans-serif; }
    .well, .form-group { background:transparent !important; }
    .nav-tabs > li > a { color:#8b9bb4; }
    .nav-tabs > li.active > a { background:#121828; color:#fff; border-color:#1f2937; }
    .nav-tabs { border-bottom:1px solid #1f2937; }
    .form-control, .selectize-input { background:#0b1120 !important; color:#e6edf7 !important; border:1px solid #1f2937 !important; }
    .btn-primary { background:linear-gradient(135deg,#6366f1,#22d3ee) !important; border:none !important; }
    h2 { font-weight:700; letter-spacing:-.02em; }
    .stat-box { background:#0b1120; border:1px solid #1f2937; border-radius:14px; padding:14px 16px; text-align:center; }
    .stat-box .k { font-size:11.5px; color:#8b9bb4; text-transform:uppercase; letter-spacing:.06em; }
    .stat-box .v { font-size:20px; font-weight:700; margin-top:6px; }
    .stat-box .v.acc { color:#22d3ee; }
    .stat-box .v.ok  { color:#34d399; }
    table.dataTable { color:#e6edf7 !important; }
    .dataTables_wrapper { color:#8b9bb4; }
    .row { margin-bottom:12px; }
  "))),
  titlePanel("FinBoard"),
  tabsetPanel(
    # ---- Вкладка 1: калькулятор ----
    tabPanel("Калькулятор",
             sidebarLayout(
               sidebarPanel(width = 4,
                            numericInput("principal", "Стартовый капитал (€)", 10000, min = 0, step = 500),
                            numericInput("monthly", "Ежемесячный взнос (€)", 300, min = 0, step = 50),
                            numericInput("rate", "Годовая ставка (%)", 7, min = 0, max = 50, step = 0.1),
                            numericInput("years", "Горизонт (лет)", 20, min = 1, max = 50, step = 1),
                            br(),
                            helpText("Расчёт с ежемесячной капитализацией.")
               ),
               mainPanel(width = 8,
                         fluidRow(
                           column(4, div(class="stat-box", div(class="k","Вложено"), div(class="v", textOutput("inv")) )),
                           column(4, div(class="stat-box", div(class="k","Прирост"), div(class="v acc", textOutput("grow")) )),
                           column(4, div(class="stat-box", div(class="k","Итог"), div(class="v ok", textOutput("final")) ))
                         ),
                         br(),
                         plotOutput("growthPlot", height = 380)
               )
             )
    ),
    # ---- Вкладка 2: расходы ----
    tabPanel("Расходы",
             sidebarLayout(
               sidebarPanel(width = 4,
                            textInput("exp_name", "Описание", placeholder = "Кофе, такси..."),
                            selectInput("exp_cat", "Категория",
                                        c("Еда","Транспорт","Жильё","Развлечения","Здоровье","Прочее")),
                            numericInput("exp_amt", "Сумма (€)", 0, min = 0, step = 1),
                            actionButton("add_exp", "Добавить", class = "btn-primary"),
                            br(), br(),
                            downloadButton("dl_exp", "Скачать CSV")
               ),
               mainPanel(width = 8,
                         DTOutput("exp_table"),
                         br(),
                         div(class="stat-box", style="text-align:left;",
                             div(class="k","Итого расходов"), div(class="v", textOutput("exp_total"))),
                         br(),
                         plotOutput("exp_plot", height = 260)
               )
             )
    )
  )
)

# ---------- SERVER ----------
server <- function(input, output, session) {
  
  # --- калькулятор ---
  calc <- reactive({
    compound_df(input$principal, input$monthly, input$rate, input$years)
  })
  
  fmt <- function(x) paste0("€", format(round(x), big.mark = " "))
  
  output$inv   <- renderText(fmt(tail(calc()$invested, 1)))
  output$grow  <- renderText(fmt(tail(calc()$growth, 1)))
  output$final <- renderText(fmt(tail(calc()$balance, 1)))
  
  output$growthPlot <- renderPlot({
    d <- calc()
    ggplot(d, aes(x = year)) +
      geom_area(aes(y = invested), fill = "#6366f1", alpha = .35) +
      geom_area(aes(y = balance),  fill = "#22d3ee", alpha = .35) +
      geom_line(aes(y = balance),  color = "#22d3ee", linewidth = 1) +
      geom_line(aes(y = invested), color = "#6366f1", linewidth = 1) +
      scale_y_continuous(labels = label_number(prefix = "€", big.mark = " ")) +
      labs(x = "Год", y = "Баланс",
           title = "Рост капитала",
           subtitle = "Фиолетовый — вложено, голубой — итог") +
      theme_minimal(base_size = 14) +
      theme(
        plot.background  = element_rect(fill = "#121828", color = NA),
        panel.background = element_rect(fill = "#0b1120", color = NA),
        panel.grid.major = element_line(color = "#1f2937"),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#e6edf7"),
        axis.text = element_text(color = "#8b9bb4"),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "#8b9bb4")
      )
  })
  
  # --- расходы ---
  exps <- reactiveVal(data.frame(
    name = character(), cat = character(),
    amount = numeric(), date = as.Date(character()),
    stringsAsFactors = FALSE
  ))
  
  observeEvent(input$add_exp, {
    req(nzchar(input$exp_name), input$exp_amt > 0)
    new <- data.frame(
      name = input$exp_name,
      cat  = input$exp_cat,
      amount = input$exp_amt,
      date = Sys.Date(),
      stringsAsFactors = FALSE
    )
    exps(rbind(exps(), new))
    updateTextInput(session, "exp_name", value = "")
    updateNumericInput(session, "exp_amt", value = 0)
  })
  
  output$exp_table <- renderDT({
    datatable(exps(), options = list(pageLength = 8, dom = "tp"),
              rownames = FALSE, colnames = c("Описание","Категория","€","Дата"))
  })
  
  output$exp_total <- renderText({
    paste0("€", format(sum(exps()$amount), big.mark = " "))
  })
  
  output$exp_plot <- renderPlot({
    d <- exps()
    if (nrow(d) == 0)
      return(ggplot() + theme_void() +
               annotate("text", x = 0, y = 0, label = "Нет данных",
                        color = "#8b9bb4", size = 5))
    agg <- aggregate(amount ~ cat, data = d, FUN = sum)
    ggplot(agg, aes(x = reorder(cat, amount), y = amount, fill = cat)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_fill_manual(values = c("#6366f1","#22d3ee","#34d399",
                                   "#fbbf24","#f87171","#a78bfa")) +
      scale_y_continuous(labels = label_number(prefix = "€")) +
      labs(x = NULL, y = NULL, title = "Расходы по категориям") +
      theme_minimal(base_size = 13) +
      theme(
        plot.background  = element_rect(fill = "#121828", color = NA),
        panel.background = element_rect(fill = "#0b1120", color = NA),
        panel.grid.major = element_line(color = "#1f2937"),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#e6edf7"),
        axis.text = element_text(color = "#8b9bb4"),
        plot.title = element_text(face = "bold")
      )
  })
  
  output$dl_exp <- downloadHandler(
    filename = function() paste0("expenses_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(exps(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)