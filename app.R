# =====================================================================
#  Who Is the Youngest and Richest?  -  Forbes Billionaires 2022 Explorer
#  Assignment 3: Shiny Data App
#  (한글이 깨져 보이면 RStudio: File > Reopen with Encoding > UTF-8)
# =====================================================================

library(shiny)
library(dplyr)
library(ggplot2)

# ---------------------------------------------------------------------
# 0. 데이터 불러오기와 공통 설정
# ---------------------------------------------------------------------
# forbes_clean.csv : 원본(forbes_richman.csv)에서 순자산 "$219 B" -> 219 (숫자)로 바꾸고
#                    빈 행을 제거한 뒤 UTF-8로 저장한 파일 (한 행 = 억만장자 1인 또는 1가구)
forbes <- read.csv("forbes_clean.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
forbes <- forbes %>% filter(!is.na(NetWorth), !is.na(Country), !is.na(Industry))

countries_by_n <- names(sort(table(forbes$Country), decreasing = TRUE))  # 인원 많은 순
industries_all <- sort(unique(forbes$Industry))
age_full       <- range(forbes$Age, na.rm = TRUE)                        # 나이 전체 범위

# 앱 전체에서 쓰는 색상 (일관성)
COL <- list(emerald = "#0B3D2E", gold = "#C9A227", sage = "#5C8A77",
            mist = "#9BB8AB", terra = "#B5533C", ink = "#1B2B26", gray = "#6B7A74")

theme_app <- theme_minimal(base_size = 15) +
  theme(
    plot.title       = element_text(face = "bold", color = COL$emerald, size = 18),
    plot.subtitle    = element_text(color = COL$gray, size = 13),
    axis.title       = element_text(color = COL$ink),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )

var_label <- function(v) {
  if (v == "Age") "Age (years)" else "Net worth ($ billion)"
}

# 상위 k개 범주만 남기고 나머지는 "Other"로 묶는 함수 (산점도 색상용)
lump_top <- function(x, k = 6) {
  top <- names(sort(table(x), decreasing = TRUE))[seq_len(min(k, length(unique(x))))]
  ifelse(x %in% top, x, "Other")
}

# ---------------------------------------------------------------------
# 1. UI
# ---------------------------------------------------------------------
ui <- navbarPage(
  title = "Who Is the Youngest and Richest? | Forbes Billionaires 2022",
  id = "main_tab",

  header = tags$head(tags$style(HTML("
    body { color: #1B2B26; }
    .navbar-default { background-color: #0B3D2E; border: none; }
    .navbar-default .navbar-brand { color: #FFFFFF; font-weight: bold; }
    .navbar-default .navbar-nav > li > a { color: #DDE5E0; }
    .navbar-default .navbar-nav > .active > a,
    .navbar-default .navbar-nav > .active > a:hover { background-color: #C9A227; color: #0B3D2E; font-weight: bold; }
    h3 { color: #0B3D2E; font-weight: bold; }
    .card  { background: #EEF3F0; border-radius: 8px; padding: 14px 18px; margin-bottom: 14px; }
    .stat  { font-size: 30px; font-weight: bold; color: #0B3D2E; line-height: 1.1; }
    .stat-label { color: #6B7A74; }
    .question { background: #0B3D2E; color: #FFFFFF; border-radius: 8px; padding: 16px 22px; font-size: 20px; font-weight: bold; margin-bottom: 14px; }
    .question small { color: #C9A227; font-size: 14px; }
    .note  { color: #6B7A74; font-size: 13px; }
    .finding { border-left: 5px solid #C9A227; background: #EEF3F0; padding: 10px 16px; margin-bottom: 12px; }
  "))),

  # ================= Tab 1. About Data =================
  tabPanel(
    "About Data",
    fluidRow(
      column(12, h3("이 앱은 어떤 데이터를 다루나요?"),
             p("포브스(Forbes)가 2022년에 발표한 ", strong("세계 억만장자 명단"),
               "입니다 (Kaggle에서 내려받은 자료). ",
               "한 행(row)은 ", strong("억만장자 1명 또는 재산을 함께 가진 1가구"),
               "(예: 'Bernard Arnault & family')를 뜻합니다."))
    ),
    fluidRow(
      column(3, div(class = "card", div(class = "stat", textOutput("n_rows", inline = TRUE)),
                    div(class = "stat-label", "억만장자(행) 수"))),
      column(3, div(class = "card", div(class = "stat", textOutput("n_countries", inline = TRUE)),
                    div(class = "stat-label", "등재된 국가 수"))),
      column(3, div(class = "card", div(class = "stat", textOutput("n_industries", inline = TRUE)),
                    div(class = "stat-label", "산업군 수"))),
      column(3, div(class = "card", div(class = "stat", textOutput("n_age_na", inline = TRUE)),
                    div(class = "stat-label", "나이 결측 (나이 계산에서 제외)")))
    ),
    fluidRow(
      column(6,
             h3("주요 변수"),
             tags$table(class = "table table-condensed",
                        tags$thead(tags$tr(tags$th("변수"), tags$th("의미"))),
                        tags$tbody(
                          tags$tr(tags$td("NetWorth"), tags$td("순자산 (단위: 10억 달러, $B)")),
                          tags$tr(tags$td("Age"),      tags$td("나이 (만)")),
                          tags$tr(tags$td("Country"),  tags$td("국적 (소속 국가)")),
                          tags$tr(tags$td("Industry"), tags$td("재산의 원천이 되는 산업군")),
                          tags$tr(tags$td("Source"),   tags$td("재산의 원천 (회사 등)")),
                          tags$tr(tags$td("Rank"),     tags$td("순자산 순위"))
                        ))),
      column(6,
             h3("나의 데이터 분석 질문"),
             div(class = "question",
                 "억만장자가 일정 인원 이상인 국가 중, 어느 나라가 가장 젊고 부유한 부호 집단일까?",
                 br(), tags$small("부 = 1인당 순자산, 젊음 = 나이  →  My Analysis 탭에서 직접 확인하세요")),
             h3("앱 사용 방법"),
             tags$ol(
               tags$li(strong("Explore Data"), ": 국가·산업·나이·순자산 조건으로 데이터를 걸러 보며 분포, 비교, 관계를 탐색"),
               tags$li(strong("My Analysis"), ": 최소 인원·통계량·산업을 바꿔 가며 국가별 부(富)와 나이를 비교"),
               tags$li(strong("Key Findings"), ": 분석에서 발견한 핵심 결과 확인")
             ))
    ),
    fluidRow(
      column(12, h3("데이터 미리보기"), tableOutput("preview"))
    )
  ),

  # ================= Tab 2. Explore Data =================
  tabPanel(
    "Explore Data",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("① 데이터 필터"),
        selectizeInput("country", "국가 (비우면 전체)", choices = countries_by_n, multiple = TRUE,
                       options = list(placeholder = "전체 국가")),
        selectizeInput("industry", "산업군 (비우면 전체)", choices = industries_all, multiple = TRUE,
                       options = list(placeholder = "전체 산업")),
        sliderInput("age", "나이 범위", min = age_full[1], max = age_full[2],
                    value = age_full, step = 1),
        sliderInput("nw_min", "최소 순자산 ($B)", min = 1, max = 50, value = 1, step = 1),
        hr(),
        h4("② 그래프 설정"),
        radioButtons("var", "분석할 변수",
                     choices = c("나이 (Age)" = "Age", "순자산 (Net Worth)" = "NetWorth")),
        conditionalPanel(
          "input.var == 'NetWorth'",
          checkboxInput("log", "순자산 로그 스케일 (몇몇 초거부 때문에 치우친 분포 보기)", value = FALSE)
        ),
        conditionalPanel(
          "input.explore_tab == 'dist'",
          sliderInput("bins", "막대 개수 (bins)", min = 5, max = 60, value = 25)
        ),
        conditionalPanel(
          "input.explore_tab == 'group'",
          radioButtons("group_by", "비교할 그룹", choices = c("국가" = "Country", "산업군" = "Industry"),
                       inline = TRUE),
          sliderInput("top_n", "표시할 그룹 수 (인원 많은 순)", min = 3, max = 15, value = 8)
        ),
        conditionalPanel(
          "input.explore_tab == 'rel'",
          selectInput("color_by", "색으로 구분",
                      choices = c("구분 없음" = "none", "산업군" = "Industry", "국가" = "Country")),
          checkboxInput("smooth", "추세선(선형) 표시", value = FALSE)
        ),
        conditionalPanel(
          "input.explore_tab == 'share'",
          radioButtons("share_type", "표시 방식",
                       choices = c("비율 (%)" = "pct", "인원 수" = "n"), inline = TRUE),
          sliderInput("top_ind", "표시할 산업 수", min = 5, max = 18, value = 10)
        ),
        hr(),
        textOutput("n_selected")
      ),
      mainPanel(
        width = 9,
        tabsetPanel(
          id = "explore_tab",
          tabPanel("① 분포", value = "dist", br(),
                   plotOutput("p_dist", height = "460px"),
                   div(class = "note", textOutput("t_dist"))),
          tabPanel("② 그룹 비교", value = "group", br(),
                   plotOutput("p_group", height = "460px"),
                   div(class = "note", "박스 = 가운데 50% 범위, 굵은 선 = 중앙값, 점 = 이상치")),
          tabPanel("③ 관계", value = "rel", br(),
                   plotOutput("p_rel", height = "460px"),
                   div(class = "note", "점 하나 = 억만장자 1명(가구). 나이가 많을수록 순자산도 클까요?")),
          tabPanel("④ 산업 구성", value = "share", br(),
                   plotOutput("p_share", height = "460px"),
                   div(class = "note", "선택한 조건의 억만장자가 어떤 산업에 많이 종사하는지 보여줍니다."))
        )
      )
    )
  ),

  # ================= Tab 3. My Analysis =================
  tabPanel(
    "My Analysis",
    fluidRow(
      column(12,
             div(class = "question",
                 "억만장자 N명 이상인 국가 중, 어느 나라가 가장 젊고 부유한 부호 집단일까?",
                 br(), tags$small("아래 조건을 바꾸면 세 그래프와 요약이 함께 바뀝니다.")))
    ),
    fluidRow(
      column(3,
             wellPanel(
               sliderInput("min_n", "국가별 최소 억만장자 수 (N)", min = 10, max = 200, value = 50, step = 5),
               radioButtons("wealth_stat", "부(富)의 지표",
                            choices = c("평균 순자산" = "mean", "중앙값 순자산" = "median")),
               radioButtons("age_stat", "나이의 지표",
                            choices = c("중위 나이" = "median", "평균 나이" = "mean")),
               selectInput("a_industry", "산업군", choices = c("전체 산업" = "All", industries_all)),
               selectInput("highlight", "강조할 국가",
                           choices = c("(선택 안 함)" = "none", setNames(countries_by_n, countries_by_n))),
               div(class = "note", "산업을 하나 고르면 국가별 인원이 줄어듭니다. 국가가 안 보이면 N을 낮춰 보세요.")
             ),
             div(class = "card", uiOutput("summary_box"))
      ),
      column(9,
             tabsetPanel(
               id = "analysis_tab",
               tabPanel("⑤ 부(富)의 비교", br(), plotOutput("p_wealth", height = "460px")),
               tabPanel("⑥ 나이의 비교", br(), plotOutput("p_age", height = "460px")),
               tabPanel("⑦ 젊음 × 부(富)", br(), plotOutput("p_map", height = "460px"),
                        div(class = "note", "왼쪽 위에 있을수록 '더 젊고 더 부유'합니다. 점선은 표시된 국가들의 평균 위치입니다.")),
               tabPanel("표로 보기", br(), tableOutput("t_country"))
             )
      )
    )
  ),

  # ================= Tab 4. Key Findings =================
  tabPanel(
    "Key Findings",
    fluidRow(
      column(10, offset = 1,
             h3("분석을 통해 발견한 것"),
             div(class = "finding",
                 strong("1. 억만장자는 대부분 중장년층이다."), br(),
                 "전체 평균 나이는 64.3세이고, 50~80세 구간에 약 74%가 몰려 있습니다. 40세 미만은 79명(약 3%)뿐입니다.",
                 br(), span(class = "note", "→ Explore Data > ① 분포에서 '나이'를 선택해 확인")),
             div(class = "finding",
                 strong("2. 억만장자는 몇몇 산업에 집중되어 있다."), br(),
                 "금융·투자 14.6%, 기술 12.9%, 제조업 12.9%, 패션·유통 9.3%, 헬스케어 8.1%로 상위 5개 산업이 약 58%입니다. ",
                 "그런데 국가마다 주력 산업이 다릅니다(중국은 제조업 약 29%, 미국은 금융·투자 약 27%).",
                 br(), span(class = "note", "→ Explore Data > ④ 산업 구성에서 국가를 바꿔 가며 확인")),
             div(class = "finding",
                 strong("3. 가장 부유한 집단은 미국이다 (평균 순자산 기준)."), br(),
                 "억만장자 50명 이상인 9개 국가 중 미국이 6.56($B)로 1위, 브라질이 3.11로 가장 낮습니다. ",
                 "중국은 억만장자 수가 509명으로 미국(689명) 다음이지만 평균 순자산은 3.60으로 8위입니다. ",
                 "즉, 억만장자가 많다고 1인당 부가 큰 것은 아닙니다.",
                 br(), span(class = "note", "→ My Analysis > ⑤ 부(富)의 비교 (N = 50)")),
             div(class = "finding",
                 strong("4. 가장 젊은 집단은 중국과 러시아다 (중위 나이 57세)."), br(),
                 "가장 높은 이탈리아(72세)와는 15세 차이입니다. 억만장자가 500명이 넘는 큰 집단 중에서는 중국이 가장 젊습니다.",
                 br(), span(class = "note", "→ My Analysis > ⑥ 나이의 비교")),
             div(class = "finding",
                 strong("5. 젊음과 부유함을 동시에 가진 나라는 없었다."), br(),
                 "미국은 가장 부유하지만 젊지 않고, 중국은 가장 젊지만 평균 순자산은 낮습니다.",
                 br(), span(class = "note", "→ My Analysis > ⑦ 젊음 × 부(富)")),
             div(class = "finding",
                 strong("6. 평균은 초거부에 크게 좌우된다."), br(),
                 "전체 평균 순자산은 4.76인데 중앙값은 2.3입니다. '중앙값 순자산'으로 바꾸면 미국(3.0)과 홍콩(3.1)이 거의 같아져 미국의 우위가 줄어듭니다.",
                 br(), span(class = "note", "→ My Analysis에서 '부(富)의 지표'를 중앙값으로 바꿔 확인")),
             h3("한계"),
             tags$ul(
               tags$li("2022년 한 시점의 자료입니다."),
               tags$li("국가 간 차이의 원인(산업 구성, 자수성가·상속 여부 등)은 이 앱만으로 설명할 수 없습니다."),
               tags$li("산업군을 고르면 국가별 인원이 적어져 해석에 주의가 필요합니다.")
             ))
    )
  )
)

# ---------------------------------------------------------------------
# 2. Server
# ---------------------------------------------------------------------
server <- function(input, output, session) {

  # ----- About Data : 요약 숫자와 미리보기 -----
  output$n_rows       <- renderText(format(nrow(forbes), big.mark = ","))
  output$n_countries  <- renderText(length(unique(forbes$Country)))
  output$n_industries <- renderText(length(unique(forbes$Industry)))
  output$n_age_na     <- renderText(sum(is.na(forbes$Age)))
  output$preview      <- renderTable(
    head(forbes[, c("Rank", "Name", "NetWorth", "Age", "Country", "Industry")], 6),
    digits = 1
  )

  # ----- Explore Data : 사용자가 고른 필터를 적용한 데이터 (reactive) -----
  filtered <- reactive({
    d <- forbes
    if (length(input$country) > 0)  d <- d %>% filter(Country %in% input$country)
    if (length(input$industry) > 0) d <- d %>% filter(Industry %in% input$industry)
    d <- d %>% filter(NetWorth >= input$nw_min)
    # 나이 슬라이더를 전체 범위에서 움직였을 때만 나이 필터 적용 (결측 나이 보존)
    if (!all(input$age == age_full)) {
      d <- d %>% filter(!is.na(Age), Age >= input$age[1], Age <= input$age[2])
    }
    d
  })

  output$n_selected <- renderText(paste0("선택된 억만장자: ", format(nrow(filtered()), big.mark = ","), "명"))

  # ① 분포 (histogram)
  output$p_dist <- renderPlot({
    d <- filtered()
    v <- input$var
    d <- d[!is.na(d[[v]]), ]
    validate(need(nrow(d) > 0, "조건에 맞는 데이터가 없습니다. 필터를 완화해 보세요."))
    med <- median(d[[v]])
    p <- ggplot(d, aes(x = .data[[v]])) +
      geom_histogram(bins = input$bins, fill = COL$sage, color = "white") +
      geom_vline(xintercept = med, color = COL$gold, linewidth = 1.2, linetype = "dashed") +
      labs(title = paste("Distribution of", var_label(v)),
           subtitle = paste0("n = ", nrow(d), "  |  dashed line = median (", round(med, 1), ")"),
           x = var_label(v), y = "Number of billionaires") +
      theme_app
    if (v == "NetWorth" && isTRUE(input$log)) p <- p + scale_x_log10()
    p
  })

  output$t_dist <- renderText({
    d <- filtered()
    v <- input$var
    x <- d[[v]][!is.na(d[[v]])]
    if (length(x) == 0) return("")
    paste0("요약: 평균 ", round(mean(x), 1), ", 중앙값 ", round(median(x), 1),
           ", 최소 ", round(min(x), 1), ", 최대 ", round(max(x), 1))
  })

  # ② 그룹 비교 (boxplot)
  output$p_group <- renderPlot({
    d <- filtered()
    v <- input$var
    g <- input$group_by
    d <- d[!is.na(d[[v]]), ]
    validate(need(nrow(d) > 0, "조건에 맞는 데이터가 없습니다. 필터를 완화해 보세요."))
    d$grp <- d[[g]]
    top_groups <- names(sort(table(d$grp), decreasing = TRUE))
    top_groups <- top_groups[seq_len(min(input$top_n, length(top_groups)))]
    d <- d %>% filter(grp %in% top_groups)
    ord <- d %>% group_by(grp) %>% summarize(m = median(.data[[v]]), .groups = "drop") %>% arrange(m)
    d$grp <- factor(d$grp, levels = ord$grp)
    p <- ggplot(d, aes(x = grp, y = .data[[v]])) +
      geom_boxplot(fill = COL$mist, color = COL$emerald, outlier.alpha = 0.4) +
      coord_flip() +
      labs(title = paste(var_label(v), "by", ifelse(g == "Country", "Country", "Industry")),
           subtitle = paste0("Top ", length(top_groups), " groups by number of billionaires, sorted by median"),
           x = ifelse(g == "Country", "Country", "Industry"), y = var_label(v)) +
      theme_app
    if (v == "NetWorth" && isTRUE(input$log)) p <- p + scale_y_log10()
    p
  })

  # ③ 관계 (scatterplot: Age vs Net worth)
  output$p_rel <- renderPlot({
    d <- filtered()
    d <- d[!is.na(d$Age), ]
    validate(need(nrow(d) > 1, "조건에 맞는 데이터가 없습니다. 필터를 완화해 보세요."))
    use_log <- (input$var == "NetWorth") && isTRUE(input$log)
    p <- ggplot(d, aes(x = Age, y = NetWorth))
    if (input$color_by == "none") {
      p <- p + geom_point(color = COL$sage, alpha = 0.55, size = 2)
    } else {
      d$grp <- lump_top(d[[input$color_by]], 6)
      p <- ggplot(d, aes(x = Age, y = NetWorth, color = grp)) +
        geom_point(alpha = 0.6, size = 2) +
        labs(color = input$color_by) +
        guides(color = guide_legend(nrow = 2, override.aes = list(alpha = 1)))
    }
    if (isTRUE(input$smooth)) {
      p <- p + geom_smooth(aes(group = 1), method = "lm", formula = y ~ x,
                           se = FALSE, color = "black", linewidth = 1)
    }
    p <- p + labs(title = "Age vs. Net worth",
                  subtitle = paste0("n = ", nrow(d), " billionaires with known age"),
                  x = "Age (years)", y = "Net worth ($ billion)") +
      theme_app
    if (use_log) p <- p + scale_y_log10()
    p
  })

  # ④ 산업 구성 (bar chart)
  output$p_share <- renderPlot({
    d <- filtered()
    validate(need(nrow(d) > 0, "조건에 맞는 데이터가 없습니다. 필터를 완화해 보세요."))
    tab <- d %>% count(Industry, sort = TRUE) %>%
      mutate(pct = n / sum(n) * 100) %>%
      slice_head(n = input$top_ind)
    ycol <- ifelse(input$share_type == "pct", "pct", "n")
    tab$val <- tab[[ycol]]
    tab$label <- if (input$share_type == "pct") sprintf("%.1f%%", tab$val) else as.character(tab$val)
    tab$Industry <- reorder(tab$Industry, tab$val)
    ggplot(tab, aes(x = Industry, y = val)) +
      geom_col(fill = COL$gold) +
      geom_text(aes(label = label),
                hjust = -0.15, size = 4.5, color = COL$ink) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(title = "Which industries do billionaires come from?",
           subtitle = paste0("Top ", nrow(tab), " industries among ", nrow(d), " selected billionaires"),
           x = "Industry",
           y = ifelse(input$share_type == "pct", "Share of billionaires (%)", "Number of billionaires")) +
      theme_app
  })

  # ----- My Analysis : 국가별 요약표 (reactive) -----
  country_summary <- reactive({
    d <- forbes
    if (input$a_industry != "All") d <- d %>% filter(Industry == input$a_industry)
    wf <- if (input$wealth_stat == "mean") mean else median
    af <- if (input$age_stat == "mean") mean else median
    d %>%
      group_by(Country) %>%
      summarize(n = n(), wealth = wf(NetWorth), age = af(Age, na.rm = TRUE), .groups = "drop") %>%
      filter(n >= input$min_n, !is.na(age))
  })

  wealth_lab <- reactive(ifelse(input$wealth_stat == "mean", "Mean", "Median"))
  age_lab    <- reactive(ifelse(input$age_stat == "mean", "Mean", "Median"))
  ind_lab    <- reactive(ifelse(input$a_industry == "All", "all industries", input$a_industry))
  no_data_msg <- "조건을 만족하는 국가가 없습니다. 최소 억만장자 수(N)를 낮추거나 산업을 '전체'로 바꿔 보세요."

  # 요약 박스 (조건에 따라 자동으로 바뀌는 해석)
  output$summary_box <- renderUI({
    d <- country_summary()
    if (nrow(d) == 0) return(tags$p(no_data_msg))
    rich  <- d %>% filter(wealth == max(wealth))
    young <- d %>% filter(age == min(age))
    both  <- any(rich$Country %in% young$Country)
    tagList(
      tags$p(strong(nrow(d)), "개 국가가 조건을 만족합니다."),
      tags$p("가장 부유한 집단: ", strong(paste(rich$Country, collapse = ", ")),
             sprintf(" (%.2f $B)", rich$wealth[1])),
      tags$p("가장 젊은 집단: ", strong(paste(young$Country, collapse = ", ")),
             sprintf(" (%.1f세)", young$age[1])),
      tags$p(strong(ifelse(both, "→ 두 조건을 모두 만족하는 국가가 있습니다.",
                           "→ 두 조건을 동시에 만족하는 국가는 없습니다.")))
    )
  })

  # 막대 색: 1위(gold), 강조 국가(terra), 나머지(sage)
  bar_plot <- function(d, value_col, top_is_max, title, subtitle, ylab, fmt = "%.2f") {
    d$value <- d[[value_col]]
    top_val <- if (top_is_max) max(d$value) else min(d$value)
    d$grp <- ifelse(d$Country == input$highlight, "Selected",
                    ifelse(d$value == top_val, "Top", "Other"))
    d$Country <- reorder(d$Country, if (top_is_max) d$value else -d$value)
    ggplot(d, aes(x = Country, y = value, fill = grp)) +
      geom_col() +
      geom_text(aes(label = sprintf(fmt, value)), hjust = -0.15, size = 4.5, color = COL$ink) +
      coord_flip() +
      scale_fill_manual(values = c(Top = COL$gold, Selected = COL$terra, Other = COL$sage), guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(title = title, subtitle = subtitle, x = "Country", y = ylab) +
      theme_app
  }

  # ⑤ 부(富)의 비교
  output$p_wealth <- renderPlot({
    d <- country_summary()
    validate(need(nrow(d) > 0, no_data_msg))
    bar_plot(d, "wealth", TRUE,
             paste(wealth_lab(), "net worth by country"),
             paste0("Countries with at least ", input$min_n, " billionaires (", ind_lab(),
                    ")  |  gold = highest, orange = selected"),
             "Net worth ($ billion)")
  })

  # ⑥ 나이의 비교
  output$p_age <- renderPlot({
    d <- country_summary()
    validate(need(nrow(d) > 0, no_data_msg))
    bar_plot(d, "age", FALSE,
             paste(age_lab(), "age by country"),
             paste0("Countries with at least ", input$min_n, " billionaires (", ind_lab(),
                    ")  |  gold = youngest, orange = selected"),
             "Age (years)", fmt = "%.1f")
  })

  # ⑦ 젊음 x 부(富) (scatterplot, 점 크기 = 억만장자 수)
  output$p_map <- renderPlot({
    d <- country_summary()
    validate(need(nrow(d) > 0, no_data_msg))
    d$sel <- ifelse(d$Country == input$highlight, "Selected", "Other")
    ggplot(d, aes(x = age, y = wealth)) +
      geom_vline(xintercept = mean(d$age), linetype = "dashed", color = COL$gray) +
      geom_hline(yintercept = mean(d$wealth), linetype = "dashed", color = COL$gray) +
      geom_point(aes(size = n, color = sel), alpha = 0.85) +
      geom_text(aes(label = Country), vjust = -1.4, size = 4.5, color = COL$ink, check_overlap = TRUE) +
      scale_color_manual(values = c(Selected = COL$terra, Other = COL$emerald), guide = "none") +
      scale_size_area(max_size = 16, name = "Number of billionaires") +
      scale_x_continuous(expand = expansion(mult = 0.12)) +
      scale_y_continuous(expand = expansion(mult = c(0.1, 0.15))) +
      labs(title = "Who is younger and richer?",
           subtitle = paste0(age_lab(), " age vs. ", tolower(wealth_lab()), " net worth (", ind_lab(), ")"),
           x = paste(age_lab(), "age (years)"),
           y = paste(wealth_lab(), "net worth ($ billion)")) +
      theme_app
  })

  # 표
  output$t_country <- renderTable({
    d <- country_summary() %>% arrange(desc(wealth))
    validate(need(nrow(d) > 0, no_data_msg))
    data.frame(Country = d$Country,
               Billionaires = as.integer(d$n),
               NetWorth = round(d$wealth, 2),
               Age = round(d$age, 1),
               stringsAsFactors = FALSE)
  }, digits = 2)
}

shinyApp(ui, server)
