# app.R -- Табель учета рабочего времени подразделения (R + Shiny)

library(shiny)
library(DT)
library(lubridate)
library(readxl)
library(openxlsx)
library(xml2)
library(zip)

source("R/core.R", encoding = "UTF-8")
source("R/template.R", encoding = "UTF-8")
source("R/xlsx_xml.R", encoding = "UTF-8")

DATA_DIR   <- "data"
STAFF_FILE <- file.path(DATA_DIR, "staff.csv")
DB_FILE    <- file.path(DATA_DIR, "timesheets.rds")
BASE_FILE  <- "samples/base_template.xlsx"
dir.create(DATA_DIR, showWarnings = FALSE)

MONTHS_RU <- c("Январь", "Февраль", "Март", "Апрель", "Май", "Июнь",
               "Июль", "Август", "Сентябрь", "Октябрь", "Ноябрь", "Декабрь")

BASE_TPL <- parse_template(BASE_FILE)

load_staff <- function() if (file.exists(STAFF_FILE)) read_staff(STAFF_FILE) else seed_staff()
load_db    <- function() if (file.exists(DB_FILE)) readRDS(DB_FILE) else list()

APP_CSS <- "
  body { background:#ffffff; color:#222; font-family: Arial, Helvetica, sans-serif; font-size:14px; }
  .navbar-default { background:#2c3e50; border:none; border-radius:0; }
  .navbar-default .navbar-brand { color:#ffffff !important; font-weight:bold; }
  .navbar-default .navbar-nav > li > a { color:#dfe6ea !important; }
  .navbar-default .navbar-nav > .active > a { background:#4a6378 !important; color:#ffffff !important; }
  .container-fluid { padding:16px 20px; }
  h3 { font-size:18px; font-weight:bold; margin:6px 0 10px 0; }
  h4 { font-size:15px; font-weight:bold; margin:14px 0 6px 0; }
  .btn { margin:0 6px 8px 0; border-radius:3px; }
  .btn-default { background:#ffffff; color:#2c3e50; border:1px solid #2c3e50; }
  .btn-default:hover { background:#2c3e50; color:#ffffff; }
  .note { color:#555; font-size:13px; margin-bottom:8px; }
  .ok { color:#1e6b3a; } .bad { color:#a32020; }
  .sched-grid { display:grid; grid-template-columns: repeat(4, 1fr); gap:6px; }
  .sched-grid .form-group { margin-bottom:4px; }
  .block { border-top:1px solid #d9d9d9; padding-top:10px; margin-top:12px; }
"

ui <- navbarPage(
  title = "Табель УРВ",
  windowTitle = "Табель учета рабочего времени",
  header = tags$head(tags$style(HTML(APP_CSS))),

  tabPanel("1. Состав подразделения",
    h3("Текущий состав"),
    DTOutput("staff_tbl"),
    p(class = "note", "Двойной щелчок по ячейке: правка ФИО, должности, графика (Ч,ММ или В) и отпусков (dd.mm-dd.mm)."),
    div(class = "block",
      h4("Увольнение (перевод)"),
      fluidRow(
        column(5, selectInput("dismiss_who", "Сотрудник", choices = NULL)),
        column(4, dateInput("dismiss_date", "Последний день работы", format = "dd.mm.yyyy", language = "ru", value = Sys.Date())),
        column(3, br(), actionButton("btn_dismiss", "Оформить увольнение"))
      )
    ),
    div(class = "block",
      h4("Прием нового сотрудника"),
      fluidRow(
        column(4, textInput("new_fio", "ФИО")),
        column(4, textInput("new_pos", "Должность / ставка")),
        column(4, dateInput("new_hire", "Дата приема", format = "dd.mm.yyyy", language = "ru", value = Sys.Date()))
      ),
      tags$label("Расписание по дням недели (Ч,ММ или В)"),
      div(class = "sched-grid",
          lapply(1:7, function(k) textInput(paste0("new_s", k), WEEKDAY_NAMES[k],
                                            value = if (k <= 5) "8,00" else "В"))),
      textInput("new_vac", "Отпуска за год (dd.mm-dd.mm, dd.mm-dd.mm)", placeholder = "10.05-23.05, 05.10-18.10"),
      actionButton("btn_add", "Добавить в состав")
    )
  ),

  tabPanel("2. Редактирование и расчет табеля",
    fluidRow(
      column(3, selectInput("t2_month", "Месяц", choices = setNames(1:12, MONTHS_RU), selected = month(Sys.Date()))),
      column(2, numericInput("t2_year", "Год", value = year(Sys.Date()), min = 2000, max = 2100)),
      column(7, textInput("t2_hol", "Праздничные и нерабочие дни (dd.mm, dd.mm)", placeholder = "01.01, 02.01"))
    ),
    actionButton("t2_fill", "Заполнить по составу"),
    actionButton("t2_calc", "Рассчитать итоги"),
    actionButton("t2_check", "Проверить"),
    actionButton("t2_save", "Сохранить в БД"),
    downloadButton("t2_dl", "Скачать .xlsx"),
    downloadButton("t2_dl_hl", "Скачать с подсветкой ошибок"),
    uiOutput("t2_msg"),
    p(class = "note", "Ячейку можно поправить вручную: часы в верхней строке (Ч,ММ), коды Ф, В, О или пусто в нижней."),
    DTOutput("t2_tbl"),
    div(class = "block", h4("Расхождения"), DTOutput("t2_report"))
  ),

  tabPanel("3. БД табелей подразделения",
    h3("Сохраненные табели"),
    DTOutput("db_list"),
    actionButton("db_open", "Открыть выбранный"),
    actionButton("db_del", "Удалить выбранные"),
    downloadButton("db_dl", "Скачать выбранные"),
    p(class = "note", "Если ничего не выбрано, скачиваются все табели. Несколько табелей упаковываются в .zip."),
    uiOutput("db_msg"),
    div(class = "block",
      h4("Просмотр и правка"),
      DTOutput("db_tbl")
    )
  ),

  tabPanel("4. Обработка произвольного табеля",
    fileInput("up_file", "Табель (.xlsx, форма 0504421)", accept = ".xlsx"),
    p(class = "note", "Проверка и подсветка относятся к исходному файлу. «Рассчитать итоги» записывает в скачиваемый файл исправленные итоги, а желтым остаются ячейки, где в исходном файле были ошибки."),
    actionButton("up_calc", "Рассчитать итоги"),
    actionButton("up_check", "Проверить"),
    downloadButton("up_dl", "Скачать .xlsx"),
    downloadButton("up_dl_hl", "Скачать с подсветкой ошибок"),
    uiOutput("up_msg"),
    DTOutput("up_tbl"),
    div(class = "block", h4("Расхождения"), DTOutput("up_report"))
  ),

  tabPanel("5. Помощь",
    div(style = "max-width:860px;",
      h3("Инструкция пользователя"),
      h4("1. Состав подразделения"),
      p("Список сотрудников с графиком работы, отпусками и статусом. Здесь же прием нового сотрудника и увольнение (перевод). При увольнении все дни после последнего дня работы в табеле очищаются."),
      h4("2. Редактирование и расчет табеля"),
      p("«Заполнить по составу» строит табель выбранного месяца и года по составу. «Рассчитать итоги» пересчитывает итоги. «Проверить» сверяет итоги с расчетом программы. «Сохранить в БД» кладет табель в архив. Скачанный файл сохраняет оформление бланка, а ошибки выделяются желтым."),
      h4("3. БД табелей подразделения"),
      p("Архив сохраненных табелей. Выбранный табель открывается для просмотра и правки, его можно скачать или удалить."),
      h4("4. Обработка произвольного табеля"),
      p("Загрузите табель в формате .xlsx. Файл .xls предварительно пересохраните в .xlsx. Итоги можно рассчитать, проверить и скачать с подсветкой расхождений."),
      h4("Коды в ячейках дней"),
      tags$ul(
        tags$li(tags$b("Ф"), " — рабочий день (явка)."),
        tags$li(tags$b("В"), " — выходной день. В статистику не входит."),
        tags$li(tags$b("О"), " — отпуск."),
        tags$li(tags$b("Пусто"), " — сотрудник не состоял в трудовых отношениях. В итогах не учитывается.")
      ),
      h4("Формат времени"),
      p("Время вводится как Ч,ММ: часы, запятая (или точка), минуты. Например, 8,00 или 7,15. Часы и минуты суммируются отдельно, каждые 60 минут переходят в один час: 7,45 + 7,30 = 15,15."),
      h4("Формат отпусков"),
      p("dd.mm-dd.mm, несколько периодов через запятую: 10.05-23.05, 05.10-18.10. Пустое поле означает отсутствие отпуска."),
      h4("Приоритет заполнения дня"),
      p("Не состоял (пусто), затем отпуск (О), затем праздник (В), и только потом расписание (Ф или В).")
    )
  ),

  tabPanel("6. О программе / О разработчике",
    div(style = "max-width:860px;",
      h3("О программе"),
      p("Разработал: Глок А.А., студент группы ББ-407."),
      p(tags$b("Контакты: "), "@Mawshiro13"),
      h4("Использованные технологии"),
      tags$ul(
        tags$li("Язык R, фреймворк Shiny — интерфейс и серверная логика."),
        tags$li("DT — интерактивные таблицы с редактированием ячеек."),
        tags$li("readxl — чтение .xlsx и .xls, openxlsx — чтение бланка."),
        tags$li("xml2, zip — точечная запись значений и подсветки в .xlsx с сохранением оформления."),
        tags$li("lubridate — календарь, дни недели, високосный год.")
      )
    )
  )
)

server <- function(input, output, session) {

  staff <- reactiveVal(load_staff())
  db    <- reactiveVal(load_db())
  t2_doc <- reactiveVal(NULL)   # list(path, orig, cur)
  t4_doc <- reactiveVal(NULL)
  db_view <- reactiveVal(NULL)  # id открытого табеля

  notify_err <- function(msg) showNotification(msg, type = "error", duration = 8)

  observe({
    write_staff(staff(), STAFF_FILE)
    active <- staff()$fio[is.na(staff()$dismiss_date)]
    updateSelectInput(session, "dismiss_who", choices = active)
  })

  # ----- 1. состав -----

  output$staff_tbl <- renderDT({
    datatable(staff_view(staff()), rownames = FALSE, selection = "none",
              editable = list(target = "cell", disable = list(columns = c(2, 11))),
              options = list(pageLength = 15, scrollX = TRUE, ordering = FALSE))
  })

  observeEvent(input$staff_tbl_cell_edit, {
    info <- input$staff_tbl_cell_edit
    s <- staff(); i <- info$row; j <- info$col + 1
    val <- trimws(as.character(info$value))
    if (j == 1) {
      if (val == "") return(notify_err("ФИО не может быть пустым"))
      s$fio[i] <- val
    } else if (j == 2) {
      s$position[i] <- val
    } else if (j >= 4 && j <= 10) {
      if (!(val == "В" || valid_time(val))) return(notify_err("Расписание: нужно Ч,ММ или В"))
      s[[paste0("sched_", j - 3)]][i] <- val
    } else if (j == 11) {
      if (!is_valid_periods(val)) return(notify_err("Отпуска: формат dd.mm-dd.mm[, dd.mm-dd.mm]"))
      s$vacations[i] <- val
    } else return()
    staff(s)
  })

  observeEvent(input$btn_add, {
    fio <- trimws(input$new_fio)
    sched <- vapply(1:7, function(k) trimws(input[[paste0("new_s", k)]]), "")
    errs <- character()
    if (fio == "") errs <- c(errs, "укажите ФИО")
    bad <- which(!(sched == "В" | valid_time(sched)))
    if (length(bad)) errs <- c(errs, paste0("расписание: ", paste(WEEKDAY_NAMES[bad], collapse = ", "), " — Ч,ММ или В"))
    if (!is_valid_periods(input$new_vac)) errs <- c(errs, "отпуска: формат dd.mm-dd.mm[, dd.mm-dd.mm]")
    if (length(errs)) return(notify_err(paste("Ошибка:", paste(errs, collapse = "; "))))
    row <- new_staff_row(fio, trimws(input$new_pos), input$new_hire, sched, trimws(input$new_vac))
    staff(rbind(staff(), row))
    showNotification(paste("Добавлен в состав:", fio), type = "message")
  })

  observeEvent(input$btn_dismiss, {
    req(input$dismiss_who, input$dismiss_date)
    s <- staff()
    i <- which(s$fio == input$dismiss_who & is.na(s$dismiss_date))[1]
    if (is.na(i)) return()
    if (as.Date(input$dismiss_date) < s$hire_date[i]) return(notify_err("Дата увольнения раньше даты приема"))
    s$dismiss_date[i] <- as.Date(input$dismiss_date)
    staff(s)
    showNotification("Статус обновлен. Дни после увольнения очищаются в табеле.", type = "message")
  })

  # ----- общие функции для табелей (2, 3, 4) -----

  # таблица для редактирования: строки сотрудников (часы/коды), колонки дней и итогов
  doc_table <- function(cur) {
    nb <- nrow(cur$blocks)
    rows <- as.integer(unlist(lapply(seq_len(nb), function(b) c(cur$blocks$up[b], cur$blocks$low[b]))))
    cols <- c(cur$day_cols, cur$q1, cur$mon)
    nm <- vapply(seq_len(nb), function(b) {
      v <- trimws(cur$m[cur$blocks$up[b], cur$blocks$name_col[b]])
      if (nzchar(v)) v else "(пусто)"
    }, "")
    df <- data.frame("Сотрудник" = as.vector(rbind(nm, "")),
                     "Строка" = rep(c("часы", "коды"), nb), stringsAsFactors = FALSE, check.names = FALSE)
    heads <- c(as.character(seq_along(cur$day_cols)), "Итого 1-15", "Всего за месяц")
    for (k in seq_along(cols)) df[[heads[k]]] <- cur$m[rows, cols[k]]
    list(df = df, rows = rows, cols = cols)
  }

  # редактируемая таблица, правки пишутся в документ
  wire_editor <- function(tbl_id, get_doc, set_doc) {
    output[[tbl_id]] <- renderDT({
      doc <- get_doc(); req(doc)
      tv <- doc_table(doc$cur)
      datatable(tv$df, rownames = FALSE, selection = "none",
                editable = list(target = "cell", disable = list(columns = c(0, 1))),
                options = list(pageLength = 50, scrollX = TRUE, ordering = FALSE))
    })
    observeEvent(input[[paste0(tbl_id, "_cell_edit")]], {
      info <- input[[paste0(tbl_id, "_cell_edit")]]
      doc <- get_doc(); req(doc)
      j <- info$col + 1
      if (j < 3) return()
      tv <- doc_table(doc$cur)
      r <- tv$rows[info$row]; cc <- tv$cols[j - 2]
      val <- trimws(as.character(info$value))
      if (!(val == "" || val %in% c(CODE_PRESENT, CODE_DAYOFF, CODE_VACATION, CODE_NONE) || valid_time(val) ||
            (cc %in% c(doc$cur$q1, doc$cur$mon)))) {
        return(notify_err("Допустимо: Ч,ММ, Ф, В, О или пусто"))
      }
      doc$cur$m[r, cc] <- if (val == "") "" else val
      set_doc(doc)
    })
  }

  # выгрузка: исходный бланк + только измененные ячейки (оформление сохраняется)
  export_doc <- function(doc, file, hl = NULL) {
    d <- which(doc$orig$m != doc$cur$m, arr.ind = TRUE)
    vals <- if (nrow(d)) data.frame(row = d[, 1], col = d[, 2], value = doc$cur$m[d],
                                    stringsAsFactors = FALSE) else NULL
    xlsx_edit(doc$path, file, values = vals, hl = hl)
  }

  report_table <- function(rep) {
    datatable(rep, rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE, ordering = FALSE))
  }

  # ----- 2. редактирование и расчет табеля -----

  observeEvent(input$t2_fill, {
    s <- staff()
    if (!nrow(s)) return(notify_err("Состав пуст: сначала добавьте сотрудников"))
    cur <- tryCatch(fill_from_staff(BASE_TPL, s, input$t2_year, as.integer(input$t2_month), input$t2_hol),
                    error = function(e) { notify_err(conditionMessage(e)); NULL })
    if (is.null(cur)) return()
    t2_doc(list(path = BASE_FILE, orig = BASE_TPL, cur = cur))
  })

  wire_editor("t2_tbl", t2_doc, t2_doc)

  observeEvent(input$t2_calc, {
    d <- req(t2_doc())
    d$cur <- recalc_doc_blocks(d$cur, used_blocks(d$cur))
    t2_doc(d)
    showNotification("Итоги рассчитаны", type = "message")
  })

  t2_check_res <- eventReactive(input$t2_check, check_template(req(t2_doc())$cur))

  output$t2_msg <- renderUI({
    if (is.null(t2_doc())) return(p(class = "note", "Нажмите «Заполнить по составу», чтобы сформировать табель."))
    if (input$t2_check == 0) return(NULL)
    n <- nrow(t2_check_res()$report)
    if (n == 0) p(class = "ok", "Расхождений нет.") else p(class = "bad", paste("Найдено расхождений:", n))
  })

  output$t2_report <- renderDT(report_table(req(t2_check_res())$report))

  output$t2_dl <- downloadHandler(
    filename = function() sprintf("tabel_%d_%02d.xlsx", as.integer(input$t2_year), as.integer(input$t2_month)),
    content = function(file) export_doc(req(t2_doc()), file)
  )

  output$t2_dl_hl <- downloadHandler(
    filename = function() sprintf("tabel_%d_%02d_errors.xlsx", as.integer(input$t2_year), as.integer(input$t2_month)),
    content = function(file) {
      d <- req(t2_doc())
      export_doc(d, file, hl = check_template(d$cur)$hl)
    }
  )

  observeEvent(input$t2_save, {
    d <- req(t2_doc())
    id <- format(Sys.time(), "%Y%m%d%H%M%S%OS3")
    title <- sprintf("%s %d", MONTHS_RU[as.integer(input$t2_month)], as.integer(input$t2_year))
    all <- db()
    all[[id]] <- list(id = id, title = title, saved = format(Sys.time(), "%d.%m.%Y %H:%M"),
                      n = length(used_blocks(d$cur)), path = d$path, orig = d$orig, cur = d$cur)
    db(all)
    saveRDS(all, DB_FILE)
    showNotification(paste("Табель сохранен в БД:", title), type = "message")
  })

  # ----- 3. БД табелей -----

  output$db_list <- renderDT({
    d <- db()
    df <- if (!length(d)) data.frame(Табель = character(), Сохранен = character(), Сотрудников = integer(),
                                     stringsAsFactors = FALSE, check.names = FALSE) else
      data.frame(Табель = vapply(d, function(r) r$title, ""),
                 Сохранен = vapply(d, function(r) r$saved, ""),
                 Сотрудников = vapply(d, function(r) as.integer(r$n), 1L),
                 stringsAsFactors = FALSE, check.names = FALSE)
    datatable(df, rownames = FALSE, selection = "multiple", options = list(pageLength = 10, ordering = FALSE))
  })

  sel_ids <- function() {
    ids <- names(db())
    s <- input$db_list_rows_selected
    if (length(s)) ids[s] else ids
  }

  observeEvent(input$db_open, {
    ids <- names(db())[input$db_list_rows_selected]
    if (!length(ids)) return(notify_err("Выберите табель в списке"))
    db_view(ids[1])
  })

  observeEvent(input$db_del, {
    ids <- names(db())[input$db_list_rows_selected]
    if (!length(ids)) return(notify_err("Выберите табели для удаления"))
    all <- db(); all[ids] <- NULL
    db(all); saveRDS(all, DB_FILE)
    if (!is.null(db_view()) && db_view() %in% ids) db_view(NULL)
  })

  output$db_msg <- renderUI({
    if (is.null(db_view())) p(class = "note", "Табель не открыт. Выберите его в списке и нажмите «Открыть выбранный».")
    else p(class = "note", paste("Открыт:", db()[[db_view()]]$title))
  })

  db_doc <- function() { id <- db_view(); if (is.null(id) || is.null(db()[[id]])) NULL else db()[[id]] }
  wire_editor("db_tbl", db_doc, function(doc) {
    id <- db_view(); all <- db(); all[[id]]$cur <- doc$cur; db(all); saveRDS(all, DB_FILE)
  })

  output$db_dl <- downloadHandler(
    filename = function() {
      ids <- sel_ids()
      if (length(ids) == 1) paste0(gsub("[^[:alnum:] _-]", "_", db()[[ids]]$title), ".xlsx") else "tabeli.zip"
    },
    content = function(file) {
      ids <- sel_ids(); d <- db()
      if (!length(ids)) stop("Табелей в БД нет")
      if (length(ids) == 1) {
        export_doc(d[[ids]], file)
      } else {
        tmp <- tempfile("tabeli_"); dir.create(tmp)
        names_out <- character()
        for (id in ids) {
          nm <- paste0(gsub("[^[:alnum:] _-]", "_", d[[id]]$title), ".xlsx")
          export_doc(d[[id]], file.path(tmp, nm))
          names_out <- c(names_out, nm)
        }
        old <- setwd(tmp); on.exit(setwd(old))
        zip::zip(zipfile = file, files = names_out, recurse = FALSE)
      }
    }
  )

  # ----- 4. произвольный табель -----

  observeEvent(input$up_file, {
    tpl <- tryCatch(parse_template(input$up_file$datapath), error = function(e) {
      notify_err(paste("Не удалось разобрать табель:", conditionMessage(e))); NULL })
    if (is.null(tpl)) return()
    t4_doc(list(path = input$up_file$datapath, orig = tpl, cur = tpl))
  })

  output$up_msg <- renderUI({
    if (is.null(t4_doc())) return(p(class = "note", "Загрузите табель в формате .xlsx. Файл .xls предварительно пересохраните в .xlsx."))
    if (input$up_check == 0) return(p(class = "note", paste("Сотрудников в табеле:", nrow(t4_doc()$cur$blocks))))
    n <- nrow(t4_check_res()$report)
    if (n == 0) p(class = "ok", "Расхождений нет.") else p(class = "bad", paste("Найдено расхождений:", n))
  })

  observeEvent(input$up_calc, {
    d <- req(t4_doc())
    d$cur <- recalc_doc_blocks(d$cur, used_blocks(d$cur))
    t4_doc(d)
    showNotification("Итоги рассчитаны", type = "message")
  })

  wire_editor("up_tbl", t4_doc, t4_doc)

  t4_check_res <- eventReactive(input$up_check, check_template(req(t4_doc())$orig))
  output$up_report <- renderDT(report_table(req(t4_check_res())$report))

  output$up_dl <- downloadHandler(
    filename = function() paste0("tabel_", tools::file_path_sans_ext(input$up_file$name), "_fixed.xlsx"),
    content = function(file) export_doc(req(t4_doc()), file)
  )

  output$up_dl_hl <- downloadHandler(
    filename = function() paste0("tabel_", tools::file_path_sans_ext(input$up_file$name), "_errors.xlsx"),
    content = function(file) {
      d <- req(t4_doc())
      export_doc(d, file, hl = check_template(d$orig)$hl)
    }
  )
}

shinyApp(ui, server)
