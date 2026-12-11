# app.R -- Табель учета рабочего времени подразделения (R + Shiny)

library(shiny)
library(DT)
library(lubridate)
library(readxl)
library(openxlsx)
library(xml2)
library(zip)
library(base64enc)

# ---- R/core.R ----
# R/core.R -- расчетная логика табеля УРВ (без интерфейса Shiny)

library(lubridate)

WEEKDAY_NAMES <- c("Пн", "Вт", "Ср", "Чт", "Пт", "Сб", "Вс")

CODE_PRESENT  <- "Ф"   # явка
CODE_DAYOFF   <- "В"   # выходной
CODE_VACATION <- "О"   # отпуск
CODE_NONE     <- " "   # не состоял в трудовых отношениях

TOTAL_COLS <- c("Итого дней явок с 1 по 15",
                "Итого часов явок с 1 по 15",
                "Итого неявок с 1 по 15",
                "Всего дней явок за месяц",
                "Всего часов явок за месяц",
                "Всего неявок за месяц",
                "Статистика")
HOURS_COLS <- c("Итого часов явок с 1 по 15", "Всего часов явок за месяц")

STAFF_COLS <- c("fio", "position", "hire_date",
                paste0("sched_", 1:7), "vacations", "dismiss_date")

# ---------- время Ч,ММ ----------

valid_time <- function(x) {
  x <- trimws(as.character(x))
  !is.na(x) & grepl("^[0-9]+([,.][0-9]{1,2})?$", x)
}

# "7,15" -> 435 минут. Часы и минуты берутся раздельно, без десятичной арифметики.
parse_time <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(NA_integer_, length(x))
  ok <- valid_time(x)
  if (any(ok)) {
    parts <- strsplit(x[ok], "[,.]")
    h <- as.integer(vapply(parts, `[`, "", 1))
    m <- as.integer(vapply(parts, function(p) if (length(p) > 1) p[2] else "0", ""))
    res <- h * 60L + m
    res[m >= 60L] <- NA_integer_
    out[ok] <- res
  }
  out
}

# минуты -> строка Ч,ММ (минуты переносятся в часы)
fmt_hm <- function(mins) {
  mins <- as.integer(mins)
  sprintf("%d,%02d", mins %/% 60L, mins %% 60L)
}

# ---------- периоды дат dd.mm-dd.mm ----------

parse_ddmm <- function(x, year) as.Date(paste(year, x), format = "%Y %d.%m")

# "01.07-14.07, 10.05-23.05" -> data.frame(start, end)
parse_periods <- function(s, year) {
  empty <- data.frame(start = as.Date(character()), end = as.Date(character()))
  s <- trimws(as.character(s))
  if (is.na(s) || s == "") return(empty)
  parts <- trimws(strsplit(s, ",")[[1]])
  bad <- !grepl("^[0-9]{2}\\.[0-9]{2}-[0-9]{2}\\.[0-9]{2}$", parts)
  if (any(bad)) stop("Неверный формат отпуска: '", parts[bad][1], "'. Ожидается dd.mm-dd.mm")
  pieces <- strsplit(parts, "-")
  st <- parse_ddmm(vapply(pieces, `[`, "", 1), year)
  en <- parse_ddmm(vapply(pieces, `[`, "", 2), year)
  if (any(is.na(st) | is.na(en))) stop("Несуществующая дата в периоде отпуска (год ", year, ")")
  if (any(en < st)) stop("Дата окончания раньше даты начала отпуска")
  data.frame(start = st, end = en)
}

is_valid_periods <- function(s) {
  !is.null(tryCatch(parse_periods(s, 2028), error = function(e) NULL))
}

in_periods <- function(dates, p) {
  if (nrow(p) == 0) return(rep(FALSE, length(dates)))
  res <- rep(FALSE, length(dates))
  for (i in seq_len(nrow(p))) res <- res | (dates >= p$start[i] & dates <= p$end[i])
  res
}

# "01.01, 02.01" -> даты года
parse_holidays <- function(s, year) {
  s <- trimws(as.character(s))
  if (is.na(s) || s == "") return(as.Date(character()))
  parts <- trimws(strsplit(s, ",")[[1]])
  bad <- !grepl("^[0-9]{2}\\.[0-9]{2}$", parts)
  if (any(bad)) stop("Неверный формат праздника: '", parts[bad][1], "'. Ожидается dd.mm")
  d <- parse_ddmm(parts, year)
  if (any(is.na(d))) stop("Несуществующая дата праздника")
  d
}

# ---------- календарь и табель ----------

month_dates <- function(year, month) {
  first <- as.Date(sprintf("%d-%02d-01", year, month))
  seq(first, by = "day", length.out = days_in_month(first))
}

# Приоритет: не состоял (" ") -> отпуск (О) -> праздник (В) -> расписание (Ф / В)
build_timesheet <- function(staff, year, month, holidays = "") {
  dates <- month_dates(year, month)
  hol <- parse_holidays(holidays, year)
  n <- length(dates)
  codes <- matrix(CODE_NONE, nrow(staff), n)
  mins  <- matrix(0L, nrow(staff), n)
  wdi <- wday(dates, week_start = 1)

  for (i in seq_len(nrow(staff))) {
    e <- staff[i, ]
    vac <- in_periods(dates, parse_periods(e$vacations, year))
    sched <- vapply(1:7, function(k) as.character(e[[paste0("sched_", k)]]), "")
    day_t <- parse_time(sched[wdi])
    work <- !is.na(day_t)

    code <- ifelse(work, CODE_PRESENT, CODE_DAYOFF)
    m <- ifelse(work, day_t, 0L)
    code[dates %in% hol] <- CODE_DAYOFF; m[dates %in% hol] <- 0L
    code[vac] <- CODE_VACATION;          m[vac] <- 0L
    outside <- (!is.na(e$hire_date) & dates < e$hire_date) |
               (!is.na(e$dismiss_date) & dates > e$dismiss_date)
    code[outside] <- CODE_NONE;          m[outside] <- 0L

    codes[i, ] <- code
    mins[i, ]  <- as.integer(m)
  }
  list(codes = codes, mins = mins, dates = dates)
}

# ---------- кодирование ячеек ----------

# текст ячейки -> код и минуты. "8,00" означает явку с временем (код Ф)
cells_decode <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x) | x == ""] <- CODE_NONE
  t <- parse_time(x)
  is_t <- !is.na(t)
  list(code = ifelse(is_t, CODE_PRESENT, x),
       mins = as.integer(ifelse(is_t, t, 0L)))
}

cells_encode <- function(codes, mins) {
  out <- ifelse(codes == CODE_PRESENT & mins > 0, fmt_hm(mins), codes)
  matrix(out, nrow(codes), ncol(codes))
}

grid_decode <- function(g) {
  cells <- as.matrix(g[, -1, drop = FALSE])
  d <- cells_decode(as.vector(cells))
  list(codes = matrix(d$code, nrow(g)), mins = matrix(d$mins, nrow(g)))
}

# ---------- итоги ----------

stats_string <- function(codes) {
  x <- codes[!codes %in% c(CODE_DAYOFF, CODE_NONE)]
  if (!length(x)) return("")
  tb <- table(x)
  paste(paste0(names(tb), " - ", as.integer(tb)), collapse = ", ")
}

summarize_period <- function(codes, mins) {
  pres <- codes == CODE_PRESENT
  list(days = sum(pres), hours = fmt_hm(sum(mins[pres])), vac = sum(codes == CODE_VACATION))
}

compute_totals <- function(codes, mins) {
  n <- ncol(codes)
  half <- seq_len(min(15L, n))
  if (nrow(codes) == 0) {
    out <- as.data.frame(setNames(rep(list(character()), length(TOTAL_COLS)), TOTAL_COLS))
    return(out)
  }
  rows <- lapply(seq_len(nrow(codes)), function(i) {
    a <- summarize_period(codes[i, half], mins[i, half])
    b <- summarize_period(codes[i, ], mins[i, ])
    data.frame(a$days, a$hours, a$vac, b$days, b$hours, b$vac,
               stats_string(codes[i, ]), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  names(out) <- TOTAL_COLS
  out
}

normalize_stats <- function(s) {
  vapply(s, function(x) {
    x <- gsub("\\s", "", x)
    for (lat in names(LOOKALIKE)) x <- gsub(lat, LOOKALIKE[[lat]], x, fixed = TRUE)
    if (x == "") return("")
    paste(sort(strsplit(x, ",")[[1]]), collapse = ",")
  }, character(1), USE.NAMES = FALSE)
}

# ---------- сверка ----------

# Сверка уже заполненных итогов с расчетом. Возвращает логическую матрицу
check_totals <- function(reported, computed) {
  n <- nrow(computed)
  mism <- matrix(FALSE, n, length(TOTAL_COLS))
  missing <- character()
  for (j in seq_along(TOTAL_COLS)) {
    col <- TOTAL_COLS[j]
    if (!col %in% names(reported)) { missing <- c(missing, col); next }
    rv <- trimws(as.character(reported[[col]])); rv[is.na(rv)] <- ""
    cv <- as.character(computed[[col]])
    if (col == "Статистика") {
      mism[, j] <- normalize_stats(rv) != normalize_stats(cv)
    } else if (col %in% HOURS_COLS) {
      a <- parse_time(rv); b <- parse_time(cv)
      mism[, j] <- is.na(a) | a != b
    } else {
      a <- suppressWarnings(as.numeric(rv)); b <- as.numeric(cv)
      mism[, j] <- is.na(a) | a != b
    }
  }
  list(mismatch = mism, missing = missing, computed = computed)
}

# Разбор загруженного табеля: колонки дней -- "1", "2", ...; ячейка Ч,ММ = явка
parse_uploaded <- function(df) {
  day_cols <- names(df)[grepl("^[0-9]{1,2}$", names(df))]
  if (!length(day_cols)) stop("В файле не найдены колонки дней (1, 2, 3, ...)")
  day_cols <- day_cols[order(as.integer(day_cols))]
  name_col <- if ("ФИО" %in% names(df)) "ФИО" else names(df)[1]
  cells <- as.matrix(as.data.frame(df)[, day_cols, drop = FALSE])
  d <- cells_decode(as.vector(cells))
  nr <- nrow(df)
  list(df = df, names = as.character(df[[name_col]]), day_cols = day_cols,
       codes = matrix(d$code, nr), mins = matrix(d$mins, nr))
}

# Итоги, пересчитанные в загруженный файл (с заменой или добавлением колонок)
set_totals <- function(df, totals) {
  for (col in TOTAL_COLS) df[[col]] <- as.character(totals[[col]])
  df
}

check_uploaded <- function(pu) {
  comp <- compute_totals(pu$codes, pu$mins)
  res <- check_totals(pu$df, comp)
  m <- res$mismatch
  hl <- matrix(FALSE, nrow(pu$df), ncol(pu$df))
  for (j in seq_along(TOTAL_COLS)) {
    col <- TOTAL_COLS[j]
    if (col %in% names(pu$df)) hl[, match(col, names(pu$df))] <- m[, j]
  }
  idx <- which(m, arr.ind = TRUE)
  report <- data.frame(
    "ФИО" = pu$names[idx[, 1]],
    "Показатель" = TOTAL_COLS[idx[, 2]],
    "Указано" = vapply(seq_len(nrow(idx)), function(k)
      as.character(pu$df[[TOTAL_COLS[idx[k, 2]]]][idx[k, 1]]), ""),
    "Расчет" = vapply(seq_len(nrow(idx)), function(k)
      as.character(comp[[TOTAL_COLS[idx[k, 2]]]][idx[k, 1]]), ""),
    stringsAsFactors = FALSE, check.names = FALSE)
  list(report = report, hl = hl, missing = res$missing, computed = comp)
}

# Проверка табеля, сформированного в приложении, относительно эталонного расчета по составу
compute_check <- function(g, staff, year, month, holidays) {
  ref <- build_timesheet(staff, year, month, holidays)
  idx <- match(g[[1]], staff$fio)
  if (anyNA(idx)) stop("В табеле есть сотрудники, которых нет в составе. Пересоздайте табель автозаполнением.")
  rc <- ref$codes[idx, , drop = FALSE]
  rm <- ref$mins[idx, , drop = FALSE]
  cur <- grid_decode(g)
  diff <- (rc != cur$codes) | (rm != cur$mins)
  rt <- cells_encode(rc, rm)
  ct <- as.matrix(g[, -1, drop = FALSE])
  d <- which(diff, arr.ind = TRUE)
  report <- data.frame(
    "ФИО" = g[[1]][d[, 1]],
    "День" = colnames(g)[d[, 2] + 1],
    "В табеле" = vapply(seq_len(nrow(d)), function(k) ct[d[k, 1], d[k, 2]], ""),
    "По расчету" = vapply(seq_len(nrow(d)), function(k) rt[d[k, 1], d[k, 2]], ""),
    stringsAsFactors = FALSE, check.names = FALSE)
  hl <- matrix(FALSE, nrow(g), ncol(g))
  hl[, -1] <- diff
  list(report = report, hl = hl)
}

# ---------- состав ----------

seed_staff <- function() {
  s <- data.frame(
    fio = c("Иванов Иван Иванович", "Петрова Анна Сергеевна", "Сидоров Пётр Алексеевич"),
    position = c("Инженер", "Старший инженер", "Лаборант"),
    hire_date = as.Date(c("2024-09-01", "2023-03-15", "2025-01-10")),
    stringsAsFactors = FALSE)
  for (k in 1:7) s[[paste0("sched_", k)]] <- if (k <= 5) "8,00" else "В"
  s$vacations <- c("01.07-14.07", "", "10.05-23.05, 05.10-18.10")
  s$dismiss_date <- as.Date(NA)
  s[, STAFF_COLS]
}

new_staff_row <- function(fio, position, hire, sched, vacations) {
  r <- data.frame(fio = fio, position = position, hire_date = as.Date(hire),
                  stringsAsFactors = FALSE)
  for (k in 1:7) r[[paste0("sched_", k)]] <- sched[k]
  r$vacations <- vacations
  r$dismiss_date <- as.Date(NA)
  r[, STAFF_COLS]
}

read_staff <- function(file) {
  s <- read.csv(file, stringsAsFactors = FALSE, fileEncoding = "UTF-8", colClasses = "character")
  s$hire_date <- as.Date(s$hire_date)
  s$dismiss_date <- as.Date(s$dismiss_date)
  s$vacations[is.na(s$vacations)] <- ""
  s[, STAFF_COLS]
}

write_staff <- function(s, file) {
  out <- s
  out$hire_date <- format(s$hire_date, "%Y-%m-%d")
  out$dismiss_date <- format(s$dismiss_date, "%Y-%m-%d")
  write.csv(out, file, row.names = FALSE, fileEncoding = "UTF-8")
}

status_text <- function(s) {
  ifelse(is.na(s$dismiss_date), "работает",
         paste0("уволен ", format(s$dismiss_date, "%d.%m.%Y")))
}

# Таблица состава для отображения (порядок колонок важен для правки в интерфейсе)
staff_view <- function(s) {
  out <- data.frame("ФИО" = s$fio, "Должность" = s$position,
                    "Дата приема" = format(s$hire_date, "%d.%m.%Y"),
                    stringsAsFactors = FALSE, check.names = FALSE)
  for (k in 1:7) out[[WEEKDAY_NAMES[k]]] <- s[[paste0("sched_", k)]]
  out[["Отпуска"]] <- s$vacations
  out[["Статус"]] <- status_text(s)
  out
}

# ---------- Excel ----------

write_table_xlsx <- function(tables, file, highlight = list()) {
  wb <- openxlsx::createWorkbook()
  yellow <- openxlsx::createStyle(fgFill = "#FFFF00")
  hdr <- openxlsx::createStyle(textDecoration = "bold", wrapText = TRUE,
                               halign = "center", border = "TopBottomLeftRight")
  for (nm in names(tables)) {
    df <- tables[[nm]]
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, df, headerStyle = hdr, na.string = "")
    openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(df)), widths = 14)
    hl <- highlight[[nm]]
    cells <- if (is.null(hl)) matrix(0L, 0, 2) else which(hl, arr.ind = TRUE)
    for (k in seq_len(nrow(cells))) {
      openxlsx::addStyle(wb, nm, yellow, rows = cells[k, 1] + 1, cols = cells[k, 2], stack = TRUE)
    }
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}

# ---- R/template.R ----
# R/template.R -- разбор и заполнение бланка табеля (форма с блоками сотрудников)
#
# Структура бланка: строка заголовков с колонками дней 1..N, колонками «Итого» (1-15)
# и «Всего» (месяц). Каждому сотруднику отведены две строки: верхняя -- часы по дням
# (и итог часов), нижняя -- коды Ф/В/О (и статистика вида «О-4, Ф-10»).

LOOKALIKE <- c(O = "О", A = "А", B = "В", C = "С", E = "Е", P = "Р",
               H = "Н", K = "К", M = "М", T = "Т", X = "Х")

norm_code <- function(x) {
  x <- trimws(x)
  if (!nzchar(x)) return(CODE_NONE)
  if (x %in% names(LOOKALIKE)) return(LOOKALIKE[[x]])
  x
}

# Читает первый лист в символьную матрицу (числа приводятся к тексту без артефактов)
read_raw <- function(path, sheet = 1) {
  wb <- openxlsx::loadWorkbook(path)
  raw <- openxlsx::read.xlsx(wb, sheet = sheet, colNames = FALSE,
                             skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  # числа: целые -- как есть, дробные -- два знака (56.3 из .xls = 56.30 ч.)
  num_txt <- function(x) ifelse(x == round(x), sprintf("%d", as.integer(round(x))), sprintf("%.2f", x))
  m <- sapply(raw, function(col) {
    if (is.numeric(col)) num_txt(col) else {
      t <- as.character(col)
      fl <- grepl("^[0-9]+\\.[0-9]{5,}$", t)          # 56.2999999 -> 56.30 (ошибка плавающей точки)
      t[fl] <- sprintf("%.2f", as.numeric(t[fl]))
      t[is.na(t)] <- ""
      t
    }
  })
  m <- matrix(m, nrow(raw), ncol(raw))
  m[is.na(m)] <- ""
  m
}

find_header <- function(m) {
  for (r in seq_len(nrow(m))) {
    if (any(grepl("^Итого", m[r, ])) && any(grepl("^Всего", m[r, ]))) return(r)
  }
  stop("Не найдена строка заголовков с колонками «Итого» и «Всего»")
}

# Колонки дней: в строке заголовков ищем 1, 2, 3, ... подряд
find_day_cols <- function(m, hdr) {
  cols <- integer()
  for (k in 1:31) {
    hit <- which(m[hdr, ] == as.character(k))
    if (!length(hit)) break
    cols <- c(cols, hit[1])
  }
  if (length(cols) < 28) stop("Не найдены колонки дней 1..28")
  cols
}

# Колонка, где записано ФИО (текст левее первого дня)
name_col_of <- function(m, up, first_day) {
  cols <- seq_len(first_day - 1)
  v <- trimws(m[up, cols])
  hit <- cols[nzchar(v) & is.na(suppressWarnings(as.numeric(v)))]
  if (length(hit)) hit[1] else 2L
}

# Разбор бланка: блоки сотрудников и колонки итогов
parse_template <- function(path) {
  m <- read_raw(path)
  hdr <- find_header(m)
  day_cols <- find_day_cols(m, hdr)
  q1  <- which(grepl("^Итого", m[hdr, ]))[1]
  mon <- which(grepl("^Всего", m[hdr, ]))[1]
  first_day <- day_cols[1]

  stats_pat <- "^[^0-9 ]+-[0-9]+"
  is_code <- function(x) grepl("^\\p{L}$", trimws(x), perl = TRUE)
  code_rows <- which(vapply(seq_len(nrow(m)), function(r) {
    r > hdr && any(is_code(m[r, day_cols]))
  }, logical(1)))

  up <- code_rows - 1
  keep <- up > 0 & !startsWith(trimws(m[pmax(up, 1), 1]), "(")
  keep <- keep & !vapply(up, function(r) startsWith(trimws(paste(m[r, seq_len(first_day - 1)], collapse = "")), "("), logical(1))
  code_rows <- code_rows[keep]; up <- up[keep]
  label <- vapply(up, function(r) {
    txt <- trimws(m[r, seq_len(first_day - 1)])
    txt <- txt[nzchar(txt) & is.na(suppressWarnings(as.numeric(txt)))]
    if (length(txt)) paste(txt, collapse = " ") else paste("Строка", r)
  }, "")

  name_col <- vapply(up, function(r) name_col_of(m, r, first_day), 1L)
  list(m = m, hdr = hdr, day_cols = day_cols, q1 = q1, mon = mon,
       first_day = first_day, n_days = length(day_cols),
       blocks = data.frame(label = label, up = up, low = code_rows,
                           name_col = name_col, stringsAsFactors = FALSE))
}

# Расчет по одному блоку: часы и статистика за 1-15 и за месяц
calc_block <- function(tpl, up, low) {
  m <- tpl$m; dc <- tpl$day_cols
  codes <- vapply(dc, function(c) norm_code(m[low, c]), "")
  mins_txt <- vapply(dc, function(c) m[up, c], "")
  mins <- parse_time(mins_txt); mins[is.na(mins)] <- 0L
  mins <- as.integer(mins)
  periods <- list(q1 = seq_len(min(15L, length(dc))), mon = seq_along(dc))
  res <- lapply(periods, function(idx) {
    pres <- codes[idx] == CODE_PRESENT
    list(days = sum(pres), mins = sum(mins[idx][pres]),
         hours = fmt_hm(sum(mins[idx][pres])), stats = stats_string(codes[idx]))
  })
  list(codes = codes, mins = mins, calc = res)
}

# Сверка итогов в бланке с расчетом. Возвращает таблицу расхождений и матрицу подсветки
check_template <- function(tpl) {
  m <- tpl$m; hl <- matrix(FALSE, nrow(m), ncol(m))
  rows <- list()
  for (b in seq_len(nrow(tpl$blocks))) {
    up <- tpl$blocks$up[b]; low <- tpl$blocks$low[b]
    cb <- calc_block(tpl, up, low)
    for (p in c("q1", "mon")) {
      col <- if (p == "q1") tpl$q1 else tpl$mon
      f_hours <- m[up, col]; f_stats <- m[low, col]
      c_hours <- cb$calc[[p]]$hours; c_stats <- cb$calc[[p]]$stats
      if (!nzchar(f_hours) && !nzchar(f_stats)) next   # период не заполнен в файле
      bad_h <- is.na(parse_time(f_hours)) || parse_time(f_hours) != parse_time(c_hours)
      bad_s <- normalize_stats(f_stats) != normalize_stats(c_stats)
      if (bad_h) { hl[up, col] <- TRUE; rows[[length(rows) + 1]] <- data.frame(
          "Сотрудник" = tpl$blocks$label[b], "Период" = p, "Показатель" = "часы",
          "В файле" = f_hours, "По расчету" = c_hours, stringsAsFactors = FALSE) }
      if (bad_s) { hl[low, col] <- TRUE; rows[[length(rows) + 1]] <- data.frame(
          "Сотрудник" = tpl$blocks$label[b], "Период" = p, "Показатель" = "статистика",
          "В файле" = f_stats, "По расчету" = c_stats, stringsAsFactors = FALSE) }
    }
  }
  report <- if (length(rows)) do.call(rbind, rows) else
    data.frame("Сотрудник" = character(), "Период" = character(), "Показатель" = character(),
               "В файле" = character(), "По расчету" = character(), stringsAsFactors = FALSE)
  list(report = report, hl = hl)
}


# Заполнение (ниже) -- см. fill_from_staff
clear_blocks <- function(tpl) {
  for (b in seq_len(nrow(tpl$blocks))) {
    up <- tpl$blocks$up[b]; low <- tpl$blocks$low[b]
    tpl$m[c(up, low), c(tpl$day_cols, tpl$q1, tpl$mon)] <- ""
    tpl$m[up, tpl$blocks$name_col[b]] <- ""
  }
  tpl
}

# Итоги по блокам: часы и статистика; месяц пишется, если есть коды после 15 дня
recalc_doc_blocks <- function(tpl, bs) {
  n <- length(tpl$day_cols)
  later <- if (n > 15) tpl$day_cols[16:n] else integer()
  for (b in bs) {
    up <- tpl$blocks$up[b]; low <- tpl$blocks$low[b]
    cb <- calc_block(tpl, up, low)
    tpl$m[up, tpl$q1] <- cb$calc$q1$hours
    tpl$m[low, tpl$q1] <- cb$calc$q1$stats
    if (length(later) && any(nzchar(trimws(tpl$m[low, later])))) {
      tpl$m[up, tpl$mon] <- cb$calc$mon$hours
      tpl$m[low, tpl$mon] <- cb$calc$mon$stats
    }
  }
  tpl
}

used_blocks <- function(tpl) {
  which(vapply(seq_len(nrow(tpl$blocks)), function(b)
    nzchar(trimws(tpl$m[tpl$blocks$up[b], tpl$blocks$name_col[b]])), logical(1)))
}

# Табель подразделения: бланк очищается, сотрудники из состава записываются по строкам
fill_from_staff <- function(orig, staff, year, month, holidays = "") {
  if (nrow(staff) > nrow(orig$blocks))
    stop("В бланке ", nrow(orig$blocks), " строк сотрудников, в составе ", nrow(staff),
         ". Строки бланка пока ограничены.")
  tpl <- clear_blocks(orig)
  N <- length(month_dates(year, month))
  for (b in seq_len(nrow(staff))) {
    up <- tpl$blocks$up[b]; low <- tpl$blocks$low[b]
    ts <- build_timesheet(staff[b, , drop = FALSE], year, month, holidays)
    codes <- ts$codes[1, ]; mins <- ts$mins[1, ]
    for (d in seq_len(N)) {
      col <- tpl$day_cols[d]
      tpl$m[low, col] <- codes[d]
      tpl$m[up, col] <- if (codes[d] == CODE_PRESENT && mins[d] > 0) fmt_hm(mins[d]) else ""
    }
    tpl$m[up, tpl$blocks$name_col[b]] <- staff$fio[b]
  }
  recalc_doc_blocks(tpl, seq_len(nrow(staff)))
}

# ---- R/xlsx_xml.R ----
# R/xlsx_xml.R -- точечное редактирование .xlsx на уровне XML.
# Меняются только значения выбранных ячеек и стиль подсвеченных ячеек (жёлтая заливка).
# Остальные части файла (разметка страницы, ширины колонок, объединения, оформление) не трогаются.

library(xml2)

col_letters <- function(n) {
  s <- ""
  while (n > 0) {
    r <- (n - 1) %% 26
    s <- paste0(LETTERS[r + 1], s)
    n <- (n - 1) %/% 26
  }
  s
}

col_num <- function(letters) {
  n <- 0
  for (ch in strsplit(letters, "")[[1]]) n <- n * 26 + match(ch, LETTERS)
  n
}

copy_node <- function(from, parent) {
  new <- xml_add_child(parent, xml_name(from))
  attrs <- xml_attrs(from)
  for (a in names(attrs)) xml_set_attr(new, a, attrs[[a]])
  for (ch in xml_children(from)) copy_node(ch, new)
  new
}

xlsx_edit <- function(src, out, values = NULL, hl = NULL, sheet_file = "xl/worksheets/sheet1.xml") {
  dir <- tempfile("xlsx_"); dir.create(dir)
  utils::unzip(src, exdir = dir)
  sheet_f  <- file.path(dir, sheet_file)
  styles_f <- file.path(dir, "xl", "styles.xml")

  doc <- read_xml(sheet_f, options = "NOBLANKS")
  cache <- new.env(hash = TRUE)
  cells <- xml_find_all(doc, "//*[local-name()='c']")
  refs <- xml_attr(cells, "r")
  for (i in seq_along(cells)) assign(refs[i], cells[[i]], envir = cache)
  rows <- xml_find_all(doc, "//*[local-name()='row']")
  row_nums <- as.integer(xml_attr(rows, "r"))

  # получить узел ячейки; если его нет в бланке -- создать на нужном месте строки
  get_cell <- function(r, c) {
    ref <- paste0(col_letters(c), r)
    if (exists(ref, envir = cache, inherits = FALSE)) return(get(ref, envir = cache))
    ri <- match(r, row_nums)
    if (is.na(ri)) stop("Строка ", r, " отсутствует в бланке")
    rnode <- rows[[ri]]
    new <- NULL
    for (ch in xml_children(rnode)) {
      cc <- col_num(sub("[0-9]+$", "", xml_attr(ch, "r")))
      if (cc > c) { new <- xml_add_sibling(ch, "c", .where = "before"); break }
    }
    if (is.null(new)) new <- xml_add_child(rnode, "c")
    xml_set_attr(new, "r", ref)
    assign(ref, new, envir = cache)
    new
  }

  # 1. значения
  if (!is.null(values) && nrow(values) > 0) {
    for (k in seq_len(nrow(values))) {
      node <- get_cell(values$row[k], values$col[k])
      for (ch in xml_children(node)) xml_remove(ch)
      xml_set_attr(node, "t", "inlineStr")
      xml_remove_attr_safe <- NULL
      is_node <- xml_add_child(node, "is")
      t_node <- xml_add_child(is_node, "t")
      xml_set_text(t_node, as.character(values$value[k]))
      if (grepl("^\\s|\\s$", values$value[k])) xml_set_attr(t_node, "xml:space", "preserve")
    }
  }

  # 2. подсветка: новый стиль = старый стиль + жёлтая заливка
  if (!is.null(hl) && any(hl)) {
    sdoc <- read_xml(styles_f, options = "NOBLANKS")
    fills <- xml_find_first(sdoc, "//*[local-name()='fills']")
    yf <- xml_add_child(fills, "fill")
    pf <- xml_add_child(yf, "patternFill")
    xml_set_attr(pf, "patternType", "solid")
    fg <- xml_add_child(pf, "fgColor"); xml_set_attr(fg, "rgb", "FFFFFF00")
    bg <- xml_add_child(pf, "bgColor"); xml_set_attr(bg, "indexed", "64")
    n_fills <- length(xml_children(fills))
    xml_set_attr(fills, "count", as.character(n_fills))
    yellow_id <- n_fills - 1

    xfs <- xml_find_first(sdoc, "//*[local-name()='cellXfs']")
    xf_orig <- xml_children(xfs)
    styles_cache <- list()
    cells_hl <- which(hl, arr.ind = TRUE)
    for (k in seq_len(nrow(cells_hl))) {
      node <- get_cell(cells_hl[k, 1], cells_hl[k, 2])
      s_old <- as.integer(xml_attr(node, "s", default = "0"))
      key <- as.character(s_old)
      if (is.null(styles_cache[[key]])) {
        new <- copy_node(xf_orig[[s_old + 1]], xfs)
        xml_set_attr(new, "fillId", as.character(yellow_id))
        xml_set_attr(new, "applyFill", "1")
        styles_cache[[key]] <- length(xml_children(xfs)) - 1
      }
      xml_set_attr(node, "s", as.character(styles_cache[[key]]))
    }
    xml_set_attr(xfs, "count", as.character(length(xml_children(xfs))))
    write_xml(sdoc, styles_f, options = character())
  }

  write_xml(doc, sheet_f, options = character())

  files <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  files <- c("[Content_Types].xml", setdiff(files, "[Content_Types].xml"))
  if (file.exists(out)) file.remove(out)
  old <- setwd(dir); on.exit(setwd(old))
  zip::zip(zipfile = normalizePath(out, mustWork = FALSE), files = files, recurse = FALSE)
  invisible(out)
}


DATA_DIR   <- file.path(tempdir(), "tabel_data")
STAFF_FILE <- file.path(DATA_DIR, "staff.csv")
DB_FILE    <- file.path(DATA_DIR, "timesheets.rds")
BASE64_TEMPLATE <- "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oW2hbaFtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22nbadtp22nbadtp22nbU9s529Yt4jaRB2iLlGPqE80IBoSjYjGRBOiKdGMaE60IDonuiBKbG/dli8Wd9vvZL98+41SsRLZPtWd1dNE5PvvBOX7b6IWUZuoQ9Ql6hH1iQZE6fpn/71+w/i/03/X0n0387rz4ozLt03Kubd6RURCpERG5EQx0RlRk6hF1CbqEHWJekR9ogHRkGhENCaaEE2JZkRzogXROdEFEW0LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttK20rbSttK20rbSttK20rbSttK20rbSttK20rbSttK20rbSttK20rbSttK20rbSttK20rbRttG20bbRttG20bbRttG20bbRttG20bbRttG20bbRttG20bbRttG20bbRttG20bbRttG207bTttO207bTttO207bXtie6v/JmoTdYi6RD2iPtGAaEg0IhoTTYimRDOiOdGC6JzogiixXcq/fTHZKt9tY8dYiYy1nLVS2/neOkH53pqoRdQm6hB1iXpEfaIBUbq22VuvP2vi3+mt6+m+m95655VKl/V0eeS2qey+iy7bKOvShEiJjMiJYqIzoiZRi6hN1CHqEvWI+kQDoiHRiGhMNCGaEs2I5kQLonOiC6JLIKFtoW2hbaFtoW2hbaFtoW2hbaFtoW2hbaFtoW2hbaFtoW2hbaFtoW2hbaFtoW2hbaFtoW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVtpW2lbaVto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbadtp22nbadtp22nbadtT2xvddtEbaIOUZeoR9QnGhANiUZEY6IJ0ZRoRjQnWhCdE10QJba370dXd+92J/vl+2+UipXI9qnurJ4mYusjGWq7L3JPNsr36EQtojZRh6hL1CPqEw2I0iMCe/T1x+T9Kz16FJ2+PUbubVlCpERG5EQx0RlRk6hF1CbqEHWJekR9ogHRkGhENCaaEE2JZkRzogXROdEF0SWQ0LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttK20rZubOeOmrsvz6V/pX+lf6V/pX+lf6V/pX+lf6V/pX+lf6V/pX+lf6V/pX+lf6V/pX+lf6V/pX+jf6N/42o32jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbaNto22jbadtp22nbadtp22nbadtr2xPZWu03UJuoQdYl6RH2iAdGQaEQ0JpoQTYlmRHOiBdE50QVRYnu7IT7dbbeT/fLtNkrFSmT7VHdWTxPReHszaa2MnZKAVPIf6EfUImoTdYi6RD2iPtGAKAlIhR/ot/4Y/F/12ge+obTx9hib97EqiIE4SAxyBtIEaYG0QTogXZAeSB9kADIEGYGMQSYgU5AZyBxkAXIOcgFyCRJFRLQaUWtErxHFRjQbUW1EtxHlRrQbUW9EvxEFRzQcUXFExxElR7QcUXNEzxFFRzQdUXVE1xFlR7QttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20LbQttC20rbStgSM2bSttK20rbSttK20rbSttK20rbSttK20rbSttK20rbSttK20rbSttK20rbSttK20bbRttW+AETdtG20bbRttG20bbRttG20bbRttG20bbRttG20bbltrOf6Ift6Jto22jbaNto22jbadtp22nbQ/0Y7TttO207bTttO207bTttO207bTttO207bTttO1c207bTttO207bTttO257azr0OJyKi7Zi2Y+OOThQTnRE1iVpEbaIOUZeoR9QnGhCltnNXcont5OfM5i9+1j8K6ZdXP/WDPtRPXmt9fv2RepvrzJ03EWu6Ue6NNEROFBOdETWJWkRtog5Rl6iXos03IPuhZ7370QoDlhoSjYjGRBOiKdGMaE60IDonuuCzvgw+a3w8OmtFEmCBUESBVESBWESBXESBYERNPokoi0b+1nhp5+0hUZaWzS2VqBNg3QDrBVg/wAYBNgywUYCNA2wSYNMAmwXYPMAWAXYeYBcBdkkmUYBJgGmAWYB5gMUBdhZgzQBrBVggBxLIgQRyIIEcSCAHEsiBBHIggRxIIAcSyIEEciCBHEggBxLIgQRyIIEcSCAHGsiBBnKggRxoIAcayIEGcqCBHGggBxrIgQZyoIEcaCAHGsiBBnKggRxoIAcayIEGcqCBHGggBxrIgQZyoIEcaCAHGsiBBnJggRxYIAcWyIEFcmCBHFggBxbIgQVyYIEcWCAHFsiBBXJggRxYIAcWyIEFcmCBHFggBxbIgQVyYIEcWCAHFsiBBXJggRxYIAceyIEHcuCBHHggBx7IgQdy4IEceCAHHsiBB3LggRx4IAceyIEHcuCBHHggBx7IgQdy4IEceCAHHsiBB3LggRx4IAceyIEHchAHchAHchAHchAHchAHchAHchAHchAHchAHchAHchAHchAHchAHchAHchAHchCnOai+frdr++ou9GMwk6u7Wv2g93oU334gVnXzeWqaotydGSInionOiJpELaI2UYeoS9RL0ebKuZ+i3AenpmjzkYZDohHRmGhCNCWaEc2JFkTnRBcp2lwHXdLj6jINsxNJgAWERwHjUUB5FHAeBaRHTWqJUu2V0+AP4UojkL/m6ARYFoLNd4Wj3nbp3Uu/fqDMIMCGgdKj7dL/6+zslhxHjjT7Km11tWsmaSoz69/UMkNEuIN/AEiCAEnc9c6UNG2rVctaPbtm8zzzQPNIC69KMAH4KTbUd2nnI9yRHl94AAyQnH0wKjtCmBrYCUI309Dzz1O1EOYM7AKhr9PQs4dys86HCRmw4EOHOA09e243JAgjwBRC59PQs4fbwgrCrIFtIPR2Gnr2BETYQZgCWAmhq2no2TtlYQ9hDsCOELqehp5/5Vw4QZwGWAuxz7PYs/kYLhDnCqzzsWM2iz2bkDH4ODECSxBbZrFnMzIqxMmBrSD2vEXNpmSEHhWhR0XoUXHWo+YPykdoUhGaVIQmFW8r1/vxO2DzykCvitCrIrgqgqsiNKh4hrO7zP7z+bcEg6sidKiU+dgpzGLPekYCVyVoUUkgts5iz7+uFlyVoEelNcTezGLPukYCVyVoUqmA2OU09vxd7ASuStCl0gFiH2exZ10jgZ8S+Ck1ELudxZ51jQSLX4Iula4Qu5vFns0NgdVPoEtJ9LElzWLPuobA8ifQpSSH2KtZ7FnXEFj/BLqUbCH2bhZ7Ni8FFkCBLiUVxN7PYs/mpcAKKNCfpIbYp1ns2bwU6FUCvUqgV8msVz3O5qVArxLoVQq9Sme96mk2LxV6lUKvUuhVOutVT/MvHYNepdCrFHqV3q6nJqvL/FdJoGMpdCwFVym4SqFL6XTtm94j2++dze+R3/g74+Gy5eHr76O9xZuR+KLeOohH4pF6lHu08mjt0cajrUc7jwqPygF9pBuk6ll99zLoe48OHh09qgf0cmd6miaftd7Gx2g9Ont08ejqk3fTgXZfWuFrlQVg4IgMLJGBJzIwRQauyMAW2Xp6+vMbOfBIBibJwCVZMQ096/5ZCYdUwPbADtPQs+afHeGQGtgJWDMNPev9WQuHnIFdgF2noWetP+v8IQHsE8A+IU5Duxs5sFIAKwWwUshnsec3cmCrAO0mgJfCdhZ71jgC+CpA+wlgplDNYs/6QgBjhQMwcFOoZ7Fn0z6As0IDDOwUzrPY89+pAWuFKzDwU8xmsee3SuCtCK0pgp+izGLPPzsI3orQpiL4Kc7a1PxWKYK3IvSpCH6Ksz7lHkUCb0VoVBH8FGeNyv2WCngrQqeK4KcIforgpwjtKV5m5zW/PgE/RfBTgv6UZpc+7jaLLn7ATwn6U9JZ7NmcTuCnBH5K0J/SZhZ7NqcT+CmBnxL0p1TOYs/mdAI/JfBTgv6UjrPYszmdwE8J/JTAT6mdxZ6//QHeStCfEvgpza6c3G0WeEugPwn4SdIs9vw2C7wl0J8E/CSraez5bZaAtwT6k4CfZDeLPZuXAt4S6E8CfpL9LPZsXgp4S6A/CfhJTrPY87c/wFsCvUrATzLrVU/ztz/AWwK9SsFPOutVT/NvFwFvKfQqpVu1Wa96ct9AAsdAr1Lwk25+JTZ4S6FXKfhJwU8KftJpf5reLNNvgL99flz44Q/v7tw2f33tu8fxWwHzt7KHF40+XeCReKQe5R6tPFp7tPFo69HOo2JAo1/iHNDkMdnZmFbDi8YPBzt08OjoUT2gl6dcTy/nMKDGH9h6dPbo4tHVZ+wGNHmsdn4vl7286nYjFYBFYAmYAFNgObAVsJs1Rjumgzfej3ZMt8AGd7wf7bIXEK+EYytge4h3eIn35S78D36H2QeqgZ0geDMN7m+WfZgzsAuEvk5Dz23R+TAhAxZ86BDvhg4JwggwhdD5rNruVtmHWQPbQOjt3VqHHYQpgJUQuvKeC3s49gDsCPFqiHeCYxtgLcS7eWayKswrcHPRS68NV2A367w04JjdtUQM/kRjBJb8yUe5H1ohTA5sBaHXd90WoQ1FaEMR2lAslpQ8lr68sQK2h5LfzPR10fvxb3/98W+f619+7jP9+I8//fGXP73/8Du7jvylT2hgfNP8fOT4h52AnYA1wFpgZ2AXb+t4hXpCb0qZr3EKPl4CVyVoSEkgnkI8sFKCLpTWEG9z17kJrJSgC6UCQpf3Q8PilqAhpQOEPk5D+7thHwZ6U2ogdAsFhvUsXYBdIV7n4wksYgLtR6KPJwniwcol0HMkh3griAfLlUCjkS3E290ddYHlSuDSRyoIvb8fGlYugQsfqSH06a6hBBYxgQsfOUNo6CgCHUWgoyh0FIWOotBRFDqKQkdR6CgKHUWhoyh0FL0Z5f3Xa5j5DvXNNJPbVs8KYCWwCth+wqa3rfZDr7/ttvXrT8S+H60Mz+jDqAd4JB6pR7lHK4/WHm082nq086gY0MvglQN6eQy3GtDLUr/36ODR0aN6QC+XCCefsfEHth6dPbp4dPUZuwG93AT3N6CeBWARWAImwBRYDmwFbBj26ZXafHNxcMLoqizbAhu8MLpSy4pFGUqIVgHbQ4YDZZi/sZodIVoN7AQZmkUZWoh2BnaBDNdFGTofLWTAgs8Q4pIMIUE0AaaQIV+UYQXR1sA2kGG7KMMOohXASshQLXFr2EO0A7AjZKgXZThBtAZYCxnOi6p0gWhXYJ3PELMlGWLw0WIEliCDLMqgEC0HtoIM2PlcBuh8ETpfhM4XsfPNN2UidL4InS9C54s3z737xl1w9fs3v/vuv//r9/ZIB90K3w6/hayBnYA1wFpgZ2CXRYUBM0ZogCnzhUlhSYYEZkzQAJNABl2UAcyYoAGmNWTYLDFoAjMmaICpgAzlogxgxgQNMB0gw3FRBliGEzTA1ECGdtE4wDKcoAGmK2TolmQQWIYFGqBEn0HSogywDAs0QMkhw2pRBliGBRqgbCHDbslICyzDAg1QKsiwX5QBlmGBSz+pIcNpUQZYhgUu/eQMGRZ1PoHOJ9D5FDqfLup8Cp1PofMpdD5d1PkUOp9C51PofHrz3Ltxhkd3u+9WFt0BK4CVwCpg+wmb3u7b70r/ttv9r79IPdmlnj/zEIcXjXepHRKP1KPco5VHa482Hm092nlUDGi8S/2MxrvU86cxquFF411qhw4eHT2qBzTepb6dw4Aaf2Dr0dmji0dXn7Eb0K/sUt9edbshDMAisARMgCmwHNgK2M0aH/Ep9cEm03cHPBuMMn134G7owTXTvWvPBpdM965voW/sCMfWwE4Qr4F4LRx7BnaBeFeI1/ljQwYs+HghTkv54Q/u2d/kByUIMPUDFfK7AxVWcJJrYBs48e390DsIUwArIXR1P/QewhyAHSF07YcvnODYBlgL8c4Q7wLHXoF1Pl7MfLwY/LExAksQT2b2crfiPkwObAWh7/eXuIEwW2A7CH2/v0ToLxH6S4T+Em9G+dYW9Js3v7MpSPfdb+dXGrEGdgLWAGuBnYFd7hcDnBWhIaXMFyMF77YEzkoJmEA8hXhgpwR9J60h3gbigYcSNJtUQLwS4oFxEnSYdIB4R4gHC1OCDpMaiNdCvJslJjfBnt18MLkJdvEEFiaBDiPRn58kiCdwLLQVySHeCuLB+iPQS2QL8XYQDxYdgQYiFcTbQzxYaQQuUKSGeCeIByuNwAWKnCHeBeJdvTek80wz7xeFfqARjoVLEhWIB/1AoR8o9AOFfqA3H3zdS34z/9GZmycme8meFcBKYBWw/YRNby7th9W/dXP5+p/5Rq2vv9A+2Vr+iiZbyw6JR+pR7tHKo7VHG4+2Hu08KgY03lp+RuOt5Wc03lp26ODR0aN6QOOtZZex8Qe2Hp09unh09Rm7AU22lj0LwCKwBEyAKbAc2ArYMOz3tzQHJ0xvHj0bvDC9eVySoYRoFbA9ZDhghvmXgx0hWg3sBBmaRRlaiHYGdoEM10UZOh8tZMCCzxDiknEICaIJMIUM+aIMK4i2BraBDNtFGXYQrQBWQoZqUYY9RDsAO0KGeslIhxNEa4C1kOG8KMMFol2BdT5DzJZkiMFHixFYggyyZByiQrQc2AoyLOp8ETpfhM4XofPFRZ0vQueL0PkidL5489y3tpb/+79+/5Fvbm8H3oLVwE7AGmAtsDOwy6KSgA0jtL6U+ZKksMSaCWyYoPUlgQy6KAPYMEHrS2vIsKEM86dPEtgwQetLBWQoF2UAGyZofekAGY6LMsACnKD1pQYytIsywAKcoPWlK2TolmQQWIAFWp9En0HSogywAAu0Pskhw2pRBliABVqfbCHDblEGWIAFWp9UkGG/KAMswAIXfVJDhtOiDLAAC1z0yRkyYOeD7wbz0aDzKXQ+xc43z6DQ+RQ6n0LnU+x8LgN0PoXOp9D59Oa5d+PeOv/I9vblVbcjd8AKYCWwCth+wqb3/e9fje/7nz8ivWhT+f2X1043leef6RpeNN5Udkg8Uo9yj1YerT3aeLT1aOdRMaDxpvIzejv+r2fbq9XwovGmskMHj44e1QMabyrfzmFAjT+w9ejs0cWjq8/YDWi8qfw0//hs9vKq261gABaBJWACTIHlwFbABmtMr3X8k+fv57M72wIb/DJ9e+A5K38IeDDPdG/Zs8Es073lr+zD6MefBrt8GP34Uw1sMMyHUTGal1O9sRbO5QzsAuc3uObD87/u9oKzwUQfJzvNng2W+TjZab79998eupD8/x4EmPp6hHxRhhVEWwPbQIbtogw7iFYAKyFDddd+Ye+HMhyAHf3whtrbL5zgtBpgLZzq2dsvXOBcrsA6f34xW1LcGPzZxQgs+TOOsiiDQrQc2AoyrBdl2EC0LbAdZCgWZSghWgVsDxlufvrWFvX7j9/con4/v26JNbATsAZYC+wM7PLiRPq8Oxgwdp6lzJsyhZdy3xjYLUHfSuKLm/TlVG8sh3NZAVvD+W3g/MBKCXpSKuD8SogHxkl7YAeId4R4sL4laESpgXgtxDvDsRdgV4jX+XiS+WMF2o5EH08SxIP1S6DJSA7xVt4vsvbekA2wrfeL7OD8YG0SaCBSwfntId4BjoXrHKkh3gniwYIkLbAzxLtAvCsc23mmmY+n0A8U+oFCP1DoB6oQDxYbhasWXUO8wQcfH78+cPXOXcTp9uUlt8N2wApgJbAK2H7Cpner/Q3Ib7xb/fDVzuNt6a9osi3tkHikHuUerTxae7TxaOvRzqNiQONt6Wc03pZ+RuNtaYcOHh09qgc03pZ2GRt/YOvR2aOLR1efsRvQZFvaswAsAkvABJgCy4GtgA3D/mvb0s+vmtx3ejZ4YXrfuSRDCdEqYHvIcMAMflvaR6uBnSBDsyhDC9HOwC6Q4bqoSp2PFjJgwWcIcUmGkCCaAFPIkC/KsIJoa2AbyLBdlGEH0QpgJWSoFmXYQ7QDsCNkqJd4KZwgWgOshQznRRkuEO0KrPMZYrakSjH4aDECS5BBFmVQiJYDW0GGRZ0vQueL0PkidL64qPNF6HwROl+EzhdvnruzLW3fMU93tLcjb9FqYCdgDbAW2BnYZVFNwIcRel/KfE1SWOL+BD5M0PuSQAZdlAF8mKD3pTVk2FAG2Jf20aD3pQIylIsygA8T9L50gAzHRRlgBU7Q+1IDGdpFGWAFTtD70hUydEsyCKzAAr1Pos8gaVEGWIEFep/kkGG1KAOswAK9T7aQYbcoA6zAAr1PKsiwX5QBVmCBqz6pIcNpUQZYgQWu+uQMGbDzwb60jwadT6HzKXY+2Jf20aDzKXQ+xc4H+9I+GnQ+hc6nN8+N3wV+47/bzK0sugNWACuBVcD2Eza90//46rfe6X/88trJvvQb94NWzy8a70s7JB6pR7lHK4/WHm082nq086gY0Hhf+hmN96XfuN+1en7ReF/aoYNHR4/qAY33pW/nMKDGH9h6dPbo4tHVZ+wG9GH8X8+/MTp7edXtXjAAi8ASMAGmwHJgK2A3a3zdgfA/BP1Vnn47t2eDUabfzn0LfWMlHFsB20O8A8Q7wrE1sBPEG/wx3tUeDDLewT4DGywy3tW+3i9l508rZMCCP9UQ74YOCcIIMIXQ+f3QKwizBraB0Nv7oXcQpgBWQujKeyHs4dgDsCPEqyHeCY5tgLUQ7wzxLnDsFVjn48Xsbilj8GFiBJYgtNwPrRAmB7aC0PebS4TmEqG5RGgusbgfGvpMhD4Toc/Em2e+tY38jQfBP84vMWIN7ASsAdYCOwO7eKdFcFWE9pMy/9+n4OMlsFKCnpME4g3+Ge97Dv4Z73GugA3+Ge97biDeFo7dASsgXgn/LzglQXdJB/h/jxAPVqQE3SU1EK+FeGc4FrpLukK8zscTWIYEWopEH08SxIO1R6CPSA7xVn58Ze3HUjbAtn58ZQfxCji2BFZBvD38v7DKCFyZSA3/7wniwSojLbAzxIN+INAPBPqBQj9Q6AcK/UChHyj0A1WIB+uJwoWHriHebRH5+tHm+b3qbT2ZfLLZswJYCawCtp+wyZ3k4+tXv/FO8suR30/2jJ/ReM/YI/FIPco9Wnm09mjj0dajnUfFgEZ7xgMa7RkPaLRn7NHBo6NH9YBGe8Y+Y+MPbD06e3Tx6OozdgMa7xkDC8AisARMgCmwHNgK2DDsv7JnPLxqvGcMbPDCZM8YM8zvmEqIVgHbQ4bDogxHiFYDO0GGZlGGFqKdgV0gw3XROHQ+WsiABZ8hxCUZQoJoAkwhQ74owwqirYFtIMN2UYYdRCuAlZChWjLSYQ/RDsCOkKFelOEE0RpgLWQ4L8pwgWhXYJ3PELMl4xCDjxYjsAQZZFEGhWg5sBVkWNT5InS+CJ0vQueL3PncnjFEg84XofPFm+f+6Y8yvxx4C1YDOwFrgLXAzsAuS6wZwYYRWl/KfElSWJIhgQ0TtL4kkEEXZQAbJmh9aQ0ZNpThjfvdZYgGrS8VkKFclAFsmKD1pQNkOC7KAAtwgtaXGsjQLsoAC3CC1peukKFbkkFgARZofRJ9BkmLMsACLND6JIcMq0UZYAEWaH2yhQy7RRlgARZofVJBhv2iDLAAC1z0SQ0ZTosywAIscNEnZ8iAnc9lgM4n0PkUOp9i55tnUOh8Cp1PofMpdj6XATqfQudT6Hx689xky9g9HO5XFt0BK4CVwCpg+wmb3ug/vPqtN/oPX1473TKef5R5eNGoOXkkHqlHuUcrj9YebTzaerTzqBjQaMt4QJMt4/lHmYcXjbaMPTp4dPSoHtBoy/jlHAbU+ANbj84eXTy6+ozdgCZbxu6jzC+vut0KBmARWAImwBRYDmwFbLDG++dPavhP2w5Omb414NnglelbA7fooxq5H9CCaBWwPWQ4vGS4sSMcWwM7QbzBNB9Hr2vh2DOwC8S7UgXmPyebdT5ayIAFnyHEXxvBkCCSAFOInv9q9BVEWgPbQPTtr0bfQaQCWAnRqyXuC3uIdgB2hAy1d184wbENsBbinSHeBY69Aut8vJgtcV8MPlqMwBJkkEUZFKLlwFaQYb0oA3SpCF0qQpeKxa+5MEKHitChInSoOHjp45tv3MJ/+PCtDzK/HHmLVgM7AWuAtcDOwC5U8fm8ieDBCH0sZb4mKXifJ3Bcgs6VBOIpxAN/JehVaQ3xNks8l8BfCfpVKiBDuSgDeCxBv0oHyHCEmsAqmKBfpQbitRAPVsEE/SpdIV7n4wmseQLdSaKPJwniwSon0Iskh3griAfrmkDnkS3E20E8WMkEeo1UEG8P8WDdErgakhrinSAerFsCV0NyhngXiAc9Q6BnKPQMhZ6h0DMUeoZCz1DoGQo9Q6FnKPQMHXzw/Jnnh/5GEe5rb6+5HbcDVgArgVXA9hM2va+1O9nfdl/79bWTDeyvaLKB7ZB4pB7lHq08Wnu08Wjr0c6jYkDjDexnNN7AfkYvQ7/36ODR0aN6QOMNbJex8Qe2Hp09unh09Rm7AU02sD0LwCKwBEyAKbAc2ArYMOy/toH9OJ+l2RbY4IXpXeqSDCVEq4DtIcMBM/gNbB+tBnaCDM2iDC1EOwO7QIbroip1PlrIgAWfIcQlGUKCaAJMIUO+KMMKoq2BbSDDdlGGHUQrgJWQoVqUYQ/RDsCOkKFe4qVwgmgNsBYynBdluEC0K7DOZ4jZkirF4KPFCCxBBlmUQSFaDmwFGRZ1vgidL0Lni9D54qLOF6HzReh8ETpfvHnun//Q88uRt2g1sBOwBlgL7Azssqgm4MMIvS9lviYpLHF/Ah8m6H1JIIMuygA+TND70hoybJZUKYEPE/S+VECGclEG8GGC3pcOkOFIGfyHniEa9L7UQIZ2UQZYgRP0vnSFDN2SDAIrsEDvk+gzSFqUAVZggd4nOWRYLcoAK7BA75MtZNgtygArsEDvkwoy7BdlgBVY4KpPashwWpQBVmCBqz45QwbsfP5DzxANOp9C51PsfP5DzxANOp9C51PsfP5DzxANOp9C59Ob58Y72G/dh579yqI7YAWwElgFbD9h0zt9+9mt33an//UHuyY72G/nz28NLxo1J4/EI/Uo92jl0dqjjUdbj3YeFQMa72A/o/EO9tv5h56HF413sB06eHT0qB7QeAf7dg4DavyBrUdnjy4eXX3GbkDjHey37kPPL6+63QsGYBFYAibAFFgObAXsZo3RJ4kHb0w+6QxscMfkk84Qr4RjK2B7iHeAeEc4tgZ2gngNxGvh2DOwC8S7vsT7svvlbuhdmJABCz50iHdDhwRhBJhC6Hwa2v2mM4RZA9tA6K0vcNjBsQWwEuJVEG8Pxx6AHSFeDfFOcGwDrIV4Z4h3gWOvwDofL2Z3Rz0GHyZGYAlCy/3QCmFyYCsIvb5rqAgdJUJHidBRInSUCB0lQkeJ0FHizSjf/PXm13xD/TS/hIg1sBOwBlgL7AzsAv8+eClCp0mZ//dT8PESGChBe0kC8RTigWsS9JS0hnibuyZN4JoE7SUVELq8HxoMlKDTpAOEPk5D++e4fRhoOqmB0C0UGFanBE0nXSFe5+MJLEkCnUaijycJ4sE6JNBeJId4K4gHi49AT5EtxNvdHXWBdUigvUgFoff3Q8OSJHDtIjWEPt01lMDqJHAZI2cIDR1FoKMIdBSFjqLQURQ6ikJHUegoCh1FoaModBSFjqI3o3z9WPQHf7P5rI8/Fw2sAFYCq4DtJ2x6s/nm1W+92XzzNeZ4W/krmmwrOyQeqUe5RyuP1h5tPNp6tPOoGNB4W/kZjbeVn9F4W9mhg0dHj+oBjbeVXcbGH9h6dPbo4tHVZ+wGNNlW9iwAi8ASMAGmwHJgK2DDsN99oygbnDDdVvZs8MJ0W3lJhhKiVcD2kOGwKMMRotXATpChWZShhWhnYBfIcKUMsK3sooUMWPAZQlySISSIJsAUMuSLMqwg2hrYBjJsl4xD2EG0AlgJGapFGfYQ7QDsCBnqRRlOEK0B1kKG86IMF4h2Bdb5DDFbMtIx+GgxAkuQQRZlUIiWA1tBBux8sK3so0Hni9D5InY+9yFg6HwROl+EzhdvnvvWtnL1+w+/++6//+v37/hO+Hb0LWIN7ASsAdYCOwO7LKoLeDFC/0uZr0sKSzIk8GKC/pcEMuiiDODFBP0vrSHDZok/E3gxQf9LBWQoF2UALybof+kAGY6LMsAqnKD/pQYytIvGAVbhBP0vXSFDtySDwCos0P8k+gySFmWAVVig/0kOGVaLMsAqLND/ZAsZdktGWmAVFuh/UkGG/aIMsAoLXPlJDRlOizLAKixw5SdnyLCo8wl0PoHOp9D5dFHnU+h8Cp1PofPpos6n0PkUOp9C59Ob5ya/qvjo7vbdyqI7YAWwElgFbD9h07v9/s7+N97tv/3y2unW8vyN9uFF461lh8Qj9Sj3aOXR2qONR1uPdh4VAxpvLT+jydby7IMB1fCi8dayQwePjh7VAxpvLd/OYUCNP7D16OzRxaOrz9gN6Fe2lm+vut0PBmARWAImwBRYDmwF7GYNfAszG2wy3WX2bDDKdJf5bugSwlTA9hD68BL6xo5wbA3sBPEaiNfCsWdgF4h3vf+vdz5MyIAFHzrEu6FDgjACTCF0fj/0CsKsgW0g9PZ+6B2EKYCVELq6H3oPYQ7AjhC69rYIJzi2AdZCvDPEu8CxV2Cdjxezu/96DD5MjMAShJb7oRXC5MBWEPp+y4nQciK0nAgtJ95vORFaToSWE6HlxJtnvrkj/Ybvw9/OrzxiDewErAHWAjsDu9yvBDgsQldKma9ECt7FCWyVoBUlgXgK8cBLCfpPWkO8zd1/PYGXEvSfVEDo8n5o8FKC/pMOEPp4PzSsZAlaUWogdHs/NCxqCbpSukLo7m5ogUVNoCtJ9KEleVsIrGQCrUhyiLeCeLB8CfQf2UK83f1/HZYvgf4jFYTe3w8Ny5fA1Y/UEPp0PzSsZAIXQnKG0PdbjkDLEWg5Ci1Hw93QCt1HofsodB+F7qPQfRS6j0L30Zt9bCP7z3+qm+J/2EX2J1tofmdt+ZOF/59//Jc/f9nn/uDufJ8Pn+xze1YAK4FVwPYTNr3z7e9tf+Od77uvMcf73F/RZJ/bIfFIPco9Wnm09mjj0dajnUfFgMb73M9ovM/9jMb73A4dPDp6VA9ovM/tMjb+wNajs0cXj64+YzegyT63ZwFYBJaACTAFlgNbARuG/dc+Pv38qsk+t2eDF6b73EsylBCtAraHDAfM4D8+7aPVwE6QoVmUoYVoZ2AXyHBdVKXORwsZsOAzhLgkQ0gQTYApZMgXZVhBtDWwDWTYLsqwg2gFsBIyVIsy7CHaAdgRMtRLvBROEK0B1kKG86IMF4h2Bdb5DDFbUqUYfLQYgSXIIIsyKETLga0gw6LOF6HzReh8ETpfXNT5InS+CJ0vQueLN8/9ho9P3468RauBnYA1wFpgZ2CXRTUBH0bofSnzNUlhifsT+DBB70sCGXRRBvBhgt6X1pBhs6RKCXyYoPelAjKUizKADxP0vnSADMdFGWAFTtD7UgMZ2kUZYAVO0PvSFTJ0SzIIrMACvU+izyBpiZcEVmCB3ic5ZFgtygArsEDvky1k2C2qEqzAAr1PKsiwX5QBVmCBqz6pIcNpUQZYgQWu+uQMGRZ1PoHOJ9D5FDqfcuebPw0OnU+h8yl0Pl3U+RQ6n0LnU+h8evPcu/HO4Dt3p+9WFt0BK4CVwCpg+wmb3um/f/Vb7/Tff3ntdI979lXYcXjReI/bIfFIPco9Wnm09mjj0dajnUfFgMZ73M/o7fi/nr17Uw0vGu9xO3Tw6OhRPaDxHvftHAbU+ANbj84eXTy6+ozdgH5lj/v2qtu9YAAWgSVgAkyB5cBWwG7W+NYe91d5usft2WCU6R73JPT8k8UlhKmA7SH04SX0jR3h2BrYCeI1EK+FY8/ALhDver+qnQ8TMmDBhw7xblVDgjACTCF0fveswwrCrIFtIPT2/lnvIEwBrITQ1f2z3kOYA7AjhK69LcIJjm2AtRDvDPEucOwVWOfjxezuvx6DDxMjsASh5e6ARYUwObAVhL7fciK0nAgtJ0LLifdbToSWE6HlRGg58eaZb+1xv/vGHvf7+ZVHrIGdgDXAWmBnYJf7RQaHRehKKfOVSMG7OIGtErSiJBBPIR54KUH/SWuIt7n7ryfwUoL+kwoIXd71VwIvJeg/6QChj/fPGlayBK0oNRC6vX/WsKgl6ErpCqG7u2ctsKgJdCWJPrQkbwuBlUygFUkO8VYQD5Yvgf4jW4i3u/+vw/Il0H+kgtD7uwMmsHwJXP1IDaFP988aVjKBCyE5Q+jL/bOGliPQchRajoa7Z63QfRS6j0L3Ueg+Ct1HofsodB+92Weyx/3e9rjf2x73e9vjfj/scT88zv+Xm9Umm9yeFcBKYBWw/YRNb337u5nfeOv74WvM8Sb3VzTZ5HZIPFKPco9WHq092ni09WjnUTGg8Sb3Mxpvcj+j8Sa3QwePjh7VAxpvcruMjT+w9ejs0cWjq8/YDWiyye1ZABaBJWACTIHlwFbAhmH/tU3u51dNNrk9G7ww3eRekqGEaBWwPWQ4YAa/ye2j1cBOkKFZlKGFaGdgF8hwXVSlzkcLGbDgM4S4JENIEE2AKWTIF2VYQbQ1sA1k2C7KsINoBbASMlSLMuwh2gHYETLUS7wUThCtAdZChvOiDBeIdgXW+QwxW1KlGHy0GIElyCCLMihEy4GtIMOizheh80XofBE6X1zU+SJ0vgidL0LnizfP/YZN7tuRt2g1sBOwBlgL7Azssqgm4MMIvS9lviYpLHF/Ah8m6H1JIIMuygA+TND70hoybJZUKYEPE/S+VECGclEG8GGC3pcOkOG4KAOswAl6X2ogQ7soA6zACXpfukKGbkkGgRVYoPdJ9BkkLfGSwAos0PskhwyrRRlgBRbofbKFDLtFVYIVWKD3SQUZ9osywAoscNUnNWQ4LcoAK7DAVZ+cIcOizifQ+QQ6n0LnU+58fpPbR4POp9D5dFHnU+h8Cp1PofPpzXO/ssntVhbdASuAlcAqYPsJm97pf3w1u9P/co//+g/9ndXz4Ycvr/n+1ceXe62jR7VHJ48aj1qPzh5dPLp61HnU37Z6FoBFYAmYAFNgObAVsDWwDbACWAmsArYHBsOawbhmMLAZjGwGQ5vB2GYwuBmMbgbDG2DcAoxbgHELMG4Bxi3AuAUYtwDjFmDc+hs9z3bAYHwDjG+A8Q0wvgHGN8D4BhjfAOMbYHzjUNOn0RaZAsuBrYDdajq6zN4A2wLbASuAlcAqYHtgB2BHYDWwE7AGWAvsDOwC7Aqs8yxlwAKwCCwBE2AKLAe2AgY+SOCDBD5I4IMEPkjggwQ+SOCDBD5I4IMEPkjggwQ+SOCDBD5I4IMEPkjgAwEfCPhAwAcCPhDwgYAPBHwg4AMBHwj4QMAHAj4Q8IGADwR8IOADAR8I+EDABwI+EPCBgA8EfCDgAwEfCPhAwQcKPlDwgYIPFHyg4AMFHyj4QMEHOvhgtH7oFtgOWDFhkwvip9evphfEw/r3Rfj+1eRifvatkofn1zyOH4F8M3sY8PjyouF8ao9OHjUetR6dPbp4dPWo8yjLgAVgEVgCJsAUWA5sBWwNbAOsAFYCq4DtgR2AwbhmMLAZjGwGQ5vB2GYwuBmMbgbDG2DcAoxbgHELMG4Bxi3AuAUYtwDjFmDcwhbYDhiMb4DxDTC+AcY3wPgGGN8A4xtgfAOMbxxq+vHlYeI41PTjyzZ9zIGtgA01/fhx1HzeuU2Al1fdjtwC2wErgJXAKmB7YAdgR2A1sBOwBlgL7AzsAuwKrPMsZcACsAgsARNgCiwHtgK2BgY+SOCDBD5I4IMEPkjggwQ+SOCDBD5I4IMEPkjggwQ+SOCDBD5I4IMEPhDwgYAPBHwg4AMBHwj4QMAHAj4Q8IGADwR8IOADAR8I+EDABwI+EPCBgA8EfCDgAwEfCPhAwAcCPhDwgYAPFHyg4AMFHyj4QMEHCj5Q8IGCDxR8oDcfjB4Q2wLbARt88PD6y3NT08vph1f0/vLDH+wa+etDZKvPP/7l3ycPkX05aHqp/e5hfqn99TVPH8Yvepxfat9eNJxs7dHJo8aj1qOzRxePrh51HvWX2p4FYBFYAibAFFgObAVsDWwDrMCBmX8gqoQjK2B7YAdgMNIZDHUGY53BYGcw2hkMdwbjncGAh4BVmX9KBcY2wNgGGNsAYxtgbAOMbYCxDTC2/eW4ZztgBTAY8QAjHmDEA4x4gBEPMOIBRjzAiMehpg+vx+9lDy8cv5cNbAVsDWwDbAtsB6wAVgKrgO2BHYAdgdXATsAaYC2wM7ALsCuwzrOUAQvAIrAETICBDxL4IIEPEvgggQ8S+CCBDxL4IIEPEvgggQ8S+CCBDxL4IIEPEvgggQ8S+CCBDxL4IIEPBHwg4AMBHwj4QMAHAj4Q8IGADwR8IOADAR8I+EDABwI+EPCBgA8EfCDgAwEfCPhAwAcCPhDwgYAPBHwg4AMFHyj4QMEHCj5Q8IGCDxR8oOADBR8o+EDBBwo+0MEHD6+/fDpgevVtn9yAN7P71e6RVrtHWO08WwFbv7DRBc5b9+6TP3ILbAesAFYCq4DtgR2AHYHVwE7A2mc2efP/3exxn371u71qtPp5dgXWedavfp4FYBFYAibAFFgObAVsDWwDbAtsB6wAVgKrgIELErggHeHYGtgJWAOsBQY+SOCDBD5I4AMBHwj4QMAHAj4Q8XUR6A8CPhDwgYAPBHwg4AMBHwj4QMAHAj6QPbADMPCBgA8EfCDgAwEfCPhAwAcCPhDwgYIPFHyg4AMFHyj0A4V+oOADBR8o+EBhVVBYFRRWBR18gKvf03j1e/dx2XtPz7/ae2cZq55fM+n0j7Pv99m/vGg42YNHR49qj04eNR61Hp09unh09ajzKMuABWARWAImwBRYDmwFbAtsB6wAVgKrgMGoZjCsGYxrBgObwchmMLQZjG0Gg5vBuAUYtwDjFmDcAoxbgHELMG4Bxi3AuIU1sA0wGN8A4xtgfAOMb4DxDTC+AcY3wPgGGN841Gp2nf3krh5zYCtga2AbYFtgO2AFsBJYBWwP7ADsCKwGdgI2GP/u+/zx/PKq25EXYFdgnWcpAxaARWAJmABTYDmwFbA1sA2wLbAdsAJYCawCBi5I4IJ0xJF8mn+ICjKcgDXAWmDgjATOSOCMBM4QcIaAMwScIeAMEV8pgf4gOVZv/sUd4BUBrwh4RcArAl4R8IqAVwS8IntgB2BHYOAMAWcIOEPAGQLOEHCGgDMEnKHgDAVnKDhDwRkKPUOhZyj0DAUfKPhAYeVQWDkUVg4dfIBX3vbDkeMr7+eDqqc3v97N9y8vGpIdPDp6VHt08qjxqPXo7NHFo6tHnUf9lbNnAVgEloAJMAWWA1sB2+KwzPdsd3BkAawEVgGDcc5goDMY6QyGOoOxzmCwMxjtDIY767Aq8z1bGNsAYxtgbAOMbYCxDTC2AcY2wNj2V9eebYBtgcGIBxjxACMeYMQDjHiAEQ8w4gFGPA61ml1dv3FXkTmwFbA1sA2wLbAdsAJYCawCtgd2AHYEVgM7AWuAtcDOwC7ArsA6z1IGLACLwBIwAQY+SOCDBD5I4IMEPkjggwQ+SOCDBD5I4IMEPkjggwQ+SOCDBD5I4IMEPkjggwQ+SOCDBD4Q8IGADwR8IOADAR8I+EDABwI+EPCBgA8EfCDgAwEfCPhAwAcCPhDwgYAPBHwg4AMBHwj4QMAHAj4Q8IGADxR8oOADBR8o+EDBBwo+UPCBgg8UfKDgAwUfKPhABx/gtbP99Nw/+a51vxK+pZXwLayEnq2ArW8Bn8ZXP/Mvsd+MXjZaHb/Cx9EnG3bACmAlsOrl/O6cyh7+iwOwI2SogZ2ANcBaYGdgF2BXYJ1n/XrpWQAWgSVgAkyB5cBWwNbANsC2I7t82TSZf8PNDvyUCoIlwcEpj5NPHHh2AHYEVpPz5t+ce/ImSw2wFtgZ2AXYFVjnmWTAArAILAETYNBWBNqKQFuRNbANsC2wHbACWAmsAgYNQ6BhyBFYDQx8IOADAR8I+EDABwI+EPCBgg8UfKDgAwUfKPhAwQcKPlDwgYIPFHyg4AMFH+hLi4AF9R0uqOOvuAlP754Pf3NviRm96jYLn5l9l+7LgfNvPX550e2MPco9Wg3ozlmtb68Zjto4ssWznMbZ+fSFR6VHlUd7jw4eHT2qPTp51HjUenT26OLR1aPOoywDFoBFYGnkG1r1MgFjZUowJ3hzyfiTnzOXZOuXF90O3ADbAhus8fDx28tgVry86HZgCaxy7sz2Hh08OnpUe3TyqPGo9ejs0cWjq0edQyHzKHgUPUoeiUfqUe7RyiPfK4JvFmHr0c6jwqPSIz/awY928KMd/GgHP9rBj3bwox38aAc/2sGPdvCjHfxoRz/a0Y929KMd/WjHl1YweorgpRWMvtfnpRWMbh5WBNcENwS3Nzh6l3VHsCBYUsyK4J7ggeCRYE3wRLAh2BI8E7wQvBLsAKaMYCAYCSaCQlAJ5mCbtCK4Jrgh+OKQyYfEARYES4IVeCntCR4IHgnWBE8EG4ItwTPBC8ErwQ6gZAQDwUgwERSCSjAnuCK4JrghSD1EqIcI9RApCZJDhBwi5BAhhwg5RMghQg4RcoiQQ4QcIuQQIYcoOUTJIUoOUXKIkkOUHKLkECWHKDlEySFKDlFyiN4c8gCfLLdfL/nn3yd9/5xl9NXjSjAnuBrgw+St0gmcnuSHu6dlL//Hv3/+/Ev64Zcf/vTH//P55798jp//+td/fPevP/3H336x36N5/WrEv/v585/t6uLhU2y+HD1TusdPkj+CoPr4SfesPPXKEyghvfkULm9I6d58ikdSYt0rLSrnXulIUX3TnwEp3dv+33mLh7ztDyGle9cf8g4PedcfQkr3vj/kPR7yvj+ElQ+98gGUbP3wupe++tVrD5+y3QONXFaYtmftYNqJtca0C2vXXgsBtRBNU9Zy0zasbU0rWatMO7JWm9aydjatQy1mvRYTa2LaijWrdeRaR6t15FpHq3U8s9aX+VPKUEvBNGFNTVuztjGtYK007cDa0bSGtda0K2t9mT9JRE2SaTlrK9O2rO1Mq1jbm1azdjKNay1Wa+Vaq9VaudZqtVautVqtlcc9PDx+Kh6oQZa9UqNy6pUrKl2vZCuU+ibwaE0AtcK0PWsH006sNaZdWOvP0JoAaX0TeLQmgFpu2oa1rWkla5VpR9Zq01rWzqZ1qPVN4NGaAGpiGtc6Wq0j1zparSPXOlqt+yaAWl9mawKkJXNR3wRQU9PWrG1MY/sl81/fBFA7mtaw1prG9kzmz74JkNY3AbuIYG1l2pa1nWkVa3vTeBKJzSLhWovVWrnWarVWrrVarZVrrVZr5XHvHp5s2tLFUD9tn2zaolaYtmftYNqJtca0C2vXXuunLV6YRdOUtdy0DWtb00rWKtOOrNWmtaydTetQ66ftk01b1MQ0rnW0WkeudbRaR651tFr30xa1vsw2bUnrp+2TTVvU1LQ1axvTCtZK0w6sHU1rWGtNu7Jm/uynLWn9tH2yaYvayrQtazvTKtb2ptWsnUzjWovVWrnWarVWrrVarZVrrVZr5XHvHt7YtKU7iH7avrFpi1ph2p61g2kn1hrTLqxde62ftnjXFE1T1nLTNqxtTStZq0w7slab1rJ2Nq1DrZ+2b2zaoiamca2j1TpyraPVOnKto9W6n7ao9WW2aUtaP23f2LRFTU1bs7YxrWCtNO3A2tG0hrXWtCtr5s9+2pLWT9s3Nm1RW5m2ZW1nWsXa3rSatZNpXGuxWivXWq3WyrVWq7VyrdVqrTzu3cNbm7Z0F99P27c2bVErTNuzdjDtxFpj2oW1a6/105a0ftq+tWmLWm7ahrWtaSVrlWlH1mrTWtbOpnWo9dP2rU1b1MQ0rnW0WkeudbRaR651tFr30xa1vsw2bUnrp+1bm7aoqWlr1jamFayVph1YO5rWsNaadmXN/NlPW9L6aWtvTbG2Mm3L2s60irW9aTVrJ9O41mK1Vq61Wq2Va61Wa+Vaq9Vaedy7h3c2bemdtH7avrNpi1ph2p61g2kn1hrTLqxde62ftqT10/adTVvUctM2rG1NK1mrTDuyVpvWsnY2rUOtn7bvbNqiJqZxraPVOnKto9U6cq2j1bqftqj1ZbZpS1o/bd/ZtEVNTVuztjGtYK007cDa0bSGtda0K2vmz37aktZPW3t7mLWVaVvWdqZVrO1Nq1k7mca1Fqu1cq3Vaq1ca7VaK9dardbK4949vLdpS+9m99P2vU1b1ArT9qwdTDux1ph2Ye3aa/20Ja2ftu9t2qKWm7ZhbWtayVpl2pG12rSWtbNpHWr9tH1v0xY1MY1rHa3WkWsdrdaRax2t1v20Ra0vs01b0vpp+96mLWpq2pq1jWkFa6VpB9aOpjWstaZdWTN/9tOWtH7a2hYNayvTtqztTKtY25tWs3YyjWstVmvlWqvVWrnWarVWrrVarZXHvXv4YNP2G1tNH2zaolaYtmftYNqJtca0C2vXXuunLWn9tP1g0xa13LQNa1vTStYq046s1aa1rJ1N61Drp+0Hm7aoiWlc62i1jlzraLWOXOtote6nLWp9mW3aktZP2w82bVFT09asbUwrWCtNO7B2NK1hrTXtypr5s5+2pPXT9oNNW9RWpm1Z25lWsbY3rWbtZBrXWqzWyrVWq7VyrdVqrVxrtVorj3v38NGm7Ueeth9t2qJWmLZn7WDaibXGtAtr117rpy1p/bT9aNMWtdy0DWtb00rWKtOOrNWmtaydTetQ66ftR5u2qIlpXOtotY5c62i1jlzraLXupy1qfZlt2pLWT9uPNm1RU9PWrG1MK1grTTuwdjStYa017cqa+bOftqT10/ajTVvUVqZtWduZVrG2N61m7WQa11qs1sq1Vqu1cq3Vaq1ca7VaK4979/i6n7aP/PCGaTvWCtP2rB1MO7HWmHZh7dprIaAWomnKWm7ahrWtaSVrlWlH1mrTWtbOpnWoxazXYmJNTONaR6t15FpHq3XkWkerdTyz1pe5n7aopWCasKamrVnbmFawVpp2YO1oWsNaa9qVNfOnRNQkmZaztjJty9rOtIq1vWk1ayfTuNZitVautVqtlWutVmvlWqvVWnncu8cHm7b4DNTatB1rhWl71g6mnVhrTLuwdn20Z65Q66etPXPFWm7ahrWtaSVrlWlH1mrTWtbOpnWo9dPWnrliTUzjWkerdeRaR6t15FpHq3U/bfmZq0d75gq1ftraM1esqWlr1jamFayVph1YO5rWsNaadmXN/NlPW37myrSctZVpW9Z2plWs7U2rWTuZxrUWq7VyrdVqrVxrtVor11qt1srj3j3aU1KP/JSUaTvWCtP2rB1MO7HWmHZh7fpoT0mh1k9be0qKtdy0DWtb00rWKtOOrNWmtaydTetQ66etPSXFmpjGtY5W68i1jlbryLWOVut+2vJTUo/2lBRq/bS1p6RYU9PWrG1MK1grTTuwdjStYa017cqa+bOftvyU1OOXR635KSnTtqztTKtY25tWs3YyjWstVmvlWqvVWrnWarVWrrVarZXHvXu0p6Qe+Skp03asFabtWTuYdmKtMe3C2vXRnpJCrZ+29pQUa7lpG9a2ppWsVaYdWatNa1k7m9ah1k9be0qKNTGNax2t1pFrHa3WkWsdrdb9tOWnpB7tKSnU+mlrT0mxpqatWduYVrBWmnZg7Whaw1pr2pU182c/bfkpKdNy1lambVnbmVaxtjetZu1kGtdarNbKtVartXKt1WqtXGu1WiuPe/doT0k98lNSpu1YK0zbs3Yw7cRaY9qFteujPSWFWj9t7Skp1nLTNqxtTStZq0w7slab1rJ2Nq1DrZ+29pQUa2Ia1zparSPXOlqtI9c6Wq37actPST3aU1Ko9dPWnpJiTU1bs7YxrWCtNO3A2tG0hrXWtCtr5s9+2vJTUqblrK1M27K2M61ibW9azdrJNK61WK2Va61Wa+Vaq9VaudZqtVYe9+7RnpJ65KekTNuxVpi2Z+1g2om1xrQLa9dHe0oKtX7a2lNSrOWmbVjbmlayVpl2ZK02rWXtbFqHWj9t7Skp1sQ0rnW0WkeudbRaR651tFr305afknq0p6RQ66etPSXFmpq2Zm1jWsFaadqBtaNpDWutaVfWzJ/9tOWnpEzLWVuZtmVtZ1rF2t60mrWTaVxrsVor11qt1sq1Vqu1cq3Vaq087t2jPSX1yE9JmbZjrTBtz9rBtBNrjWkX1q6P9pQUav20taekWMtN27C2Na1krTLtyFptWsva2bQOtX7a2lNSrIlpXOtotY5c62i1jlzraLXupy0/JfVoT0mh1k9be0qKNTVtzdrGtIK10rQDa0fTGtZa066smT/7actPSZmWs7YybcvazrSKtb1pNWsn07jWYrVWrrVarZVrrVZr5Vqr1Vp53LtHe0rqkZ+SMm3HWmHanrWDaSfWGtMurF0f7Skp1Pppa09JsZabtmFta1rJWmXakbXatJa1s2kdav20taekWBPTuNbRah251tFqHbnW0WrdT1t+SurRnpJCrZ+29pQUa2ramrWNaQVrpWkH1o6mNay1pl1ZM3/205afkjItZ21l2pa1nWkVa3vTatZOpnGtxWqtXGu1WivXWq3WyrVWq7XyuHeP9pTUIz8lZdqOtcK0PWsH006sNaZdWLs+2lNSqPXT1p6SYi03bcPa1rSStcq0I2u1aS1rZ9M61Pppa09JsSamca2j1TpyraPVOnKto9W6n7b8lNSjPSWFWj9t7Skp1tS0NWsb0wrWStMOrB1Na1hrTbuyZv7spy0/JWVaztrKtC1rO9Mq1vam1aydTONai9VaudZqtVautVqtlWutVmvlcT88vf6UbZ74kQrTrqiF0GuhQS2un2wLGbXD04Ol461g066o9ekeLB1uT7ZPj5++/NgsuaXXvvy4KlQ6f7L33lGrnuz99Sd8v3tr2pm1rte+/AgdnubTpy+/3oWn+fTpy29T4Wnae42oVU/2fuITvr+3Ne3MWtdrX37NAwevv1m274EFbWtayVpl2oG1Y68ljmnfR/0pcUz7LulPX74UGhzx1N8cPOF1da/kqKx6ZYPKtlcyDmdfHfop44D2tZ+fvnxdJ2g700rU7CNB/HGM7sGefsKvx7AnvvmpS3tWmp8NtU9A86cQ7bPD/FlJ+xwXf5bCPgHFn/gI/WnzF6iUvcJfg2KfQuZPgNr+P+/B2c457xTaLga/k2jv//P7nfZeDN8P2bsYfNdmTwLy0zj2DB0/M2RXobwS2PUbr1f2ZB0/1WRPAfAOrO1Y8LvF9u4K39nalSCvwvYk/fNTzP9yk/7xpz/+/Ye/fC5++PkvP/7tH9/99fOff/n+1es/PLx9/+bD66eHNx/fvX739Oq7n79+u1YvfHz34e3rp49P71+/fv/Bvvr4p78j/18//fLLT/8HpX///MO/ff4ZpT//9NMvXyQ7Szux+vMv//H37/7+w98//1z/+J+fv3/18dV3//jXH/5qf71+9d1PP//4+W+//PDLjz/97ftXf/3hb//Wa3//3Kfohf/8qVf+mv7+4/ev3r3uX/t/P//8y4//OiJWiP/308//+8u3hf3p/wNQSwMECgAAAAAA4WJnXQAAAAAAAAAAAAAAAAkAAAB4bC9fcmVscy9QSwMEFAAAAAgA4WJnXdNHoRTlAAAAuAIAABoAAAB4bC9fcmVscy93b3JrYm9vay54bWwucmVsc62SQWsCMRCF/0qYeze7thQRoxcpeG3tDwjJ7GZxNwmZ0Xb/fYOiriDSw57Ce2He+2Bmuf7tO3HERG3wCqqiBIHeBNv6RsH37uNlDoJYe6u74FHBgATr1fITO815hFwbSeQMTwocc1xIScZhr6kIEX3+qUPqNWeZGhm12esG5aws32UaZ8B9pthaBWlrKxC7IeJ/skNdtwY3wRx69PygQv6EtCeHyDlUpwZZwdUieXqqIqeCfAwzmxKG8yzeQE7ybD5leJ2SgXjo8j6vEGf9rP5t0nqnE9ovTvnYxhRj+wIj7y5u9QdQSwECHgMUAAAACADhYmddBjYRdFYBAAALBQAAEwAAAAAAAAABAAAApIEAAAAAW0NvbnRlbnRfVHlwZXNdLnhtbFBLAQIeAwoAAAAAAOFiZ10AAAAAAAAAAAAAAAAGAAAAAAAAAAAAEADtQYcBAABfcmVscy9QSwECHgMUAAAACADhYmddK9l4CfkAAADeAgAACwAAAAAAAAABAAAApIGrAQAAX3JlbHMvLnJlbHNQSwECHgMKAAAAAADhYmddAAAAAAAAAAAAAAAACQAAAAAAAAAAABAA7UHNAgAAZG9jUHJvcHMvUEsBAh4DFAAAAAgA4WJnXSWZQYZVAQAAdQIAABAAAAAAAAAAAQAAAKSB9AIAAGRvY1Byb3BzL2FwcC54bWxQSwECHgMUAAAACADhYmddsYSRdnUBAACpAgAAEQAAAAAAAAABAAAApIF3BAAAZG9jUHJvcHMvY29yZS54bWxQSwECHgMUAAAACADhYmdd584r7D0BAACCAgAAEwAAAAAAAAABAAAApIEbBgAAZG9jUHJvcHMvY3VzdG9tLnhtbFBLAQIeAwoAAAAAAOFiZ10AAAAAAAAAAAAAAAADAAAAAAAAAAAAEADtQYkHAAB4bC9QSwECHgMUAAAACADhYmddThnmv34DAABGCgAAFAAAAAAAAAABAAAApIGqBwAAeGwvc2hhcmVkU3RyaW5ncy54bWxQSwECHgMUAAAACADhYmddnmTdM8ALAAA1ogAADQAAAAAAAAABAAAApIFaCwAAeGwvc3R5bGVzLnhtbFBLAQIeAwoAAAAAAOFiZ10AAAAAAAAAAAAAAAAJAAAAAAAAAAAAEADtQUUXAAB4bC90aGVtZS9QSwECHgMUAAAACADhYmddeotWURUFAAAgGQAAEwAAAAAAAAABAAAApIFsFwAAeGwvdGhlbWUvdGhlbWUxLnhtbFBLAQIeAxQAAAAIAOFiZ11RrCNlJgIAAMMFAAAPAAAAAAAAAAEAAACkgbIcAAB4bC93b3JrYm9vay54bWxQSwECHgMKAAAAAADhYmddAAAAAAAAAAAAAAAADgAAAAAAAAAAABAA7UEFHwAAeGwvd29ya3NoZWV0cy9QSwECHgMUAAAACADhYmddf6f5joVQAADRPAIAGAAAAAAAAAABAAAApIExHwAAeGwvd29ya3NoZWV0cy9zaGVldDEueG1sUEsBAh4DCgAAAAAA4WJnXQAAAAAAAAAAAAAAAAkAAAAAAAAAAAAQAO1B7G8AAHhsL19yZWxzL1BLAQIeAxQAAAAIAOFiZ13TR6EU5QAAALgCAAAaAAAAAAAAAAEAAACkgRNwAAB4bC9fcmVscy93b3JrYm9vay54bWwucmVsc1BLBQYAAAAAEQARAAcEAAAwcQAAAAA="
BASE_FILE <- file.path(tempdir(), "base_template.xlsx")
writeBin(base64enc::base64decode(BASE64_TEMPLATE), BASE_FILE)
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
