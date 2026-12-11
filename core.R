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
