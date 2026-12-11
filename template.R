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
