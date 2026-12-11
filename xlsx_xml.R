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
