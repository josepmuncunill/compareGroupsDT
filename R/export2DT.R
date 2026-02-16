#' Títol de la funció
#'
#' @description Explica què fa la funció.
#' @param res_tab objecte compareGroups
#' @return un htmlwidget DT
#' @export

export2DT <- function(res_tab) {





  # --- Helper per netejar p-values (accepta "<0.001", espais, etc.) ---
  clean_p <- function(x) {
    if (is.null(x)) return(NULL)
    suppressWarnings(as.numeric(gsub("[^0-9eE.-]", "", x)))
  }

  # --- 1) Export i lectura segura amb fitxer temporal ---
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(try(unlink(tmp), silent = TRUE), add = TRUE)  # ← garanteix neteja passi el que passi
  compareGroups::export2xls(res_tab, file = tmp, which.table = "both")

  descr_tmp <- readxl::read_xlsx(tmp, sheet = 1) %>% dplyr::rename(nom = ...1)
  avail_tmp <- readxl::read_xlsx(tmp, sheet = 2) %>% dplyr::rename(nom = ...1)

  # --- 2) Neteja de 'nom' (treu ":" per a files de variables) ---
  idx_chars <- grepl("[A-Za-z]", descr_tmp$nom)
  descr_tmp$nom[idx_chars] <- gsub(":", "", descr_tmp$nom[idx_chars])

  # --- 3) Converteix p-values a numèric (descr i avail) si existeixen ---
  p_cols_descr <- grep("^p$|p[-_. ]?value|p\\.overall|p\\.trend", names(descr_tmp), ignore.case = TRUE)
  for (col in names(descr_tmp)[p_cols_descr]) {
    if (!is.numeric(descr_tmp[[col]])) descr_tmp[[col]] <- clean_p(descr_tmp[[col]])
  }
  p_cols_avail <- grep("^p$|p[-_. ]?value|p\\.overall|p\\.trend", names(avail_tmp), ignore.case = TRUE)
  for (col in names(avail_tmp)[p_cols_avail]) {
    if (!is.numeric(avail_tmp[[col]])) avail_tmp[[col]] <- clean_p(avail_tmp[[col]])
  }

  # --- 4) Unió (manté l'ordre de descr_tmp) ---
  df_all <- dplyr::left_join(descr_tmp, avail_tmp, by = "nom")

  # --- 5) Grup pare/filles i color de fons altern per bloc ---
  df_all_1 <- df_all %>%
    dplyr::mutate(
      es_pare = !is.na(.data$method),
      group   = ifelse(es_pare, .data$nom, NA_character_)
    ) %>%
    tidyr::fill(group, .direction = "down") %>%
    dplyr::select(-es_pare)

  unique_groups <- unique(df_all_1$group)
  colors <- rep(c("lightgray", "white"), length.out = length(unique_groups))
  names(colors) <- unique_groups
  df_all_1$bgcolor <- colors[df_all_1$group]

  # --- 6) Selecció final (treu tècniques) ---
  df_all_2 <- df_all_1 %>%
    dplyr::select(-dplyr::any_of(c("Fact OR/HR", "select", "group")))

  # --- 7) Capçaleres: salt de línia abans de N= ---
  colnames(df_all_2) <- sub("(\\d+)\\s+N=", "\\1<br>N=", colnames(df_all_2))

  # --- 8) Preparació DT: amagar 'bgcolor' i excloure d'export ---
  inv <- match("bgcolor", colnames(df_all_2)) - 1L
  if (is.na(inv)) {
    export_cols <- 0:(ncol(df_all_2) - 1L)
    columnDefs_list <- list()
  } else {
    export_cols <- setdiff(0:(ncol(df_all_2) - 1L), inv)
    columnDefs_list <- list(list(visible = FALSE, targets = inv))
  }

  # Columnes "avail": accepta tant "ALL" com "[ALL]"
  cols_avail <- intersect(c("ALL", "[ALL]", "0", "1", "method"), colnames(df_all_2))
  idx_avail0 <- match(cols_avail, colnames(df_all_2)) - 1L
  idx_avail0 <- idx_avail0[!is.na(idx_avail0)]
  if (length(idx_avail0)) {
    columnDefs_list <- c(
      columnDefs_list,
      list(list(width = "60px", className = "dt-center", targets = idx_avail0))
    )
  }

  # --- 9) DataTable base ---
  dt <- DT::datatable(
    df_all_2,
    escape   = FALSE,    # permet <br> a capçaleres
    rownames = FALSE,
    extensions = 'Buttons',
    options = list(
      columnDefs = columnDefs_list,
      pageLength = -1,
      dom = "tB",
      ordering = FALSE,
      buttons = list(
        list(extend = "copy",  exportOptions = list(columns = export_cols)),
        list(extend = "csv",   exportOptions = list(columns = export_cols)),
        list(extend = "excel", exportOptions = list(columns = export_cols)),
        list(extend = "pdf",   exportOptions = list(columns = export_cols))
      )
    )
  )

  # --- 10) Estil per a columnes avail ---
  if (length(cols_avail)) {
    dt <- dt %>% DT::formatStyle(columns = cols_avail, fontStyle = "italic")
  }

  # --- 11) Ressaltar p-values < 0.05 (totes les columnes de p detectades) ---
  p_cols_dt <- grep("^p$|p[-_. ]?value|p\\.overall|p\\.trend", names(df_all_2), ignore.case = TRUE)
  if (length(p_cols_dt) > 0) {
    # (fallback) si encara són text, neteja al vol
    for (col in names(df_all_2)[p_cols_dt]) {
      if (!is.numeric(df_all_2[[col]])) df_all_2[[col]] <- clean_p(df_all_2[[col]])
    }
    dt <- dt %>%
      DT::formatStyle(
        columns = names(df_all_2)[p_cols_dt],
        valueColumns = names(df_all_2)[p_cols_dt],
        backgroundColor = DT::styleInterval(0.05, c("#ffe6e6", NA)),
        fontWeight      = DT::styleInterval(0.05, c("bold", "normal"))
      )
  }

  # --- 12) Color de fons per fila segons 'bgcolor' ---
  dt <- dt %>%
    DT::formatStyle(
      columns = colnames(df_all_2),
      target  = 'row',
      backgroundColor = DT::styleEqual(
        levels = unique(df_all_2$bgcolor),
        values = unique(df_all_2$bgcolor)
      )
    )

  dt
}


