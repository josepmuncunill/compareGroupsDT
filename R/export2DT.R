#' Interactive DT table from a compareGroups descriptive table
#'
#' @description
#' Converts the output of [compareGroups::createTable()] into an interactive
#' [DT::datatable()] ready for HTML reports (R Markdown / Quarto). Each
#' variable is shown as a block with alternating background colour, the
#' levels of categorical variables are indented under their parent row,
#' p-values below `p_cutoff` are highlighted and, optionally, the
#' availability table (number of non-missing values per group and method)
#' is appended. The table can be copied or downloaded as CSV, Excel or PDF.
#'
#' The function reads the `descr` and `avail` components of the
#' `createTable` object directly: no temporary files are written.
#'
#' @param res_tab An object of class `createTable`, as returned by
#'   [compareGroups::createTable()]. Stratified tables built with
#'   `strataTable()` or `cbind()` are not supported.
#' @param avail Logical. Append the availability columns (`res_tab$avail`)?
#'   Default `TRUE`.
#' @param p_cutoff Numeric. P-values below this threshold are highlighted.
#'   Default `0.05`.
#' @param colors Character vector of length 2 with the alternating background
#'   colours of the variable blocks.
#' @param page_length Number of rows per page. `-1` (default) shows all rows.
#'
#' @return An `htmlwidget` of class `datatables`.
#'
#' @examples
#' library(compareGroups)
#' data(regicor)
#' res <- createTable(compareGroups(year ~ age + sex + smoker + sbp, data = regicor),
#'                    show.all = TRUE)
#' export2DT(res)
#'
#' # Without the availability columns and with a stricter threshold
#' export2DT(res, avail = FALSE, p_cutoff = 0.01)
#' @export
export2DT <- function(res_tab,
                      avail = TRUE,
                      p_cutoff = 0.05,
                      colors = c("#f2f2f2", "#ffffff"),
                      page_length = -1) {

  # --- 0) Validacions ---
  if (!inherits(res_tab, "createTable")) {
    stop("`res_tab` must be an object created by compareGroups::createTable().", call. = FALSE)
  }
  if (inherits(res_tab, "cbind.createTable") || inherits(res_tab, "rbind.createTable")) {
    stop("Stratified or combined tables (strataTable(), cbind(), rbind()) are not supported yet.",
         call. = FALSE)
  }
  if (length(colors) != 2) stop("`colors` must have length 2.", call. = FALSE)

  descr    <- res_tab$descr
  nr       <- attr(res_tab, "nr")
  varnames <- attr(res_tab, "varnames")
  if (sum(nr) != nrow(descr)) {
    stop("Unexpected createTable structure: row counts do not match.", call. = FALSE)
  }

  # Columnes de p-valor (p.overall, p.trend, p.ratio, p.1995 vs 2000...), per al ressaltat
  p_cols <- grep("^p\\.|^p$", colnames(descr), value = TRUE)

  # Columnes amb un valor per variable (compareGroups el posa al primer nivell):
  # p global, p de tendència, comparacions múltiples i N (taules sense grups).
  # OR/HR i p.ratio són valors de cada nivell i es queden on són.
  cols_var <- colnames(descr)[colnames(descr) %in% c("p.overall", "p.trend", "N") |
                                grepl("^p\\..+ vs ", colnames(descr))]

  # --- 1) Taula descriptiva: un bloc per variable (fila pare + nivells) ---
  var_id <- rep(seq_along(varnames), nr)

  blocs <- lapply(seq_along(varnames), function(i) {
    files <- descr[var_id == i, , drop = FALSE]
    df <- as.data.frame(files, stringsAsFactors = FALSE, check.names = FALSE)
    rownames(df) <- NULL

    if (nrow(df) == 1) {
      # Variable d'una sola fila (contínua o categòrica amb un sol nivell visible)
      dplyr::bind_cols(dplyr::tibble(nom = rownames(files), .nivell = 0L, .var = i), df)
    } else {
      # Fila pare: nom de la variable i els valors globals (p, N), que passen del primer nivell al pare
      pare <- df[1, , drop = FALSE]
      pare[setdiff(names(pare), cols_var)] <- NA_character_
      fills <- df
      fills[cols_var] <- NA_character_
      nivells <- sub(paste0(varnames[i], ": "), "", rownames(files), fixed = TRUE)

      dplyr::bind_rows(
        dplyr::bind_cols(dplyr::tibble(nom = varnames[i], .nivell = 0L, .var = i), pare),
        dplyr::bind_cols(dplyr::tibble(nom = nivells, .nivell = 1L, .var = i), fills)
      )
    }
  })
  taula <- dplyr::bind_rows(blocs)

  # --- 2) Capçaleres amb N per grup ---
  cg      <- attr(res_tab, "x")[[1]]
  ylong   <- attr(cg, "ylong")
  n_total <- nrow(attr(cg, "Xlong"))
  n_grups <- if (is.null(ylong)) integer(0) else table(ylong)

  capcalera <- function(col) {
    nom_html <- htmltools::htmlEscape(col)
    if (col == "[ALL]") return(paste0(nom_html, "<br>N=", n_total))
    if (col %in% names(n_grups)) return(paste0(nom_html, "<br>N=", n_grups[[col]]))
    nom_html
  }
  cols_descr    <- colnames(descr)
  noms_visibles <- c("", vapply(cols_descr, capcalera, character(1), USE.NAMES = FALSE))

  # --- 3) Taula de disponibilitat (opcional), unida a la fila pare de cada variable ---
  cols_avail <- character(0)
  if (isTRUE(avail) && !is.null(res_tab$avail)) {
    av <- as.data.frame(res_tab$avail, stringsAsFactors = FALSE, check.names = FALSE)
    rownames(av) <- NULL
    av <- av[setdiff(names(av), c("select", "Fact OR/HR"))]
    cols_n <- setdiff(names(av), "method")
    names(av)[match(cols_n, names(av))] <- paste0(".n_", cols_n)   # noms interns únics
    av$.var    <- seq_len(nrow(av))
    av$.nivell <- 0L

    cols_avail <- setdiff(names(av), c(".var", ".nivell"))
    taula <- dplyr::left_join(taula, av, by = c(".var", ".nivell"))
    noms_visibles <- c(noms_visibles,
                       ifelse(cols_avail == "method", "method",
                              paste0("n<br>", htmltools::htmlEscape(sub("^\\.n_", "", cols_avail)))))
  }

  # --- 4) Columnes auxiliars ocultes: color de bloc i p-valors numèrics ---
  taula <- taula %>%
    dplyr::mutate(.bloc = .data$.var %% 2L)

  # Versió numèrica dels p-valors només per al ressaltat ("<0.001" -> 0.001; NA -> 1)
  p_aux <- sprintf(".pnum_%d", seq_along(p_cols))   # character(0) si no hi ha p-valors
  for (k in seq_along(p_cols)) {
    valor <- suppressWarnings(as.numeric(gsub("[^0-9eE.]", "", taula[[p_cols[k]]])))
    taula[[p_aux[k]]] <- ifelse(is.na(valor), 1, valor)
  }

  # Ordre final: visibles primer, auxiliars al final
  cols_visibles <- c("nom", cols_descr, cols_avail)
  cols_ocultes  <- c(".nivell", ".var", ".bloc", p_aux)
  taula <- taula[c(cols_visibles, cols_ocultes)]

  # --- 5) Definició de columnes per a DT (índexs base 0) ---
  idx_visibles <- seq_along(cols_visibles) - 1L
  idx_ocultes  <- length(cols_visibles) + seq_along(cols_ocultes) - 1L
  idx_avail    <- match(cols_avail, names(taula)) - 1L

  column_defs <- list(list(visible = FALSE, targets = idx_ocultes))
  if (length(idx_avail)) {
    column_defs <- c(column_defs,
                     list(list(className = "dt-center", width = "60px", targets = idx_avail)))
  }
  export_opts <- list(columns = idx_visibles)

  # Capçalera HTML pròpia (permet <br> sense desactivar l'escapament de les dades)
  contenidor <- htmltools::tags$table(
    class = "display",
    htmltools::tags$thead(htmltools::tags$tr(
      lapply(c(noms_visibles, cols_ocultes), function(h) htmltools::tags$th(htmltools::HTML(h)))
    ))
  )

  # --- 6) DataTable ---
  dt <- DT::datatable(
    taula,
    container  = contenidor,
    rownames   = FALSE,
    escape     = TRUE,
    extensions = "Buttons",
    options = list(
      columnDefs = column_defs,
      pageLength = page_length,
      dom        = "tB",
      ordering   = FALSE,
      buttons    = lapply(c("copy", "csv", "excel", "pdf"),
                          function(b) list(extend = b, exportOptions = export_opts))
    )
  )

  # --- 7) Estils ---
  # Color alternat per bloc de variable
  dt <- DT::formatStyle(dt, columns = ".bloc", target = "row",
                        backgroundColor = DT::styleEqual(c(1, 0), colors))

  # Files pare en negreta i nivells sagnats
  dt <- DT::formatStyle(dt, columns = "nom", valueColumns = ".nivell",
                        fontWeight  = DT::styleEqual(c(0, 1), c("bold", "normal")),
                        paddingLeft = DT::styleEqual(c(0, 1), c("6px", "24px")))

  # Columnes de disponibilitat en cursiva
  if (length(cols_avail)) {
    dt <- DT::formatStyle(dt, columns = cols_avail, fontStyle = "italic")
  }

  # Ressaltat de p-valors per sota del llindar
  for (k in seq_along(p_cols)) {
    dt <- DT::formatStyle(dt, columns = p_cols[k], valueColumns = p_aux[k],
                          backgroundColor = DT::styleInterval(p_cutoff, c("#ffe6e6", "")),
                          fontWeight      = DT::styleInterval(p_cutoff, c("bold", "normal")))
  }

  dt
}
