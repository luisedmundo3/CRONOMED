#' Gera um cronograma visual de medicamentos otimizado para impressao A4 Paisagem
#'
#' @param receita Data frame com colunas: medicamento, dose, intervalo_h, duracao_dias, inicio
#' @param paciente Nome do paciente (humano ou animal)
#' @param salvar_html Caminho opcional para salvar o arquivo HTML (ex: "cronograma_geladeira.html")
#' @return Objeto de tabela gt pronto para visualizacao ou impressao
#' @importFrom magrittr %>%
#' @importFrom rlang .data
#' @export
gerar_cronograma <- function(receita, paciente = "Paciente", salvar_html = NULL) {
  
  # 1. Expandir todas as doses individuais de cada medicamento
  doses_expandidas <- receita %>%
    dplyr::mutate(
      inicio_dt = lubridate::ymd_hm(.data$inicio),
      total_doses = round((.data$duracao_dias * 24) / .data$intervalo_h)
    ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      horario_dose = list(.data$inicio_dt + lubridate::hours(seq(0, by = .data$intervalo_h, length.out = .data$total_doses))),
      num_dose = list(seq_len(.data$total_doses))
    ) %>%
    tidyr::unnest(c("horario_dose", "num_dose")) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      data = as.Date(.data$horario_dose),
      hora = format(.data$horario_dose, "%H:%M"),
      eh_ultima = (.data$num_dose == .data$total_doses),
      etiqueta = ifelse(
        .data$eh_ultima,
        paste0("<div class='dose-ult'>&#9744; <b>", .data$medicamento, "</b> <span class='dose-sub'>(", .data$dose, ") [\u00daLT.]</span></div>"),
        paste0("<div class='dose-item'>&#9744; <b>", .data$medicamento, "</b> <span class='dose-sub'>(", .data$dose, ")</span></div>")
      )
    )
  
  # 2. Criar grade completa de dias e horarios ativos na receita
  dias_grid <- seq(min(doses_expandidas$data), max(doses_expandidas$data), by = "day")
  horas_grid <- sort(unique(doses_expandidas$hora))
  
  grade_base <- tidyr::expand_grid(data = dias_grid, hora = horas_grid)
  
  # 3. Agrupar medicamentos que caem no mesmo dia e horario
  tabela_larga <- grade_base %>%
    dplyr::left_join(doses_expandidas, by = c("data", "hora")) %>%
    dplyr::group_by(.data$data, .data$hora) %>%
    dplyr::summarise(
      conteudo = ifelse(
        all(is.na(.data$etiqueta)),
        "<div class='vazio'>&mdash;</div>",
        paste(stats::na.omit(.data$etiqueta), collapse = "")
      ),
      .groups = "drop"
    ) %>%
    tidyr::pivot_wider(names_from = "hora", values_from = "conteudo") %>%
    dplyr::mutate(
      Dia_Data = paste0("<b>Dia ", dplyr::row_number(), "</b><br><span class='data-sub'>", format(.data$data, "%d/%m"), "</span>"),
      .before = 1
    ) %>%
    dplyr::select(-"data")
  
  # 4. Formatar tabela visual com largura 100% travada para caber em 1 folha A4 Paisagem
  tabela_gt <- tabela_larga %>%
    gt::gt() %>%
    gt::cols_label(Dia_Data = "Dia / Data") %>%
    gt::tab_header(
      title = gt::md(paste0("**CRONOGRAMA DE MEDICAMENTOS &mdash; ", toupper(paciente), "**")),
      subtitle = "Marque cada caixinha (\u2610) ap\u00f3s administrar. O destaque em amarelo [\u00daLT.] indica a \u00faltima dose daquele medicamento."
    ) %>%
    gt::fmt_markdown(columns = gt::everything()) %>%
    gt::cols_align(align = "center", columns = "Dia_Data") %>%
    gt::cols_align(align = "left", columns = -"Dia_Data") %>%
    gt::tab_style(
      style = gt::cell_text(align = "center", weight = "bold"),
      locations = gt::cells_column_labels(columns = gt::everything())
    ) %>%
    gt::tab_options(
      table.width = gt::pct(100),
      table.font.names = c("Segoe UI", "Arial", "sans-serif"),
      table.font.size = gt::px(10),
      heading.background.color = "#1E3A5F",
      heading.title.font.size = gt::px(14),
      heading.subtitle.font.size = gt::px(10),
      heading.padding = gt::px(4),
      column_labels.background.color = "#2C5282",
      column_labels.font.weight = "bold",
      column_labels.font.size = gt::px(11),
      column_labels.padding = gt::px(5),
      data_row.padding = gt::px(3),
      table_body.hlines.style = "solid",
      table_body.hlines.width = gt::px(1),
      table_body.hlines.color = "#CBD5E1",
      table_body.vlines.style = "solid",
      table_body.vlines.width = gt::px(1),
      table_body.vlines.color = "#CBD5E1",
      row.striping.include_table_body = TRUE,
      row.striping.background_color = "#F8FAFC"
    ) %>%
    gt::opt_css(
      css = "
      @page {
        size: A4 landscape;
        margin: 6mm;
      }
      @media print {
        html, body {
          width: 100%;
          margin: 0 !important;
          padding: 0 !important;
          -webkit-print-color-adjust: exact !important;
          print-color-adjust: exact !important;
        }
        .gt_table {
          width: 100% !important;
          table-layout: fixed !important;
          page-break-inside: avoid !important;
        }
      }
      .gt_table {
        width: 100% !important;
        table-layout: fixed !important;
        border-collapse: collapse !important;
      }
      .gt_table th:first-child,
      .gt_table td:first-child {
        width: 7.5% !important;
        text-align: center !important;
        background-color: #F1F5F9;
        color: #1E3A5F;
      }
      .gt_table th:not(:first-child),
      .gt_table td:not(:first-child) {
        width: 15.41% !important;
        word-wrap: break-word;
        overflow-wrap: break-word;
      }
      .gt_table th {
        text-align: center !important;
      }
      .data-sub {
        font-size: 9px;
        color: #475569;
        font-weight: normal;
      }
      .dose-item {
        display: block;
        line-height: 1.2;
        margin-bottom: 2px;
        color: #0F172A;
      }
      .dose-ult {
        display: block;
        line-height: 1.2;
        margin-bottom: 2px;
        background-color: #FEF3C7;
        color: #92400E;
        font-weight: 600;
        padding: 1px 3px;
        border-radius: 3px;
      }
      .dose-sub {
        font-size: 8.5px;
        color: #475569;
      }
      .dose-ult .dose-sub {
        color: #92400E;
      }
      .vazio {
        text-align: center;
        color: #94A3B8;
      }
      "
    )
  
  if (!is.null(salvar_html)) {
    dir.create(dirname(salvar_html), showWarnings = FALSE, recursive = TRUE)
    gt::gtsave(tabela_gt, filename = salvar_html)
    
    html_linhas <- readLines(salvar_html, warn = FALSE, encoding = "UTF-8")
    html_linhas <- sub("<html[^>]*>", '<html lang="pt-BR" class="notranslate" translate="no">', html_linhas)
    writeLines(html_linhas, salvar_html, useBytes = TRUE)
  }
  
  return(tabela_gt)
}