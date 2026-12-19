library(cronomed)
library(tibble)

receita_atual <- tribble(
  ~medicamento,         ~dose,          ~intervalo_h, ~duracao_dias, ~inicio,
  "Cipro 500 mg",       "1 comp. VO",   12,           10,            "2026-12-18 18:00",
  "Gésico Retard 100",  "1 comp. VO",   12,           5,             "2026-12-18 18:00",
  "Clindamin-C 300 mg", "1 cáps. VO",   6,            7,             "2026-12-18 18:00",
  "Lisador DIP 1 g",    "1 comp. VO",   6,            5,             "2026-12-18 18:00",
  "Ondif 8 mg",         "1 filme SL",   8,            5,             "2026-12-18 22:00",
  "Provance",           "1 comp. mast", 24,           10,            "2026-12-19 12:00"
)

cronograma <- gerar_cronograma(
  receita = receita_atual,
  paciente = "NARUTO",
  salvar_html = "cronograma_geladeira.html"
)

# Exibe no Viewer do RStudio e abre automaticamente no navegador para imprimir (Ctrl + P)
cronograma
browseURL("cronograma_geladeira.html")
