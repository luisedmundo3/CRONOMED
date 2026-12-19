
# 💊 cronomed

Gerador automatizado de cronogramas visuais de medicamentos em **R**,
projetado para transformar prescrições médicas e veterinárias em grades
de horários limpas, prontas para impressão em **1 folha A4 Paisagem**.

## ✨ Funcionalidades

- Calcula automaticamente todas as doses a partir da data/hora da
  primeira administração e do intervalo posológico (`6/6h`, `8/8h`,
  `12/12h`, `24/24h`).
- Agrupa múltiplos medicamentos que coincidem no mesmo horário de
  alarme.
- Sinaliza visualmente em destaque amarelo (`[ÚLT.]`) a última dose
  prevista de cada fármaco.
- Exporta uma tabela HTML formatada com caixinhas de marcação (`☐`)
  otimizada para impressão (`Ctrl + P`).

## 📦 Instalação

Instale a versão de desenvolvimento diretamente do GitHub:

```r
# Caso ainda não tenha o pacote remotes instalado:
# install.packages("remotes")

remotes::install_github("luisedmundo3/CRONOMED", upgrade = "never")

browseURL("cronograma_geladeira.html")
