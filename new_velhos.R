# ============================================================
# Análise Ratos 540 - Enriquecimento de doenças (DisGeNET/DO)
# Versão otimizada: gráficos legíveis e dimensionados para página
# ============================================================

library(tidyverse)
library(clusterProfiler)
library(ComplexHeatmap)
library(circlize)
library(GSEABase)

# ---- 1. Lista de proteínas de interesse ----
Prots <- "GSTP1; MUG2; HBB; ALB; ACTG1; HBA1; MUG1; ACTB; UBB; PDIA3; ENO1; RPS27A; UBC; YWHAG; TKT"
Prots <- str_split_1(Prots, ";") |> str_remove_all(" ")

# ---- 2. Leitura e limpeza dos GMTs ----
read_clean_gmt <- function(gmt_file) {
  gene_sets <- GSEABase::getGmt(gmt_file)
  gene_set_list <- GSEABase::geneIds(gene_sets)
  cleaned_sets <- purrr::map(gene_set_list, ~ {
    genes <- .x[!grepl("DOID:", .x)]
    if (length(genes) > 0) genes else NULL
  })
  purrr::discard(cleaned_sets, is.null)
}

gmt_files <- list.files("genesets/", pattern = "\\.gmt$", full.names = TRUE)
gmt_data <- map(gmt_files, read_clean_gmt) |> flatten()

# ---- 3. Enriquecimento ----
tictoc::tic()
resultado_velhos <- enricher(
  gene = Prots,
  pvalueCutoff = 0.05,
  pAdjustMethod = "BH",
  TERM2GENE = data.frame(
    term = rep(names(gmt_data), lengths(gmt_data)),
    gene = unlist(gmt_data)
  )
)
tictoc::toc()

resultado_velhos@result |> View()
writexl::write_xlsx(resultado_velhos@result, path = "ratos_velhos_diseases.xlsx")

# ============================================================
# 4. HEATMAP (presença/ausência) — otimizado para legibilidade
# ============================================================

top20 <- clipr::read_clip_tbl()

tab <- resultado_velhos@result |>
  dplyr::select(ID, geneID, Count) |>
  tidyr::separate_rows(geneID, sep = "/")

tab_filt <- tab |> dplyr::filter(ID %in% top20$ID)

mat <- tab_filt |>
  mutate(val = 1) |>
  pivot_wider(values_from = val, values_fill = 0, names_from = geneID) |>
  dplyr::select(-Count) |>
  column_to_rownames("ID") |>
  as.matrix()

mat_t <- t(mat)  # linhas = genes, colunas = doenças (IDs)

# Trunca rótulos de doença muito longos, sem cortar no meio de uma palavra
colnames(mat_t) <- str_trunc(colnames(mat_t), width = 40)

# Dimensões calculadas a partir do nº de linhas/colunas, para a figura
# caber em página A4/Letter (área útil ~ 17 x 24 cm) sem esticar demais
n_row <- nrow(mat_t)
n_col <- ncol(mat_t)

cell_w <- 0.6  # cm por coluna
cell_h <- 0.5  # cm por linha
fig_w_cm <- min(24, max(12, n_col * cell_w + 6))  # +6 cm p/ margens/labels
fig_h_cm <- min(20, max(8,  n_row * cell_h + 3))

tiff(filename = "heatmap_renal540_velhos.tif",
     width = fig_w_cm, height = fig_h_cm, units = "cm",
     bg = "white", compression = "lzw", res = 600)

ht <- Heatmap(
  mat_t,
  name = "Presence/\nAbsence",
  col = c("0" = "white", "1" = "firebrick"),
  clustering_distance_columns = "binary",
  clustering_distance_rows = "binary",
  rect_gp = gpar(col = "grey40", lwd = 0.3),
  border = "black",
  row_names_gp = gpar(fontsize = 9, fontface = "bold"),
  column_names_gp = gpar(fontsize = 7),
  column_names_rot = 45,
  column_names_max_height = unit(6, "cm"),
  row_names_max_width = unit(4, "cm"),
  show_column_names = TRUE,
  heatmap_legend_param = list(title_gp = gpar(fontsize = 9, fontface = "bold"),
                               labels_gp = gpar(fontsize = 8))
)
draw(ht, padding = unit(c(2, 2, 2, 10), "mm"))  # espaço extra à direita p/ labels
dev.off()

# ============================================================
# 5. CIRCOS PLOT — versão compacta, cabe em uma página
# ============================================================

renal_filt <- clipr::read_clip_tbl()

renal_filt_tab <- renal_filt |>
  dplyr::select(ID, geneID, Count) |>
  separate_rows(geneID, sep = "/")

links <- renal_filt_tab[, c("geneID", "ID")]

rest_genes <- setdiff(Prots, unique(links$geneID))
all_sectors <- unique(c(links$geneID, rest_genes, links$ID))

links$ID <- factor(links$ID, levels = all_sectors)
links$geneID <- factor(links$geneID, levels = all_sectors)

todos_ids <- unique(links$ID)

cores_genes <- setNames(rainbow(length(Prots)), Prots)
cores_ids <- setNames(rep("grey30", length(todos_ids)), todos_ids)  # cinza suave (era "black")
grid.col <- c(cores_ids, cores_genes)

# --- Parâmetros adaptativos para caber na página e manter texto legível ---
n_sect <- length(all_sectors)

# cex do texto: diminui conforme aumenta o nº de setores, sem ficar
# ilegível (piso de 0.45)
label_cex <- dplyr::case_when(
  n_sect <= 20 ~ 0.75,
  n_sect <= 40 ~ 0.60,
  n_sect <= 60 ~ 0.50,
  TRUE         ~ 0.45
)

# gap.degree: mais setores -> gaps menores, evitando que o círculo
# "estoure" ou fique com texto amontoado
gap_deg <- if (n_sect > 50) 1 else if (n_sect > 25) 1.5 else 2

# Espaço reservado para a track de rótulos: proporcional ao maior nome
# de setor, senão nomes longos ("clockwise") ultrapassam a track e são
# cortados. 1 unidade de nchar ~ 0.006 de track.height, com teto de 0.20
maior_label <- max(nchar(all_sectors))
track_h <- min(0.20, max(0.06, maior_label * 0.006))

# Função única para desenhar o circos — evita duplicar o bloco
# chordDiagram()/panel.fun() para cada formato de saída (SVG e TIFF)
plot_circos <- function() {
  # xpd = NA: desliga o recorte (clipping) do dispositivo gráfico, para
  # que texto radial ("clockwise") que ultrapasse o círculo não seja
  # cortado na borda da figura. Esta é a causa mais comum de rótulo cortado.
  op <- par(xpd = NA, mar = c(1, 1, 1, 1))
  on.exit(par(op), add = TRUE)

  circos.clear()
  circos.par(
    gap.degree    = gap_deg,
    track.margin  = c(0.005, 0.005),
    cell.padding  = c(0, 0, 0, 0),
    start.degree  = 90,
    # amplia a área de desenho além do círculo unitário (-1,1) para dar
    # espaço físico ao texto que se projeta para fora das tracks
    canvas.xlim   = c(-1.35, 1.35),
    canvas.ylim   = c(-1.35, 1.35)
  )
  chordDiagram(
    links,
    directional = 1,
    order = all_sectors,
    grid.col = grid.col,
    annotationTrack = "grid",
    preAllocateTracks = list(track.height = track_h)
  )
  circos.trackPlotRegion(track.index = 1, panel.fun = function(x, y) {
    circos.text(
      CELL_META$xcenter, CELL_META$ylim[1], CELL_META$sector.index,
      facing = "clockwise",
      niceFacing = TRUE,
      adj = c(0, 0.5),
      cex = label_cex
    )
  }, bg.border = NA)
}

# SVG — vetorial, escala sem perder nitidez (ideal para inserir em artigo/pôster)
# canvas maior que a figura em si, para sobrar margem física ao texto
svg("renal_circosplot_velhos.svg", width = 10, height = 10)
plot_circos()
dev.off()

# TIFF para submissão — dimensão física de 18x18 cm (ainda cabe com folga
# em página A4/Letter), com margem extra reservada para os rótulos não
# serem cortados nas bordas do canvas.
tiff(filename = "circosplot_renal_velhos.tif",
     width = 18, height = 18, units = "cm",
     compression = "lzw", res = 600)
plot_circos()
dev.off()