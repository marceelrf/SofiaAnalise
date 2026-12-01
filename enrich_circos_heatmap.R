# =============================================================================
# Circos (chord diagram) e heatmap de presença/ausência gene x termo
# a partir de resultados de enriquecimento no formato do clusterProfiler
# (ID, Description, GeneRatio, BgRatio, ..., p.adjust, qvalue, geneID, Count).
#
# Uso no R/RStudio:
#   source("enrich_circos_heatmap.R")
#
#   # a partir do Excel
#   res <- plot_enrich("resultado.xlsx")
#
#   # ou de um data.frame / objeto enrichResult (enrichGO, enricher, enrichDGN...)
#   res <- plot_enrich(ego, n_termos = 20)
#
#   # filtrar/ordenar por p-valor nominal em vez do ajustado
#   res <- plot_enrich("resultado.xlsx", p_coluna = "pvalue", p_corte = 0.01)
#
#   # para salvar os arquivos também
#   res <- plot_enrich("resultado.xlsx", salvar = "figuras/renal_velhos")
#
#   # redesenhar depois
#   plot_circos(res)
#   ComplexHeatmap::draw(res$heatmap)
#
# Pacotes: readxl, circlize, ComplexHeatmap (Bioconductor), stringr
# =============================================================================

suppressPackageStartupMessages({ library(circlize); library(ComplexHeatmap) })

plot_enrich <- function(dados,
                        n_termos     = 25,          # termos mais significativos
                        p_coluna     = c("p.adjust", "pvalue", "qvalue"), # coluna usada no filtro e na ordenação
                        p_corte      = 0.05,        # corte na coluna escolhida (1 = sem filtro)
                        n_genes_max  = Inf,         # só os genes mais frequentes; Inf = todos
                        aba          = 1,           # aba do Excel, se 'dados' for um arquivo
                        quebra_txt   = 30,          # quebra de linha dos nomes no circos
                        cor_termo    = "grey30",
                        cor_presente = "firebrick",
                        cores_genes  = NULL,        # vetor nomeado opcional, ex. c(ALB = "gold")
                        semente      = 123,
                        mostrar      = c("circos", "heatmap"),
                        salvar       = NULL,        # prefixo dos arquivos; NULL = não salva
                        formatos     = c("pdf", "svg", "png", "tiff")) {

  p_coluna <- match.arg(p_coluna)

  # ---- 1. Entrada ------------------------------------------------------------
  if (is.character(dados) && length(dados) == 1) {
    res <- as.data.frame(readxl::read_excel(dados, sheet = aba))
  } else if (methods::is(dados, "enrichResult") || methods::is(dados, "gseaResult")) {
    res <- as.data.frame(dados)
  } else {
    res <- as.data.frame(dados)
  }
  if (!"geneID" %in% names(res) && "core_enrichment" %in% names(res))
    res$geneID <- res$core_enrichment          # resultados de GSEA
  falta <- setdiff(c("Description", p_coluna, "geneID"), names(res))
  if (length(falta)) stop("Colunas ausentes: ", paste(falta, collapse = ", "))

  pv <- as.numeric(res[[p_coluna]])
  manter <- !is.na(pv) & pv <= p_corte
  res <- res[manter, , drop = FALSE]; pv <- pv[manter]
  if (nrow(res) == 0) stop("Nenhum termo com ", p_coluna, " <= ", p_corte)
  res <- head(res[order(pv), , drop = FALSE], n_termos)
  message(sprintf("Filtro: %s <= %g", p_coluna, p_corte))
  res$Description <- make.unique(as.character(res$Description), sep = " ")

  # ---- 2. Tabela termo-gene e matriz binária ---------------------------------
  gl <- strsplit(as.character(res$geneID), "/", fixed = TRUE)
  longo <- unique(data.frame(termo = rep(res$Description, lengths(gl)),
                             gene  = trimws(unlist(gl)), stringsAsFactors = FALSE))
  longo <- longo[longo$gene != "", ]

  freq <- sort(table(longo$gene), decreasing = TRUE)
  genes <- names(freq)[seq_len(min(length(freq), n_genes_max))]
  longo <- longo[longo$gene %in% genes, ]

  mat <- unclass(table(factor(longo$gene, levels = genes),
                       factor(longo$termo, levels = res$Description))) * 1L
  mat <- mat[, colSums(mat) > 0, drop = FALSE]
  attr(mat, "call") <- NULL
  message(sprintf("%d termos x %d genes", ncol(mat), nrow(mat)))

  # ---- 3. Cores --------------------------------------------------------------
  set.seed(semente)
  cg <- sample(grDevices::hsv(seq(0, 0.92, length.out = length(genes)), s = 1, v = 1))
  names(cg) <- genes
  if (!is.null(cores_genes)) cg[intersect(names(cores_genes), genes)] <-
      cores_genes[intersect(names(cores_genes), genes)]

  # ---- 4. Heatmap ------------------------------------------------------------
  ht <- Heatmap(
    mat, name = "Presence/\nAbsence",
    col = c("0" = "white", "1" = cor_presente),
    rect_gp = gpar(col = "grey60", lwd = 0.5), border = TRUE,
    cluster_rows = nrow(mat) > 2, cluster_columns = ncol(mat) > 2,
    clustering_distance_rows = "binary", clustering_distance_columns = "binary",
    row_names_side = "right",
    row_names_gp = gpar(fontsize = 12, fontface = "bold"),
    column_names_rot = 45, column_names_gp = gpar(fontsize = 10),
    column_dend_height = unit(2, "cm"), row_dend_width = unit(1.5, "cm"),
    heatmap_legend_param = list(at = c(0, 1), labels = c("0", "1"),
                                title_gp = gpar(fontsize = 12, fontface = "bold"))
  )

  out <- list(tabela = res, ligacoes = longo, matriz = mat, heatmap = ht,
              cores_genes = cg, cor_termo = cor_termo, quebra_txt = quebra_txt)
  class(out) <- c("enrich_plots", "list")

  # ---- 5. Mostrar no painel Plots -------------------------------------------
  if ("circos" %in% mostrar)  plot_circos(out)
  if ("heatmap" %in% mostrar) draw(ht)

  # ---- 6. Salvar (opcional) --------------------------------------------------
  if (!is.null(salvar)) {
    dir.create(dirname(salvar), showWarnings = FALSE, recursive = TRUE)
    larg_hm <- max(8, 2.5 + 0.35 * ncol(mat))
    alt_hm  <- max(5, 3.5 + 0.30 * nrow(mat))
    .salvar(paste0(salvar, "_circos"),  10, 10, function() plot_circos(out), formatos)
    .salvar(paste0(salvar, "_heatmap"), larg_hm, alt_hm, function() draw(ht), formatos)
    utils::write.csv(mat, paste0(salvar, "_matriz_gene_termo.csv"))
  }
  invisible(out)
}

# Desenha o circos a partir do objeto devolvido por plot_enrich()
plot_circos <- function(x, cex = 0.65, transparencia = 0.5) {
  mat <- x$matriz; genes <- rownames(mat); termos <- colnames(mat)
  grid_col <- c(setNames(rep(x$cor_termo, length(termos)), termos), x$cores_genes[genes])
  rotulo <- c(setNames(stringr::str_wrap(termos, x$quebra_txt), termos),
              setNames(genes, genes))

  circos.clear()
  circos.par(start.degree = 88, gap.degree = 2, track.margin = c(0.005, 0.005),
             canvas.xlim = c(-2.35, 2.35), canvas.ylim = c(-2.35, 2.35),
             points.overflow.warning = FALSE)
  chordDiagram(
    data.frame(from = x$ligacoes$gene, to = x$ligacoes$termo, value = 1),
    order = c(genes, rev(termos)), grid.col = grid_col,
    transparency = transparencia,
    annotationTrack = "grid", annotationTrackHeight = mm_h(3),
    preAllocateTracks = list(track.height = mm_h(1)),
    link.sort = TRUE, link.decreasing = TRUE
  )
  circos.track(track.index = 1, panel.fun = function(x, y) {
    circos.text(CELL_META$xcenter, CELL_META$ylim[1] + mm_y(2),
                rotulo[CELL_META$sector.index], facing = "clockwise",
                niceFacing = TRUE, adj = c(0, 0.5), cex = cex)
  }, bg.border = NA)
  circos.clear()
}

.salvar <- function(nome, largura, altura, desenhar, formatos) {
  for (f in formatos) {
    arq <- paste0(nome, ".", f)
    switch(f,
      pdf  = grDevices::pdf(arq, width = largura, height = altura),
      svg  = grDevices::svg(arq, width = largura, height = altura),
      png  = grDevices::png(arq, width = largura, height = altura, units = "in", res = 300),
      tiff = grDevices::tiff(arq, width = largura, height = altura, units = "in",
                             res = 300, compression = "lzw"))
    desenhar(); grDevices::dev.off()
    message("Salvo: ", arq)
  }
}

res <- plot_enrich("ora_resultado_renalfemeas_diseases_choose.xlsx",p_coluna = "pvalue")



svg(filename = "heatmap_renal_femeas.svg",width = 5,height = 5,bg = "white")
draw(res$heatmap)
dev.off()


svg(filename = "circos_renal_femeas.svg",width = 10,height = 10,bg = "white")
plot_circos(res)
dev.off()
