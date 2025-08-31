classify_gene <- function(log2FC, padj, lfc_cut = 1, padj_cut = 0.05){
  if (is.na(log2FC) || is.na(padj)) return("Not_Significant")
  if (padj <= padj_cut && log2FC >=  lfc_cut) return("Upregulated")
  if (padj <= padj_cut && log2FC <= -lfc_cut) return("Downregulated")
  return("Not_Significant")
}
data1 <- read.csv("DEGs_Data_1.csv")
data1$Status <- mapply(
  classify_gene,
  log2FC = data1$logFC,
  padj   = data1$padj
)
table(data1$Status)
write.csv(data1, "DEGs_Data_1_processed.csv", row.names = FALSE)
