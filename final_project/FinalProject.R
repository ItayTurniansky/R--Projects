#Libraries
library(tidyverse)
library(readr)
library(pheatmap)
library(ggplot2)
library(RColorBrewer)
library(ggpubr)
library(diplyr)

# Load Data
IPFDataTable <- read.csv("C:/Users/itayt/OneDrive/Desktop/Bio Skills/final_project/MonoMacsIPFRawData.csv", header = FALSE, sep = ",")
controllDataTable <- read.csv("C:/Users/itayt/OneDrive/Desktop/Bio Skills/final_project/MonoMacsControlRawData.csv", header = FALSE, sep = ",")


#Renaming genes columns 
IPFDataTable <- IPFDataTable %>% rename(geneName = V1)
controllDataTable <- controllDataTable %>% rename(geneName = V1)


#Data cleaning and adding means
IPFDataTableEdited <- IPFDataTable %>% drop_na()
IPFDataTableEdited <- IPFDataTableEdited %>% mutate(totalIPF= rowSums(select(.,where(is.numeric),- geneName)),
                                                    meanIPF = rowMeans(select(.,where(is.numeric),- geneName))
                                                    )
controllDataTableEdited <- controllDataTable %>% drop_na()
controllDataTableEdited <- controllDataTableEdited %>% mutate(totalControl= rowSums(select(.,where(is.numeric),- geneName)),
                                                    meanControl = rowMeans(select(.,where(is.numeric),- geneName))
)


#calculate the genes with the highest difference
controlMean <- controllDataTableEdited %>% select(geneName, meanControl)
joinedTable <- IPFDataTableEdited %>% left_join(controlMean, by ="geneName")
joinedTable <- joinedTable %>% mutate(meanDiff = abs(meanControl- meanIPF))
joinedTable <- joinedTable %>% arrange(desc(meanDiff))


#Sample data based on difference with random samples
selectedGenes <- joinedTable %>% slice_head(n=2000) %>% pull(geneName)
controlFiltered <- controllDataTableEdited %>% filter(geneName %in% selectedGenes)
IPFFiltered <- IPFDataTableEdited %>% filter(geneName %in% selectedGenes)
excluded_cols <- c("geneName")
eligebleCols <- setdiff(colnames(IPFDataTable), excluded_cols)
columnsToChoose <- sample(eligebleCols, 100)
IPFFinal <- IPFFiltered[, c('geneName', columnsToChoose)]
controlFinal <- controlFiltered[, c('geneName', columnsToChoose)]
numControlSamples <- ncol(controlFinal) -1
numIPFSamples <- ncol(IPFFinal) -1
controlColNames <- c("geneName", paste0("control_", 1:numControlSamples))
colnames(controlFinal) <-controlColNames
IPFColNames <- c("geneName", paste0("IPF_", 1:numIPFSamples))
colnames(IPFFinal) <- IPFColNames


#merge healthy with sick data and prepare it for heat map
mergedData <- merge(controlFinal, IPFFinal, by = "geneName", all=T)
mergedTruncated <- mergedData
mergedTruncated[,-1] <- apply(mergedData[,-1], 2, function(x) pmin(x,100))
rownames(mergedTruncated) <- mergedTruncated$geneName
matMerged <- mergedTruncated[,-1]
logMatMerged <- log2(matMerged + 1)
sampleNames <- colnames(logMatMerged)
group <- ifelse(startsWith(sampleNames, "control_"), "Control", "IPF")
annotation <- data.frame(Group = factor(group))
rownames(annotation) <- sampleNames


#create Exploratory heat map
annColors <- list(Group = c(Control = "#feebe2", IPF = "#fa9fb5"))
colors <- colorRampPalette(brewer.pal(n = 7, name = "OrRd"))(100)
mergedHeatMap <- pheatmap(logMatMerged, cluster_cols = T, cluster_rows = T, 
                          treeheight_row = 0,
                          treeheight_col = 0,
                          color= colors, 
                          annotation_col = annotation,
                          annotation_colors = annColors,
                          show_rownames = T, 
                          show_colnames = T,
                          fontsize_row = 1,          
                          fontsize_col = 2,          
                          angle_col = 45,            
                          main = "Gene Expression Profiling of Control and IPF groups",
                          
                          )



##########################################################################

#Extracting relevant genes data 
topGenes <- joinedTable %>% slice_head(n=6) %>% pull(geneName)
filteredMerged <- mergedData %>% filter(geneName %in% topGenes)
long_merged <- filteredMerged %>% pivot_longer(-geneName, names_to = "sample_id",
                                              values_to = "expression_value")
long_merged <- long_merged %>% mutate(condition = case_when(
  grepl("^control_", sample_id, ignore.case = TRUE) ~ "Control",
  grepl("^IPF_", sample_id, ignore.case = TRUE) ~ "IPF",
  TRUE ~ "Unknown" 
))


# merge sick and healthy data and prepare it for plotting.
long_merged$condition <- factor(long_merged$condition, levels = c("Control", "IPF"))
long_merged <- long_merged %>% mutate(expression_value = log2(expression_value + 1))

#add P values
pvals <- long_merged %>% group_by(geneName) %>% summarise(p_value = wilcox.test(expression_value ~ condition)$p.value) %>% 
  mutate(p_label = paste0(geneName, "\n(p = ", signif(p_value, 3), ")"))
long_merged <- long_merged %>% left_join(pvals %>% select(geneName, p_label), by = "geneName")


#Create Explanatory plots 
gene_boxplots <- ggplot(long_merged, aes(x = condition, y = expression_value, fill = condition)) +
  geom_boxplot(,na.rm = TRUE, outlier.shape = NA) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.3, size = 1.5) +
  facet_wrap(~ p_label, nrow = 2, ncol = 3, scales = "free_y") +
  labs(
    title = "Gene Expression: Control vs. IPF",
    x = "Condition",
    y = "Expression Value (log)"
  ) +
  scale_fill_manual(values = c("Control" = "#feebe2", "IPF" = "#fa9fb5")) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 12, face = "bold"),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    legend.position = "none"
  )





