## Gene Expression Dataset Analysis Script
## LIFE4138 R Coursework Part 2

# A script to process DESeq2 differential expression results
# Reads TSV files, checks and cleans them, and summarises them
# Also makes plots (volcano, MA, p-value histogram, heatmap)
# Author: Milan Khadka
# Date: 6th Dec, 2026
# To run: Rscript gene_expression_script.R

# 1. Setting up

#loading required packages
library(tidyverse)

# input files
input_files <- c(A_vs_E = "./A_vs_E.deseq2.results.tsv", A_vs_F = "./A_vs_F.deseq2.results.tsv")

#defining the threshold for significance
padj_threshold <- 0.05
lfc_threshold <- 1  

#number of top genes to take from each comparison for the heatmap
number_of_genes <- 20

#columns required for the script
required_cols <- c("gene_id", "baseMean", "log2FoldChange", "pvalue", "padj")

#columns that must contain numbers
number_cols <- c("baseMean", "log2FoldChange", "pvalue", "padj")

#output folder for all tables and plots (created if it doesn't exist)
output_folder <- "./gene_expression_output"
if (!dir.exists(output_folder)){
  dir.create(output_folder)}



# 2. Reading, checking and cleaning the data:
# This section checks and reads the dataset, ensuring it has what's required
# Also removes genes with missing values.
# Output: all_results (a named list with one clean data frame per comparison)

#first creating an empty list to store the cleaned data for each comparison
all_results <- list()

#looping over each comparison ("A_vs_E", "A_vs_F")
for (name in names(input_files)){
  path <- input_files[name]
  results <- read.table(path, header = TRUE, sep = "\t")
  missing_cols <- required_cols[!(required_cols %in% colnames(results))]
  if (length(missing_cols) > 0){
    print(paste("WARNING:", name, "is missing these columns - skipping:"))
    print(missing_cols)
    next
  } #this to ensure all the required columns are present
  

  for (col in number_cols){
    results[, col] <- as.numeric(results[, col])
  } #this to ensure the number columns are numeric, if not, NA
  
  #cleaning and removing genes with a missing value
  n_before <- nrow(results)
  results <- results %>%
    filter(!is.na(baseMean), !is.na(log2FoldChange), !is.na(pvalue), !is.na(padj))
  print(paste(name, ":", n_before, "genes read,", n_before - nrow(results), "removed for missing values"))
  
  #labelling each gene as Significant or Not Significant
  results$significant <- ifelse(results$padj < padj_threshold & abs(results$log2FoldChange) > lfc_threshold,
                                "Significant",
                                "Not Significant")
  
  #storing the cleaned, labelled data in the list under its comparison name
  all_results[[name]] <- results
}

#error handling, stopping the script if no file could be used
if (length(all_results) == 0){
  stop("No usable input files - check the paths in the SETUP section")
}

#3.Analysising the cleaned data

#Creating empty tables to collect results for every comparison
counts_table <- data.frame()
summary_table <- data.frame()

#for loop that goes over each comparison that passed the checks
for (name in names(all_results)){
  results <- all_results[[name]] #results gets overwritten each round
  
  #Q1: significantly upregulated and downregulated genes
  upregulated <- subset(results, padj < padj_threshold & log2FoldChange > lfc_threshold)
  downregulated <- subset(results, padj < padj_threshold & log2FoldChange < -lfc_threshold)
  
  #adding a row for this comparison to the counts table
  counts_table <- rbind(counts_table,
                        data.frame(Comparison = name,
                                   Upregulated = nrow(upregulated),
                                   Downregulated = nrow(downregulated)))
  
  #Q2:Summary of log2 fold changes and p-values across all genes
  summary_table <- rbind(summary_table,
                         data.frame(Comparison = name,
                                    Measure = c("log2FoldChange", "pvalue"),
                                    Min = c(min(results$log2FoldChange), min(results$pvalue)),
                                    Median = c(median(results$log2FoldChange), median(results$pvalue)),
                                    Mean = c(mean(results$log2FoldChange), mean(results$pvalue)),
                                    Max = c(max(results$log2FoldChange), max(results$pvalue))))
  
  #Q3: volcano plot (size of change vs significance)
  volcano_plot <- ggplot(aes(x = log2FoldChange, y = -log10(padj), colour = significant), data = results)+
    geom_point(alpha = 0.6)+
    labs(x = "Log2 fold change",
         y = "-Log10 adjusted p-value",
         colour = "Significance")
  ggsave(paste0(output_folder, "/Q3_volcano_", name, ".png"), plot = volcano_plot, width = 8, height = 6)
  
  #Q4: MA plot (size of change vs mean expression)
  ma_plot <- ggplot(aes(x = log10(baseMean), y = log2FoldChange, colour = significant), data = results)+
    geom_point(alpha = 0.6)+
    geom_hline(yintercept = 0)+  
    geom_hline(yintercept = c(-lfc_threshold, lfc_threshold), linetype = "dashed")+
    labs(x = "Log10 mean expression (baseMean)",
         y = "Log2 fold change",
         colour = "Significance")
  ggsave(paste0(output_folder, "/Q4_MA_plot_", name, ".png"), plot = ma_plot, width = 8, height = 6)
  
  #Q5: histogram of p-values
  pvalue_plot <- ggplot(aes(x = pvalue), data = results)+
    geom_histogram(binwidth = 0.05, boundary = 0, fill = "skyblue", colour = "black")+
    labs(x = "P-value",
         y = "Number of genes")
  ggsave(paste0(output_folder, "/Q5_pvalue_histogram_", name, ".png"), plot = pvalue_plot, width = 8, height = 6)
  
  #Q7: significant gene lists
  upregulated <- select(upregulated, gene_id, log2FoldChange, pvalue, padj)
  downregulated <- select(downregulated, gene_id, log2FoldChange, pvalue, padj)
  write.csv(upregulated, paste0(output_folder, "/Q7_", name, "_upregulated.csv"), row.names = FALSE)
  write.csv(downregulated, paste0(output_folder, "/Q7_", name, "_downregulated.csv"), row.names = FALSE)
  
  print(paste("Finished", name, "- plots and gene lists saved"))}

# print and save the Q1 and Q2 tables for all comparisons
print("Q1: number of significantly regulated genes")
print(counts_table)
write.csv(counts_table, paste0(output_folder, "/Q1_significant_gene_counts.csv"), row.names = FALSE)

print("Q2: summary of log2 fold changes and p-values")
print(summary_table)
write.csv(summary_table, paste0(output_folder, "/Q2_summary_statistics.csv"), row.names = FALSE)


# Q6 Heatmap of top genes across all comparisons
#Picking the most significant genes, and plots their log2 fold change
#Outputs: heatmap .png and the data behind it as .csv

#combining all comparisons into one long table
all_genes <- data.frame()
for (name in names(all_results)){
  rows <- all_results[[name]]
  rows$comparison <- name
  all_genes <- rbind(all_genes, rows)}

#picking the most significant genes across all comparisons
top_genes <- all_genes %>%
  filter(significant == "Significant") %>%
  arrange(padj) %>%
  head(number_of_genes)

#keeping those genes in every comparison
heatmap_data <- all_genes %>%
  filter(gene_id %in% top_genes$gene_id)

#creating heatmap
heatmap_plot <- ggplot(aes(x = comparison, y = gene_id, fill = log2FoldChange), data = heatmap_data)+
  geom_tile(colour = "grey")+
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0)+
  labs(x = "Comparison",
       y = "Gene",
       fill = "Log2 fold change")
ggsave(paste0(output_folder, "/Q6_heatmap_top_genes.png"), plot = heatmap_plot, width = 6, height = 8)

#saving the data and report
write.csv(heatmap_data, paste0(output_folder, "/Q6_heatmap_data.csv"), row.names = FALSE)
print(paste("Q6: heatmap saved with", length(unique(heatmap_data$gene_id)), "genes"))

print(paste("All done!", output_folder))