dir.create("raw_data")
dir.create("clean_data")
dir.create("script")
dir.create("results")

rawdata1 <- read.csv(file.choose())
rawdata2 <- read.csv(file.choose())

write.csv(rawdata1, "raw_data/DEGs_data_1.csv", row.names = FALSE)
write.csv(rawdata2, "raw_data/DEGs_data_2.csv", row.names = FALSE)

str(rawdata1)
str(rawdata2)

input_dir <- "raw_data"
output_dir <- "results"

if(!dir.exists(output_dir)){
  dir.create(output_dir)
}


file_to_process <- c("DEGs_data_1.csv","DEGs_data_2.csv")
result_list <- list()


classify_gene <- function(logFC, padj){
  ifelse(padj < 0.05 & logFC < -1, "Downregulated",
         ifelse(padj < 0.05 & logFC >1, "Upregulated",
                "Not significant"))

}


for (file_names in file_to_process) {
  cat("\nProcessing:",file_names, "\n")
  
  input_file_path <- file.path(input_dir,file_names)
  
  data <-read.csv(input_file_path, header = TRUE)
  cat("file imported...\n")
  
  if ("padj" %in% names(data)){
    missing_count = sum(is.na(data$padj))
    cat("missing values in padj",missing_count,"\n")
    data$padj[is.na(data$padj)] <- 1
  }
  if ("logFC" %in% names(data)){
    missing_count = sum(is.na(data$logFC))
    cat("missing values in logFC",missing_count,"\n")
    data$logFC[is.na(data$logFC)] <- 1
  }
  data$status <- classify_gene(data$padj, data$logFC)
  cat("classify_gene has been calculated.\n")
  
  result_list[[file_names]] <- data
  
  output_file_path <- file.path(output_dir,paste0("classify_gene_results",file_names))
  write.csv(data,output_file_path,row.names = FALSE)
  cat("results saved to: ", output_file_path, "\n")
 
}

result_1 = result_list[[1]]
result_2 = result_list[[2]]

cat("Summary of classifications:\n")
print(table(data$status))



save.image(file = "IqraAnwar_Assignment_no_2.RData")










