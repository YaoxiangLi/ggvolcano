# Load the example data from the package
data <- read.csv(system.file("extdata", "example.csv", package = "ggvolcano"))

# Create the volcano plot using the updated ggvolcano function
ggvolcano(data,
          logFC_col = "log2FoldChange", # Column containing log2 fold changes
          pval_col = "pvalue",          # Column containing p-values
          pval_cutoff = 10e-4,          # Cutoff for significance in p-values
          logFC_cutoff = 1.5,           # Cutoff for significance in fold change
          x_limits = c(-5.5, 5.5),      # X-axis limits
          y_limits = c(0, -log10(10e-12)), # Y-axis limits
          title = "Example Volcano plot",   # Title of the plot
          caption = "FC cutoff, 1.5; p-value cutoff, 10e-4", # Caption of the plot
          gridlines = list(major = TRUE, minor = TRUE), # Show major and minor grid lines
          horizontal_line = 10e-8)
