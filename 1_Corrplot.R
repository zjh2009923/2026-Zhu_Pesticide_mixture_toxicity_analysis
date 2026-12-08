library(corrplot)

# Read in data
n <- read.csv("Data/data2A.csv")

# Correlation matrix
C <- cor(n)

corrplot(
  C,
  method = "number",
  number.cex = 0.3,
  tl.cex = 0.4
)

# Read in cleared data
m <- read.csv("Data/finaldatafinal.csv")