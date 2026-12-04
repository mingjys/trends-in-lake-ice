# 1. Prepping Data
#Loading packages
library(readr)
library(dplyr)
library(factoextra)
library(ggplot2)
library(rpart)
library(rpart.plot)
#Assigning dataset
lake_data <- read.csv("https://raw.githubusercontent.com/mingjys/trends-in-lake-ice/refs/heads/main/data/tb_icd_nogroup.csv")
#Checking dataset dimensions and missing values
dim(lake_data)
sum(is.na(lake_data))
#Selecting numerical variables
pca_data <- lake_data %>%
select(duration, January:December)
#Standardizing data
normalized_lake_data <- scale(pca_data)


# 2. Principal Component Analysis
#Performing PCA
pca_res <- prcomp(
normalized_lake_data,
center= FALSE,
scale.= FALSE)
#Examining proportion of variance explained
summary(pca_res)
#Extracting loading vectors for PC1 and PC2
loadings_PC12 <- pca_res$rotation[, 1:2]
round(loadings_PC12, 3)


# 3. K-Means Clustering
#Extracting scores for the first two principal components
pca_scores <- as.data.frame(pca_res$x[, 1:2])
#Setting seed for reproducibility
set.seed(123)
#Elbow method to evaluate number of clusters
fviz_nbclust(pca_scores, kmeans, method= "wss") +
ggtitle("Elbow Method: Optimal Number of Clusters")
#K-means clustering with two clusters
set.seed(123)
k2 <- kmeans(pca_scores, centers= 2, nstart= 25)
#Visualizing clusters using PC1 and PC2
fviz_cluster(
k2,
data= pca_scores,
stand= TRUE,
geom= "point",
ellipse.type= "convex",
palette= c("#0072B2", "#D55E00"),
pointsize= 1,
ellipse.alpha= 0.2,
ggtheme= theme_bw()) +
labs(
title= "Cluster Plot: PC1 vs PC2",
x= "PC1",
y= "PC2") +
theme(
plot.title= element_text(face= "bold", hjust= 0.5),
axis.title= element_text(face= "bold"),
panel.grid.major= element_line(color= "grey90"),
panel.grid.minor= element_line(color= "grey95"),
legend.position= c(0.85, 0.15),
legend.title= element_blank(),
legend.background= element_rect(
fill= "white",
color= "black"))


# 4. Brightness Temperature Analysis
#Calculating average annual brightness temperature
lake_data$avg_bt <- rowMeans(lake_data[, month.name])
#Calculating seasonal brightness temperature difference
#Average of June and July minus average of December, January, and February
lake_data$seasonal_diff <-
((lake_data$June+lake_data$July) / 2) -
((lake_data$December+ lake_data$January + lake_data$February) / 3)
#Assigning observations to geographic regions
lake_data$region <- case_when(
lake_data$country %in% c("FINLAND", "SWEDEN") ~ "Finland/Sweden",
lake_data$country %in% c("UNITED STATES", "CANADA") ~ "North America",
lake_data$country == "GERMANY" ~ "Germany",
lake_data$country == "RUSSIA" ~ "Russia")
#Visualizing average brightness temperature and seasonal difference
ggplot(lake_data, aes(x= avg_bt, y= seasonal_diff, color= region)) +
geom_point(size= 1.5, alpha= 0.8) +
scale_color_manual(
values= c(
"Finland/Sweden"= "#56B4E9",
"Germany"= "#E69F00",
"North America"= "black",
"Russia"= "#CC79A7"),
breaks= c("Finland/Sweden", "Germany", "North America", "Russia")) +
labs(
title= "Average Brightness Temperature vs Seasonal Difference",
x= "Average Brightness Temperature (K)",
y= "Seasonal Brightness Temperature Difference (K)",
color= "Country Group") +
theme_bw() +
theme(
plot.title= element_text(face= "bold", hjust= 0.5),
axis.title= element_text(face= "bold"),
panel.grid.major= element_line(color= "grey90"),
panel.grid.minor= element_line(color= "grey95"),
legend.position= c(0.85, 0.85),
legend.title= element_text(face= "bold"),
legend.background= element_rect(
fill= "white",
color= "black"))


# 5. Classification Tree Analysis
#Prepping classification dataset
classification_data <- lake_data %>%
mutate(
dur_avg= duration/ avg_bt,
region= case_when(
country %in% c("FINLAND", "SWEDEN") ~ "NORDIC",
country %in% c("UNITED STATES", "CANADA") ~ "NORTH AMERICA",
country == "GERMANY" ~ "MUEGGELSEE",
country == "RUSSIA" ~ "BAIKAL"))
#Renaming predictor variables for visualization
classification_data$`Duration/Average Brightness Temp` <- classification_data$dur_avg
classification_data$`Seasonal Difference` <-classification_data$seasonal_diff
#Setting seed for reproducibility
set.seed(123)
#Constructing classification tree using two predictors
tree_full <- rpart(
region ~ `Duration/Average Brightness Temp` + `Seasonal Difference`,
data= classification_data,
method= "class",
control= rpart.control(cp= 0.0001))
#Examining complexity parameter table
printcp(tree_full)
#Identifying complexity parameter corresponding to four splits
cp_4 <- tree_full$cptable[
tree_full$cptable[, "nsplit"] == 4, "CP"]
#Pruning classification tree to four splits
tree_4 <- prune(tree_full, cp= cp_4)
#Visualizing four-split classification tree
rpart.plot(
tree_4,
type= 2,
extra= 104,
under= TRUE,
fallen.leaves= TRUE,
varlen= 0,
faclen= 0,
roundint= FALSE,
box.palette= list("#CC79A7", "#E69F00", "#56B4E9", "#AAAAAA"),
round= 1,
clip.right.labs= FALSE,
split.box= FALSE,
split.border.col= 0,
split.cex= 1,
branch= 1,
branch.lty= 1,
uniform= TRUE,
minbranch= 0.3,
eq= FALSE)


# 6. Classification Decision Boundary Visualization
#Visualizing classification tree decision boundaries
ggplot(classification_data,
aes(x= dur_avg, y= seasonal_diff, color= region)) +
geom_point(alpha= 1, size= 2) +
#Horizontal boundary at seasonal difference of 23 K
annotate(
"segment",
x= -Inf, xend= Inf,
y= 23, yend= 23,
color= "black", linewidth= 1.5) +
#Horizontal boundary at seasonal difference of 17 K
annotate(
"segment",
x= -Inf, xend= Inf,
y= 17, yend= 17,
color= "black", linewidth= 1.5) +
#Partial horizontal boundary at seasonal difference of 15 K
annotate(
"segment",
x= -Inf, xend= 0.39,
y= 15, yend= 15,
color= "black", linewidth= 1.5) +
#Partial vertical boundary at duration/average BT of 0.39
annotate(
"segment",
x= 0.39, xend= 0.39,
y= -Inf, yend= 17,
color= "black", linewidth= 1.5) +
#Assigning colors to geographic regions
scale_color_manual(
values= c(
"BAIKAL"= "#CC79A7",
"MUEGGELSEE"= "#E69F00",
"NORDIC"= "#56B4E9",
"NORTH AMERICA"= "black")) +
#Defining plot title and axis labels
labs(
title= "Duration/Average Brightness Temp vs Seasonal Difference",
x= "Duration/Average Brightness Temp",
y= "Seasonal Difference",
color= "Region") +
#Formatting horizontal axis
scale_x_continuous(
breaks= seq(0, 1, by= 0.25),
labels= scales::label_number(accuracy= 0.01)) +
#Formatting plot appearance
theme_bw(base_size= 14) +
theme(
plot.title= element_text(face= "bold", hjust= 0.5),
axis.title= element_text(face= "bold"),
panel.border= element_rect(
color= "black",
fill= NA,
linewidth= 0.5),
panel.grid.major= element_line(color= "grey90"),
panel.grid.minor= element_line(color= "grey95"),
legend.position= c(0.88, 0.88),
legend.title= element_text(face= "bold"),
legend.background= element_rect(
fill= "white",
color= "black",
linewidth= 0.8)) +
#Setting plotting limits
coord_cartesian(
xlim= c(0, 1.01),
ylim= c(8.4, 30.6),
expand= FALSE)
