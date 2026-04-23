
# ===============================
# IRIS CLUSTERING MINI PROJECT 
# ===============================


install.packages("ggplot2")
install.packages("cluster")

library(ggplot2)
library(cluster)

# Step 2: Load and Explore Dataset
data(iris)

head(iris)
str(iris)
summary(iris)

iris_features <- iris[, 1:4]

# Scale data
iris_scaled <- scale(iris_features)

# Step 4: Elbow Method to find optimal k
wss <- numeric(10)

for(k in 1:10) {
  km <- kmeans(iris_scaled, centers = k, nstart = 25)
  wss[k] <- km$tot.withinss
}

plot(1:10, wss, type = "b", pch = 19,
     xlab = "Number of Clusters (k)",
     ylab = "Within Sum of Squares",
     main = "Elbow Method")

# From graph → Optimal k = 3

# Step 5: Apply K-means
set.seed(123)
kmeans_result <- kmeans(iris_scaled, centers = 3, nstart = 25)

# View cluster info
print(kmeans_result$size)
print(kmeans_result$centers)

# Step 6: Add Cluster Labels
iris$Cluster <- as.factor(kmeans_result$cluster)

head(iris)

# Step 7: Compare with Actual Species
confusion_matrix <- table(Actual = iris$Species,
                          Cluster = iris$Cluster)
print(confusion_matrix)
      
# K-means is unsupervised → cluster numbers may not match species exactly

# Step 8: Visualization

# Sepal Plot
ggplot(iris, aes(Sepal.Length, Sepal.Width,
                 color = Cluster, shape = Species)) +
  geom_point(size = 3) +
  ggtitle("Sepal Clustering") +
  theme_minimal()

# Petal Plot
ggplot(iris, aes(Petal.Length, Petal.Width,
                 color = Cluster, shape = Species)) +
  geom_point(size = 3) +
  ggtitle("Petal Clustering") +
  theme_minimal()

# Step 9: PCA Visualization
pca <- prcomp(iris_scaled)

pca_data <- data.frame(
  PC1 = pca$x[,1],
  PC2 = pca$x[,2],
  Cluster = iris$Cluster,
  Species = iris$Species
)

ggplot(pca_data, aes(PC1, PC2,
                     color = Cluster, shape = Species)) +
  geom_point(size = 3) +
  ggtitle("PCA Visualization") +
  theme_minimal()

# Step 10: Silhouette Score (Cluster Quality)
sil <- silhouette(kmeans_result$cluster, dist(iris_scaled))
avg_sil <- mean(sil[,3])

cat("Average Silhouette Score:", round(avg_sil, 3), "\n")

# Interpretation
if(avg_sil > 0.5) {
  cat("Good clustering\n")
} else if(avg_sil > 0.25) {
  cat("Moderate clustering\n")
} else {
  cat("Poor clustering\n")
}

# Step 11: Final Summary
cat("\n===== FINAL SUMMARY =====\n")
cat("Dataset: Iris\n")
cat("Method: K-means Clustering\n")
cat("Clusters: 3\n")
cat("Silhouette Score:", round(avg_sil, 3), "\n")
cat("=========================\n")






