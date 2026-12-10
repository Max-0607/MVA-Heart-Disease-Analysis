## ----setup, include=FALSE-------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE,
                      results = "hide", fig.align = "center")
library(FactoMineR)
library(factoextra)
library(cluster)
library(MASS)
set.seed(42)


## ----data-preparation, include=FALSE--------------------------------------------------------------------
data <- read.csv2("euroleague_25_26.csv")
data$No <- NULL
aux <- strsplit(data$Min, ":")
data$`Min 2` <- as.numeric(sapply(aux, `[`, 1))
rownames(data) <- make.unique(as.character(data$PLAYER))
data$PLAYER <- NULL
data$Min <- NULL
data <- data[data$`Min 2` >= 5 & data$GP >= 5, ]
data$TEAM <- as.factor(data$TEAM)
data$POSITION <- as.factor(data$POSITION)
str(data)
num_vars <- sapply(data, is.numeric)


## ----pca-analysis, include=FALSE------------------------------------------------------------------------
quali_vars <- which(names(data) %in% c("TEAM", "POSITION"))
quanti_vars <- which(names(data) == "PIR")
pca <- PCA(data, scale.unit = TRUE, ncp = 3,
           quali.sup = quali_vars, quanti.sup = quanti_vars, graph = FALSE)
res.hcpc.pca <- HCPC(pca, nb.clust = -1, consol = FALSE, graph = FALSE)
pca_tree <- res.hcpc.pca$call$t$tree
pca_dist <- dist(pca$ind$coord[pca_tree$labels, ])
k_values <- 2:10
pca_sil <- sapply(k_values, function(k) {
  groups <- cutree(pca_tree, k = k)
  mean(silhouette(groups, pca_dist)[, "sil_width"])
})
res.hcpc.pca <- HCPC(pca, nb.clust = 4, consol = FALSE, graph = FALSE)
pca_groups <- res.hcpc.pca$data.clust$clust
names(pca_groups) <- rownames(res.hcpc.pca$data.clust)
k_pca <- 4
pca_group <- pca_groups[rownames(data)]


## ----pca-plots, fig.width=4.2, fig.height=2.7, out.width="48%", fig.show="hold", fig.align="center"-----
fviz_dend(res.hcpc.pca, rect = TRUE, rect_fill = TRUE,
          show_labels = FALSE, main = "PCA - Dendrogram")
plot(k_values, pca_sil, type = "b", pch = 19,
     xlab = "Number of clusters", ylab = "Average silhouette",
     main = "PCA - Silhouette index")


## ----pca-profiling, include=FALSE-----------------------------------------------------------------------
pca_means <- aggregate(data[, num_vars], by = list(Cluster = pca_group), FUN = mean)
rownames(pca_means) <- paste("C", pca_means$Cluster, sep = "")
pca_pos <- round(100 * prop.table(table(pca_group, data$POSITION), 1), 1)
pca_team <- round(100 * prop.table(table(pca_group, data$TEAM), 1), 1)
res.hcpc.pca$desc.var$quanti
res.hcpc.pca$desc.var$category
res.hcpc.pca$desc.ind$para


## ----pca-table, results='asis'--------------------------------------------------------------------------
selected <- c("Min 2", "PTS", "X2P.", "TR", "AST", "BLK", "PIR")
knitr::kable(round(t(pca_means[, selected]), 2), booktabs = TRUE,
             col.names = paste("Cluster", pca_means$Cluster))


## ----mca-analysis, include=FALSE------------------------------------------------------------------------
mca_data <- data
mca_data[num_vars] <- lapply(mca_data[num_vars], function(x) {
  factor(ifelse(x > mean(x), "Over average", "Below average"))
})
mca <- MCA(mca_data, ncp = 5, graph = FALSE)
res.hcpc.mca <- HCPC(mca, nb.clust = -1, consol = FALSE, graph = FALSE)
mca_tree <- res.hcpc.mca$call$t$tree
mca_dist <- dist(mca$ind$coord[mca_tree$labels, ])
mca_sil <- sapply(k_values, function(k) {
  groups <- cutree(mca_tree, k = k)
  mean(silhouette(groups, mca_dist)[, "sil_width"])
})
res.hcpc.mca <- HCPC(mca, nb.clust = 3, consol = FALSE, graph = FALSE)
mca_groups <- res.hcpc.mca$data.clust$clust
names(mca_groups) <- rownames(res.hcpc.mca$data.clust)
k_mca <- 3
mca_group <- mca_groups[rownames(data)]


## ----mca-plots, fig.width=4.2, fig.height=2.7, out.width="48%", fig.show="hold", fig.align="center"-----
fviz_dend(res.hcpc.mca, rect = TRUE, rect_fill = TRUE,
          show_labels = FALSE, main = "MCA - Dendrogram")
plot(k_values, mca_sil, type = "b", pch = 19,
     xlab = "Number of clusters", ylab = "Average silhouette",
     main = "MCA - Silhouette index")


## ----mca-profiling, include=FALSE-----------------------------------------------------------------------
mca_means <- aggregate(data[, num_vars], by = list(Cluster = mca_group), FUN = mean)
rownames(mca_means) <- paste("C", mca_means$Cluster, sep = "")
mca_pos <- round(100 * prop.table(table(mca_group, data$POSITION), 1), 1)
mca_team <- round(100 * prop.table(table(mca_group, data$TEAM), 1), 1)
res.hcpc.mca$desc.var$category
res.hcpc.mca$desc.ind$para


## ----mca-table, results='asis'--------------------------------------------------------------------------
knitr::kable(round(t(mca_means[, selected]), 2), booktabs = TRUE,
             col.names = paste("Cluster", mca_means$Cluster))


## ----mca-map, fig.width=7, fig.height=3.0, out.width="85%"----------------------------------------------
fviz_cluster(res.hcpc.mca, geom = "point", show.clust.cent = TRUE,
             main = "MCA - Factor Map")


## ----normality-tests, include=FALSE---------------------------------------------------------------------

data2 <- data
names(data2)[names(data2) == "X2P."]  <- "TwoP.Pct"
names(data2)[names(data2) == "X3P."]  <- "ThreeP.Pct"
names(data2)[names(data2) == "FT."]   <- "FT.Pct"
names(data2)[names(data2) == "Min 2"] <- "Minutes"
 
num_names <- names(data2)[sapply(data2, is.numeric)]

normality <- data.frame(
  Variable  = num_names,
  Shapiro_p = sapply(num_names, function(v) shapiro.test(data2[[v]])$p.value),
  KS_p      = sapply(num_names, function(v) {
    x <- data2[[v]]
    suppressWarnings(ks.test(x, "pnorm", mean = mean(x), sd = sd(x))$p.value)
  })
)
normality$Normal <- normality$Shapiro_p > 0.05 & normality$KS_p > 0.05
rownames(normality) <- NULL
normality$Shapiro_p <- round(normality$Shapiro_p, 4)
normality$KS_p <- round(normality$KS_p, 4)
normality
 
normal_vars <- normality$Variable[normality$Normal]
normal_vars


## ----normality-plots, fig.height=3.2, fig.width=10, out.width="100%"------------------------------------
par(mfrow = c(2, length(normal_vars)), mar = c(2.5, 2.5, 1.8, 0.5),
    mgp = c(1.4, 0.4, 0), cex = 0.6)
for (v in normal_vars) {
  hist(data2[[v]], main = v, xlab = "", ylab = "", col = "lightblue")
}
for (v in normal_vars) {
  qqnorm(data2[[v]], main = paste("QQ -", v), xlab = "", ylab = "")
  qqline(data2[[v]], col = "red")
}
par(mfrow = c(1, 1))


## ----scale-normal-vars, include=FALSE-------------------------------------------------------------------

clust_data <- scale(data2[, normal_vars])
 
# Full player names made the dendrograms unreadable, so we build a short unique code: initials of the
# first names + first 4 letters of the surname (e.g. "THOMAS WALKUP" -> "TWALK")
make_code <- function(x) {
  x <- toupper(gsub("\\.[0-9]+$", "", x))   # drop the make.unique suffix
  sapply(strsplit(trimws(x), "[^A-Za-z]+"), function(p) {
    p <- p[nchar(p) > 0]
    suf <- p %in% c("JR", "SR", "II", "III", "IV")   # ignore JR., III, ...
    if (!all(suf)) p <- p[!suf]
    last <- p[length(p)]
    first <- p[-length(p)]
    paste0(paste(substr(first, 1, 1), collapse = ""), substr(last, 1, 4))
  })
}
 
rownames(clust_data) <- make.unique(make_code(rownames(data2)), sep = "")
 
player_codes <- data.frame(Code = rownames(clust_data),
                           Player = rownames(data2))
head(player_codes)

boxplot(clust_data, main = "Standardised variables (|z| > 3 = extreme)",
        col = "lightgray")
abline(h = c(-3, 3), col = "red", lty = 2)
which(apply(abs(clust_data), 1, max) > 3)
 
d <- dist(clust_data, method = "euclidean")


## ----dendrograms, fig.height=8, fig.width=10, fig.show="hide"-------------------------------------------
methods <- c("single", "complete", "average", "ward.D2", "centroid")
fits <- lapply(methods, function(m) hclust(d, method = m))
names(fits) <- methods
 
par(mfrow = c(3, 2), cex = 0.6)
for (m in methods) {
  plot(fits[[m]], main = paste("Dendrogram -", m), xlab = "", sub = "")
}
par(mfrow = c(1, 1))


## ----ward-dendrogram, fig.width=6, fig.height=4, out.width="80%", fig.align="center", echo=FALSE--------
chosen_method <- "ward.D2"
k_hc <- 2
k_hc_alt <- 3
 
hc_fit <- fits[[chosen_method]]
plot(hc_fit, main = paste("Dendrogram -", chosen_method),
     xlab = "", sub = "", cex = 0.6)
rect.hclust(hc_fit, k = k_hc_alt, border = "blue")
rect.hclust(hc_fit, k = k_hc, border = "red")
 
legend("topright", legend = c("k = 2", "k = 3"),
       col = c("red", "blue"), lty = 1, bty = "n", cex = 0.8)


round(rev(tail(hc_fit$height, 8)), 2)
 
hc_groups <- cutree(hc_fit, k = k_hc)
table(hc_groups)


## ----k-selection, fig.height=2.8, fig.width=10, out.width="100%", results="hide"------------------------
set.seed(42)
k_values <- 2:10
n <- nrow(clust_data)
 
km_list <- lapply(k_values, function(k)
  kmeans(clust_data, centers = k, nstart = 25))
 
twss <- sapply(km_list, function(k) k$tot.withinss)
pseudo_f <- sapply(seq_along(k_values), function(i) {
  k <- k_values[i]
  (km_list[[i]]$betweenss * (n - k)) / (km_list[[i]]$tot.withinss * (k - 1))
})
avg_sil <- sapply(km_list, function(k)
  mean(silhouette(k$cluster, d)[, "sil_width"]))
 
par(mfrow = c(1, 3), mar = c(4, 4, 2, 1))
plot(k_values, twss, type = "b", xlab = "Number of clusters",
     ylab = "TWSS", main = "Elbow (TWSS)")
plot(k_values, pseudo_f, type = "b", xlab = "Number of clusters",
     ylab = "Pseudo-F", main = "Pseudo-F index")
plot(k_values, avg_sil, type = "b", xlab = "Number of clusters",
     ylab = "Average silhouette", main = "Silhouette index")
par(mfrow = c(1, 1))
 
data.frame(
  Clusters   = k_values,
  TWSS       = round(twss, 2),
  Pseudo_F   = round(pseudo_f, 2),
  Silhouette = round(avg_sil, 3)
)


## ----kmeans, results="hide"-----------------------------------------------------------------------------
k_km <- 2
set.seed(42)
km <- kmeans(clust_data, centers = k_km, nstart = 25)
 
km_groups <- km$cluster
table(km_groups)
 

round(km$betweenss / km$totss, 3)


## ----kmeans-plots, out.width="60%", fig.width=6, fig.height=4.5-----------------------------------------
fviz_cluster(km, data = clust_data, repel = TRUE,
             labelsize = 7, main = "k-means clusters")
 


## ----kmeans-descriptive, results="asis"-----------------------------------------------------------------
desc_mean <- aggregate(data2[, normal_vars],
                       by = list(Cluster = km_groups), FUN = mean)
desc_sd <- aggregate(data2[, normal_vars],
                     by = list(Cluster = km_groups), FUN = sd)
 
desc_table <- data.frame(
  Variable = normal_vars,
  sapply(seq_len(k_km), function(k)
    paste0(round(unlist(desc_mean[k, normal_vars]), 2), " (",
           round(unlist(desc_sd[k, normal_vars]), 2), ")")),
  Overall = paste0(round(colMeans(data2[, normal_vars]), 2), " (",
                   round(apply(data2[, normal_vars], 2, sd), 2), ")")
)
names(desc_table) <- c("Variable", paste("Cluster", seq_len(k_km)), "Overall")
desc_table$Variable <- as.character(desc_table$Variable)
desc_table <- rbind(desc_table,
                    c("n", as.character(as.vector(table(km_groups))),
                      as.character(nrow(data2))))
knitr::kable(desc_table, caption = "k-means clusters: mean (sd)")


## ----da-rename, results='hide'--------------------------------------------------------------------------
da_data <- data
names(da_data)[names(da_data) == "X2P."]  <- "TwoPpct"
names(da_data)[names(da_data) == "X3P."]  <- "ThreePpct"
names(da_data)[names(da_data) == "FT."]   <- "FTpct"
names(da_data)[names(da_data) == "Min 2"] <- "Min2"
da_data$POSITION <- droplevels(da_data$POSITION)


## ----da-normality, results='hide'-----------------------------------------------------------------------
num_vars_da <- names(da_data)[sapply(da_data, is.numeric)]
candidates  <- setdiff(num_vars_da, c("TR", "PIR"))
 
shapiro_p <- sapply(da_data[candidates],
                    function(x) shapiro.test(x)$p.value)
 
norm_table <- data.frame(
  Variable = names(shapiro_p),
  p.value  = round(shapiro_p, 4),
  Normal   = ifelse(shapiro_p > 0.05, "Yes", "No")
)
knitr::kable(norm_table[order(-norm_table$p.value), ],
             row.names = FALSE,
             caption = "Shapiro-Wilk normality tests")
 
norm_vars <- names(shapiro_p)[shapiro_p > 0.05]


## ----da-group-sizes,results='hide'----------------------------------------------------------------------
pos_counts <- table(da_data$POSITION)
knitr::kable(t(as.matrix(pos_counts)), caption = 'Number of players per position')


## ----da-boxm, results='hide'----------------------------------------------------------------------------
box_m_test <- function(X, g) {
  X <- as.matrix(X)
  g <- droplevels(as.factor(g))
  p <- ncol(X); k <- nlevels(g)
  n <- as.vector(table(g)); N <- sum(n)
 
  # Group covariance matrices and pooled covariance matrix
  S_i <- lapply(levels(g), function(l) cov(X[g == l, , drop = FALSE]))
  S_p <- Reduce(`+`, Map(function(S, ni) (ni - 1) * S, S_i, n)) / (N - k)
 
  M  <- (N - k) * log(det(S_p)) -
        sum((n - 1) * sapply(S_i, function(S) log(det(S))))
  c1 <- (sum(1 / (n - 1)) - 1 / (N - k)) *
        (2 * p^2 + 3 * p - 1) / (6 * (p + 1) * (k - 1))
 
  stat <- M * (1 - c1)
  df   <- p * (p + 1) * (k - 1) / 2
  list(statistic = stat, df = df,
       p.value = pchisq(stat, df, lower.tail = FALSE))
}
 
boxm <- box_m_test(da_data[, norm_vars], da_data$POSITION)
 
data.frame(Chi.sq  = round(boxm$statistic, 2),
           df      = boxm$df,
           p.value = signif(boxm$p.value, 3))
 
use_qda <- boxm$p.value < 0.05


## ----da-fit, results='hide'-----------------------------------------------------------------------------
da_formula <- as.formula(paste("POSITION ~", paste(norm_vars, collapse = " + ")))
 
# Equal priors would also be possible; here priors = group proportions (default)
if (use_qda) {
  da_fit <- qda(da_formula, data = da_data)
  da_cv  <- qda(da_formula, data = da_data, CV = TRUE)
} else {
  da_fit <- lda(da_formula, data = da_data)
  da_cv  <- lda(da_formula, data = da_data, CV = TRUE)
}
method_name <- if (use_qda) "Quadratic Discriminant Analysis (QDA)" else "Linear Discriminant Analysis (LDA)"
da_fit


## ----da-lda-plot, eval = !use_qda, fig.width=6, fig.height=5, out.width="60%"---------------------------
# Only shown for LDA: players on the two discriminant functions
lda_scores <- predict(da_fit)$x
pos_cols <- c("darkorange", "steelblue", "forestgreen")
plot(lda_scores[, 1], lda_scores[, 2],
     col = pos_cols[as.numeric(da_data$POSITION)], pch = 19,
     xlab = "LD1", ylab = "LD2",
     main = "LDA - Players on the discriminant functions")
legend("topright", legend = levels(da_data$POSITION),
       col = pos_cols, pch = 19, bty = "n")


## ----da-confusion, results='asis'-----------------------------------------------------------------------
pred_resub <- predict(da_fit, da_data)$class
pred_cv    <- da_cv$class
 
tab_resub <- table(Real = da_data$POSITION, Predicted = pred_resub)
tab_cv    <- table(Real = da_data$POSITION, Predicted = pred_cv)
 
knitr::kable(tab_resub, caption = "Real vs. predicted position (resubstitution)")
knitr::kable(tab_cv,    caption = "Real vs. predicted position (leave-one-out CV)")
 
# Correct classification rate per position and overall
rate_resub <- diag(prop.table(tab_resub, 1))
rate_cv    <- diag(prop.table(tab_cv, 1))
acc_resub  <- sum(diag(tab_resub)) / sum(tab_resub)
acc_cv     <- sum(diag(tab_cv)) / sum(tab_cv)
 
knitr::kable(
  data.frame(Position = c(names(rate_resub), "Overall"),
             Resubstitution = round(100 * c(rate_resub, acc_resub), 1),
             LOOCV = round(100 * c(rate_cv, acc_cv), 1)),
  row.names = FALSE,
  caption = "Correct classification rates (%)"
)
 
best_pos  <- names(which.max(rate_cv))
worst_pos <- names(which.min(rate_cv))


## ----da-pressq, results='asis'--------------------------------------------------------------------------
press_q <- function(tab) {
  N <- sum(tab); n <- sum(diag(tab)); K <- nrow(tab)
  Q <- (N - n * K)^2 / (N * (K - 1))
  c(N = N, Correct = n, K = K, Q = round(Q, 2),
    p.value = signif(pchisq(Q, df = 1, lower.tail = FALSE), 3))
}
 
q_resub <- press_q(tab_resub)
q_cv    <- press_q(tab_cv)
 
knitr::kable(rbind(Resubstitution = q_resub, LOOCV = q_cv),
             caption = "Press's Q statistic")
 
crit <- qchisq(0.95, df = 1)

