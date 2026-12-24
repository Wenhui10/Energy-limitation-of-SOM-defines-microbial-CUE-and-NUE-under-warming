library(ggplot2)
library(reshape2)
library(tidyverse)
library(ggpubr)
library(ggsci)
library(effsize)
library(lme4)
library(car)
library(openxlsx)
library(scales)
library(dplyr)
library(ggplot2)
library(ggpubr)
library(ggh4x)
library(scales)
library(tidyverse)
library(openxlsx)
library(patchwork)
library(ggrepel)
# FIG1
setwd("D:/R code/N+W")
getwd()

#################################################################### FIG1
data1 <- read.xlsx("NW_DATA.xlsx", sheet = "COR")
data <- data1 %>% dplyr::select(1:4, `Growth.C`, `Respiration`, `CUE`, `Growth.N`, `GNR`, `NUE`)
mydata1 <- melt(
  data,
  id.vars = c("ID", "group", "Nadd", "Warming"),
  variable.name = "variable",
  value.name = "value"
)
format_p_value <- function(p) {
  ifelse(p < 0.001,
         "p<0.001",
         sprintf("p=%.3f", p))
}

# Create plot
p <- ggplot(data = mydata1, aes(x = Nadd, y = value, fill = Warming)) +
  geom_bar(
    stat = "summary",
    fun = "mean",
    position = position_dodge(width = 0.8),
    width = 0.7,
    alpha = 0.7
  ) +
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    color = "black",
    width = 0.2,
    linewidth = 0.3,
    position = position_dodge(width = 0.8)
  ) +
  stat_compare_means(
    aes(label = ifelse(after_stat(p) < 0.001, "p<0.001",
                       sprintf("p=%.3f", after_stat(p)))),
    method = "t.test",
    hide.ns = TRUE,
    label.x = 1.5,
    label.y = Inf,
    size = 4,
    vjust = 1.5
  ) +
  facet_wrap(~variable, ncol = 3, scales = "free_y") +
  facetted_pos_scales(
    y = list(
      variable == "Growth.C" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.58, 0.1)),
        # limits = c(1.38, 1.5)
      ),
      variable == "Respiration" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.75, 0.05)),
        # limits = c(204000, 214000)
      ),
      variable == "CUE" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.82, 0.05)),
        # limits = c(1.38, 1.5)
      ),
      variable == "Growth.N" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.55, 0.05)),
        # limits = c(1.38, 1.5)
      ),
      variable == "GNR" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.10, 0.2)),
        # limits = c(1.38, 1.5)
      ),
      variable == "NUE" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.30, 0.15)),
        # limits = c(1.38, 1.5)
      ),
      variable == "CUE/NUE" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.30, 0.15)),
        # limits = c(16500, 17500)
      )
    )
  ) +
  scale_fill_manual(
    values = c("#62b1ff", "#ff6e6e"),
    name = " ",
    labels = c("Ambient", "Warming")
  ) +
  theme_test() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 24),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12, color = "black"),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.1, "cm"),
    legend.position = "none",
    legend.title = element_text(face = "bold", size = 12),
    legend.text = element_text(size = 11),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  )

p
################################################################## FIG2

data <- data1 %>% dplyr::select(1:4, "TG-T50[SOM]", "TG-T50[oPOM]", "TG-T50[MAOM]",
                                "SOCStab-OM./.Lab-OM", "POCStab-OM./.Lab-OM", "MAOCStab-OM./.Lab-OM")
mydata1 <- melt(
  data,
  id.vars = c("ID", "group", "Nadd", "Warming"),
  variable.name = "variable",
  value.name = "value"
)

format_p_value <- function(p) {
  ifelse(p < 0.001,
         "p<0.001",
         sprintf("p=%.3f", p))
}

# Create plot
p2A <- ggplot(data = mydata1, aes(x = Nadd, y = value, fill = Warming)) +
  geom_bar(
    stat = "summary",
    fun = "mean",
    position = position_dodge(width = 0.8),
    width = 0.7,
    alpha = 0.7
  ) +
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    color = "black",
    width = 0.2,
    size = 0.5,
    position = position_dodge(width = 0.8)
  ) +
  stat_compare_means(
    aes(label = ifelse(after_stat(p) < 0.001, "p<0.001",
                       sprintf("p=%.3f", after_stat(p)))),
    method = "t.test",
    hide.ns = TRUE,
    label.x = 1.5,
    label.y = Inf,
    size = 4,
    vjust = 1.5
  ) +
  facet_wrap(~variable, ncol = 3, scales = "free_y") +
  facetted_pos_scales(
    y = list(
      variable == "TG-T50[SOM]" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.95, 0.01)),
        # limits = c(1.38, 1.5)
      ),
      variable == "TG-T50[oPOM]" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.96, 0.01)),
        # limits = c(204000, 214000)
      ),
      variable == "TG-T50[MAOM]" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.96, 0.01)),
        # limits = c(1.38, 1.5)
      ),
      variable == "SOCStab-OM./.Lab-OM" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.85, 0.03)),
        # limits = c(1.38, 1.5)
      ),
      variable == "POCStab-OM./.Lab-OM" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.88, 0.03)),
        # limits = c(1.38, 1.5)
      ),
      variable == "MAOCStab-OM./.Lab-OM" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.90, 0.03)),
        # limits = c(1.38, 1.5)
      )
    )
  ) +
  scale_fill_manual(
    values = c("#62b1ff", "#ff6e6e"),
    name = " ",
    labels = c("Ambient", "Warming")
  ) +
  theme_test() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 24),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12, color = "black"),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.1, "cm"),
    legend.position = "none",
    legend.title = element_text(face = "bold", size = 12),
    legend.text = element_text(size = 11),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  )

p2A

# ==============================================================================
# FIG 2B###################
data <- data1 %>% dplyr::select(1:4, "Enthalpy[SOM]", "Enthalpy[oPOM]", "Enthalpy[MAOM]",
                                "Ea[SOM]", "Ea[oPOM]", "Ea[MAOM]")

library(dplyr)
library(tidyr)
library(ggplot2)

# ============================================================

# ============================================================
df_raw <- data %>%
  dplyr::select(ID, group, Nadd, Warming,
                `Enthalpy[SOM]`, `Enthalpy[oPOM]`, `Enthalpy[MAOM]`,
                `Ea[SOM]`, `Ea[oPOM]`, `Ea[MAOM]`)

df_long <- df_raw %>%
  pivot_longer(
    cols = c(`Enthalpy[SOM]`, `Enthalpy[oPOM]`, `Enthalpy[MAOM]`,
             `Ea[SOM]`, `Ea[oPOM]`, `Ea[MAOM]`),
    names_to = c(".value", "Fraction"),
    names_pattern = "(Enthalpy|Ea)\\[(.*)\\]"
  ) %>%
  rename(H = Enthalpy, Ea = Ea) %>%
  mutate(Fraction = factor(Fraction, levels = c("SOM", "oPOM", "MAOM")))

# ============================================================
# 2.
# ============================================================
df_long <- df_long %>%
  group_by(Fraction) %>%
  mutate(
    Delta_H  = H  - mean(H,  na.rm = TRUE),
    Delta_Ea = Ea - mean(Ea, na.rm = TRUE)
  ) %>%
  ungroup()

# ============================================================
# 3.
# ============================================================
df_summary <- df_long %>%
  group_by(Fraction, Warming, Nadd) %>%
  summarise(
    mean_dH  = mean(Delta_H,  na.rm = TRUE),
    mean_dEa = mean(Delta_Ea, na.rm = TRUE),
    se_dH    = sd(Delta_H,  na.rm = TRUE) / sqrt(sum(!is.na(Delta_H))),
    se_dEa   = sd(Delta_Ea, na.rm = TRUE) / sqrt(sum(!is.na(Delta_Ea))),
    n        = sum(!is.na(Delta_H)),
    .groups  = "drop"
  ) %>%
  mutate(
    Warming_lab = factor(Warming, levels = c("Ambient", "Warming")),
    N_lab       = factor(Nadd, levels = c("N0", "N1"),
                         labels = c("Without N", "With N"))
  )

print(df_summary)

p_quad <- ggplot(df_summary,
                 aes(x = mean_dEa, y = mean_dH,
                     color = Warming_lab, shape = N_lab)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  
  geom_errorbar(aes(ymin = mean_dH - se_dH, ymax = mean_dH + se_dH),
                width = 0, linewidth = 0.4, alpha = 0.2) +
  geom_errorbar(aes(xmin = mean_dEa - se_dEa, xmax = mean_dEa + se_dEa),
                width = 0, linewidth = 0.4, alpha = 0.2, orientation = "y") +
  
  geom_point(size = 8) +
  
  facet_wrap(~ Fraction, scales = "free", nrow = 1) +
  
  # coord_cartesian(xlim = c(-2, 2)) +
  
  scale_color_manual(values = c(Ambient = "#62b1ff", Warming = "#ff6e6e")) +
  scale_shape_manual(values = c("Without N" = 16, "With N" = 17)) +
  
  labs(
    x = expression(Delta * E[a] * " (kJ mol"^-1 * ")"),
    y = expression(Delta * H * " (kJ mol"^-1 * ")"),
    color = "Warming",
    shape = "Nitrogen"
  ) +
  
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 10),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "none"
  )

print(p_quad)

# ==============================================================================
# FIG 2C: PCA biplot of the three indicator classes + two-way ANOVA decomposition
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Read data
# ------------------------------------------------------------------------------
data <- data1

# ------------------------------------------------------------------------------
class_list <- list("Resource imbalance" = c("TER", "CN.imbalance"))

# ------------------------------------------------------------------------------
# 3. PCA function: biplot (p_biplot style) + two-way ANOVA decomposition
# ------------------------------------------------------------------------------
plot_pca_axis <- function(df, vars, axis_name) {
  
  sub_mat <- df[, vars, drop = FALSE]
  
  # ---- PCA ----
  pca <- prcomp(scale(sub_mat), center = FALSE)
  var_explained <- round(summary(pca)$importance[2, 1:2] * 100, 1)
  
  # ---- Sample scores ----
  scores <- as.data.frame(pca$x[, 1:2])
  scores$Warming <- factor(df$Warming)
  scores$Nadd    <- factor(df$Nadd)
  scores$group   <- df$group
  
  # ---- Group centroids (Warming x Nadd) ----
  centroid <- scores %>%
    group_by(Warming, Nadd) %>%
    summarise(PC1_mean = mean(PC1), PC2_mean = mean(PC2), .groups = "drop")
  
  # ---- Two-way ANOVA ----
  aov_res <- summary(aov(PC1 ~ Warming * Nadd, data = scores))[[1]]
  
  get_row <- function(tab, term) {
    rn <- trimws(rownames(tab))
    i  <- which(rn == term)
    if (length(i) != 1) {
      stop("Term not found: ", term, "; available rows: ", paste(rn, collapse = ", "))
    }
    i
  }
  
  i_w  <- get_row(aov_res, "Warming")
  i_n  <- get_row(aov_res, "Nadd")
  i_wn <- get_row(aov_res, "Warming:Nadd")
  
  p_w  <- aov_res$`Pr(>F)`[i_w]
  p_n  <- aov_res$`Pr(>F)`[i_n]
  p_wn <- aov_res$`Pr(>F)`[i_wn]
  
  # ---- Format p values ----
  fmt_p <- function(p) {
    if (is.na(p)) return("")
    if (p < 0.001) return("< 0.001")
    sprintf("%.3f", p)
  }
  get_star <- function(p) {
    if (is.na(p)) return("")
    if (p < 0.001) return("***")
    if (p < 0.01)  return("**")
    if (p < 0.05)  return("*")
    ""
  }
  
  annot_text <- paste0(
    "Warming: p = ", fmt_p(p_w), get_star(p_w), "\n",
    "Nadd: p = ",    fmt_p(p_n), get_star(p_n),
    if (!is.na(p_wn)) {
      paste0("\nWarming x Nadd: p = ", fmt_p(p_wn), get_star(p_wn))
    } else ""
  )
  
  # ---- Loading vectors ----
  loadings <- as.data.frame(pca$rotation[, 1:2])
  loadings$Variable <- rownames(loadings)
  arrow_scale <- 2.8
  loadings <- loadings %>%
    mutate(PC1 = PC1 * arrow_scale, PC2 = PC2 * arrow_scale)
  
  # ---- Plot (p_biplot style) ----
  p <- ggplot() +
    # Sample points: semi-transparent
    geom_point(data = scores,
               aes(x = PC1, y = PC2, shape = Nadd, color = Warming),
               size = 5, alpha = 0.05) +
    # Group centroids: large points
    geom_point(data = centroid,
               aes(x = PC1_mean, y = PC2_mean, shape = Nadd, color = Warming),
               size = 6, show.legend = FALSE) +
    scale_color_manual(
      values = c("Ambient" = "#62b1ff", "Warming" = "#ff6e6e"),
      name = " "
    ) +
    scale_shape_manual(
      values = c("N0" = 16, "N1" = 17),
      labels = c("N0" = "Without N", "N1" = "With N")
    ) +
    # Zero lines
    geom_hline(yintercept = 0, linetype = "dashed",
               color = "grey60", linewidth = 0.3) +
    geom_vline(xintercept = 0, linetype = "dashed",
               color = "grey60", linewidth = 0.3) +
    # Loading arrows: grey
    geom_segment(data = loadings,
                 aes(x = 0, y = 0, xend = PC1, yend = PC2),
                 color = "grey",
                 arrow = arrow(length = unit(0.18, "cm")),
                 linewidth = 0.5) +
    # Variable labels: repel to avoid overlap
    geom_text_repel(data = loadings,
                    aes(x = PC1, y = PC2, label = Variable),
                    color = "black", size = 2,
                    max.overlaps = 30, box.padding = 0.4) +
    # ANOVA p-value annotation
    annotate("label", x = -Inf, y = Inf, label = annot_text,
             hjust = -0.05, vjust = 1.05,
             size = 3, fill = "white", alpha = 0.8) +
    labs(
      title = paste0("RE of ", axis_name),
      x = paste0("PC1 (", var_explained[1], "%)"),
      y = paste0("PC2 (", var_explained[2], "%)")
    ) +
    theme_test(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 10, hjust = 0.5),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
  
  # ---- Return PC1 with unified direction ----
  pc1 <- pca$x[, 1]
  if (cor(pc1, rowMeans(scale(sub_mat))) < 0) pc1 <- -pc1
  
  return(list(plot = p, pc1 = pc1))
}

res_imb <- plot_pca_axis(data, class_list[["Resource imbalance"]],
                         "Resource imbalance")

# ------------------------------------------------------------------------------
# 5. Assemble FIG 2c
# ------------------------------------------------------------------------------
fig2C <- wrap_plots(res_imb$plot) & theme(legend.position = "bottom")

print(fig2C)


# ==============================================================================
#Assemble FIG 2d
# ==============================================================================
library(openxlsx)
library(ggplot2)
library(dplyr)
library(vegan)
library(ggrepel)
library(ggnewscale)
library(patchwork)

# ------------------------------------------------------------------------------
data <- data1
# ==============================================================================
vars_E <- c(
  "Enthalpy[SOM]", "Enthalpy[MAOM]", "Enthalpy[oPOM]",
  "Ea[SOM]", "Ea[oPOM]", "Ea[MAOM]"
)

# [Explanatory driver X1]: carbon availability (C availability)
vars_C <- c(
  "oPOC", "MAOC", "SOCStab-OM./.Lab-OM", "TG-T50[SOM]", "BGB"
)

# [Explanatory driver X2]: resource stoichiometric imbalance (Resource imbalance)
vars_imb <- c(
  "TER", "CN.imbalance"
)

# Dynamic check: keep only variables present in the current dataset
vars_E   <- intersect(vars_E, names(data))
vars_C   <- intersect(vars_C, names(data))
vars_imb <- intersect(vars_imb, names(data))
all_num_vars <- c(vars_E, vars_C, vars_imb)

cat(">>> Response variable E availability (", length(vars_E), "):\n", paste(vars_E, collapse = ", "), "\n")
cat(">>> Driver C availability (", length(vars_C), "):\n", paste(vars_C, collapse = ", "), "\n")
cat(">>> Driver Resource imbalance (", length(vars_imb), "):\n", paste(vars_imb, collapse = ", "), "\n")

# Build working data frame and drop missing values
df <- data.frame(
  ID      = data$ID,
  Nadd    = factor(data$Nadd),
  Warming = factor(data$Warming),
  data[, all_num_vars],
  check.names = FALSE
)
df <- df[complete.cases(df), ]
cat(">>> Final valid sample size n = ", nrow(df), "\n\n")

# ==============================================================================
# 3. Statistical core: RDA redundancy analysis (testing the driver hypothesis)
# ==============================================================================
# Standardized matrices
Y     <- scale(df[, vars_E])
X_C   <- scale(df[, vars_C])
X_imb <- scale(df[, vars_imb])
X_all <- as.data.frame(cbind(X_C, X_imb))

# Build the driver model: E availability ~ C availability + Resource imbalance
rda_model <- rda(Y ~ ., data = X_all)

# Overall explained variance (Adjusted R2)
r2_adj <- RsquareAdj(rda_model)
cat("--------------------------------------------------\n")
cat("RDA overall adjusted R2: ", round(r2_adj$adj.r.squared * 100, 2), "%\n")

# Global permutation test (whether the overall model is significant)
anova_global <- anova.cca(rda_model, permutations = 999)
print(anova_global)

# Marginal effect test (independent significance of each driver)
anova_terms <- anova.cca(rda_model, by = "margin", permutations = 999)
cat("\nIndependent effects and significance of each driver (by margin):\n")
print(anova_terms)
cat("--------------------------------------------------\n\n")

# ==============================================================================
# 4. Variance partitioning (separating the contributions of C and Imbalance)
# ==============================================================================
# Total and individual explained variance
r2_both <- RsquareAdj(rda_model)$adj.r.squared
r2_c    <- RsquareAdj(rda(Y ~ ., data = as.data.frame(X_C)))$adj.r.squared
r2_imb  <- RsquareAdj(rda(Y ~ ., data = as.data.frame(X_imb)))$adj.r.squared

# Pure contributions
pure_C   <- max(0, r2_both - r2_imb)
pure_imb <- max(0, r2_both - r2_c)
shared   <- max(0, r2_both - pure_C - pure_imb)
unexpl   <- max(0, 1 - r2_both)

vp_df <- data.frame(
  Source   = factor(c("C availability", "Resource imbalance", "Shared", "Unexplained"),
                    levels = c("C availability", "Resource imbalance", "Shared", "Unexplained")),
  Variance = c(pure_C, pure_imb, shared, unexpl) * 100
)


# ==============================================================================
# Axis explained variance
eig_rda  <- rda_model$CCA$eig
rda1_exp <- round(eig_rda[1] / sum(eig_rda) * 100, 1)
rda2_exp <- round(eig_rda[2] / sum(eig_rda) * 100, 1)

# 5.1 Site scores and treatment centroids
site_scores <- as.data.frame(scores(rda_model, display = "sites", scaling = 2))
colnames(site_scores) <- c("RDA1", "RDA2")
site_scores <- cbind(df[, c("ID", "Nadd", "Warming")], site_scores)

centroid <- site_scores %>%
  group_by(Warming, Nadd) %>%
  summarise(RDA1_mean = mean(RDA1), RDA2_mean = mean(RDA2), .groups = "drop")

# 5.2 Response variable coordinates (E availability arrows)
resp_scores <- as.data.frame(scores(rda_model, display = "species", scaling = 2))
colnames(resp_scores) <- c("RDA1", "RDA2")
resp_scores$Variable  <- gsub("`", "", rownames(resp_scores)) # remove backticks

# 5.3 Explanatory driver coordinates (C & Imbalance arrows)
expl_scores <- as.data.frame(scores(rda_model, display = "bp", scaling = 2))
colnames(expl_scores) <- c("RDA1", "RDA2")
expl_scores$Variable  <- gsub("`", "", rownames(expl_scores)) # remove backticks

# [Precise classification]
expl_scores$Group <- ifelse(expl_scores$Variable %in% vars_C, "C availability", "Resource imbalance")

# 5.4 Organize driver importance data
anova_terms_df <- as.data.frame(anova_terms) %>%
  filter(!is.na(F)) %>%
  mutate(Variable = gsub("`", "", rownames(.))) %>%
  mutate(Group = ifelse(Variable %in% vars_C, "C availability", "Resource imbalance"))

# ==============================================================================
# 6. Plotting
# ==============================================================================
scale_y_arrow <- 1.6 # arrow scale for the response variable (E)
scale_x_arrow <- 2.2 # arrow scale for the drivers (C & Imbalance)

# ----------------- 6.1 Triplot -----------------
p_rda <- ggplot() +
  geom_point(data = site_scores, aes(x = RDA1, y = RDA2, shape = Nadd, color = Warming),
             size = 3.5, alpha = 0.2) +
  geom_point(data = centroid, aes(x = RDA1_mean, y = RDA2_mean, shape = Nadd, color = Warming),
             size = 6) +
  scale_color_manual(values = c("Ambient" = "#62b1ff", "Warming" = "#ff6e6e"), name = "Warming") +
  scale_shape_manual(values = c("N0" = 16, "N1" = 17), name = "N addition") +
  new_scale_color() +
  geom_segment(data = resp_scores,
               aes(x = 0, y = 0, xend = RDA1 * scale_y_arrow, yend = RDA2 * scale_y_arrow),
               arrow = arrow(length = unit(0.2, "cm")), color = "black", linewidth = 0.6) +
  geom_text_repel(data = resp_scores,
                  aes(x = RDA1 * scale_y_arrow, y = RDA2 * scale_y_arrow, label = Variable),
                  color = "black", size = 3.2, fontface = "italic", box.padding = 0.3) +
  geom_segment(data = expl_scores,
               aes(x = 0, y = 0, xend = RDA1 * scale_x_arrow, yend = RDA2 * scale_x_arrow, color = Group),
               arrow = arrow(length = unit(0.28, "cm")), linewidth = 1.1) +
  geom_text_repel(data = expl_scores,
                  aes(x = RDA1 * scale_x_arrow, y = RDA2 * scale_x_arrow, label = Variable, color = Group),
                  size = 3.8, fontface = "bold", box.padding = 0.4) +
  scale_color_manual(values = c("C availability" = "#cab198", "Resource imbalance" = "#ecaf80"), name = "Drivers") +
  
  geom_hline(yintercept = 0, linetype = "dotted", color = "black") +
  geom_vline(xintercept = 0, linetype = "dotted", color = "black") +
  labs(
    x = paste0("RDA1 (", rda1_exp, "%)"),
    y = paste0("RDA2 (", rda2_exp, "%)"),
    title = paste0("Drivers of E availability (Total Adj. R² = ", round(r2_adj$adj.r.squared * 100, 1),
                   "%, P = ", anova_global$`Pr(>F)`[1], ")")
  ) +
  theme_test() +
  theme(
    plot.title   = element_text(size = 12, face = "bold", hjust = 0.5),
    legend.title = element_text(size = 10, face = "bold"),
    legend.position = "right"
  )

# ----------------- 6.3 Subplot 2: driver importance (ranked by F value) -----------------
p_f_val <- ggplot(anova_terms_df, aes(x = reorder(Variable, F), y = F, fill = Group)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  coord_flip() +
  geom_text(aes(label = paste0("P = ", round(`Pr(>F)`, 3))), hjust = -0.1, size = 3.2) +
  scale_fill_manual(values = c("C availability" = "#cab198", "Resource imbalance" = "#ecaf80")) +
  labs(x = NULL, y = "Driver Strength (Marginal F value)", title = "Importance of Individual Drivers") +
  expand_limits(y = max(anova_terms_df$F) * 1.3) +
  theme_test() +
  theme(
    plot.title = element_text(size = 11, face = "bold", hjust = 0.5),
    axis.text.y = element_text(size = 9)
  )

final_row <- (fig2C | p_rda | p_f_val) + plot_layout(widths = c(1, 1, 1))

print(final_row)

# ============================================================
# 1. Load required packages
# ============================================================
library(openxlsx)
library(dplyr)
library(ggplot2)
library(ppcor)
library(tidyr)
library(patchwork)
library(geomtextpath)

# ============================================================
# 2. Read data
# ============================================================
setwd("D:/R code/N+W")
data <- read.xlsx("NW_DATA.xlsx", sheet = "COR", check.names = FALSE)

# ============================================================
# 3. Define variable classes and response variables
# ============================================================
composite_groups <- list(
  "TG-T50_PC1" = c("TG-T50[SOM]", "TG-T50[oPOM]", "TG-T50[MAOM]"),
  "Stab_PC1"   = c("SOCStab-OM./.Lab-OM", "POCStab-OM./.Lab-OM", "MAOCStab-OM./.Lab-OM"),
  "Stab"       = c("TG-T50[SOM]", "TG-T50[oPOM]", "TG-T50[MAOM]",
                   "SOCStab-OM./.Lab-OM", "POCStab-OM./.Lab-OM", "MAOCStab-OM./.Lab-OM")
)

class_list <- list(
  "C availability"     = c("oPOC", "MAOC", "Stab", "BGB"),
  "Energy"             = c("Enthalpy[SOM]", "Enthalpy[oPOM]", "Enthalpy[MAOM]",
                           "Ea[SOM]", "Ea[oPOM]", "Ea[MAOM]"),
  "Resource imbalance" = c("SOC/TN", "TER", "CN.imbalance")
)

response_vars <- c("CUE", "NUE")

# ============================================================
# 4. Generate composite PC1
# ============================================================
make_composite_pc1 <- function(df, group_vars) {
  fit_data <- df[, group_vars, drop = FALSE]
  fit_data[] <- lapply(fit_data, as.numeric)
  fit_data <- na.omit(fit_data)
  if (nrow(fit_data) < 2 || ncol(fit_data) < 1) return(rep(NA_real_, nrow(df)))
  
  pca_fit <- tryCatch(prcomp(fit_data, scale. = TRUE), error = function(e) NULL)
  if (is.null(pca_fit)) return(rep(NA_real_, nrow(df)))
  if (sum(pca_fit$rotation[, 1]) < 0) pca_fit$rotation[, 1] <- -pca_fit$rotation[, 1]
  
  pred_data <- df[, group_vars, drop = FALSE]
  pred_data[] <- lapply(pred_data, as.numeric)
  predict(pca_fit, newdata = pred_data)[, 1]
}

for (pc_name in names(composite_groups)) {
  gvars <- intersect(composite_groups[[pc_name]], names(data))
  if (length(gvars) == 0) {
    data[[pc_name]] <- NA_real_
  } else if (length(gvars) == 1) {
    data[[pc_name]] <- as.numeric(data[[gvars]])
  } else {
    data[[pc_name]] <- make_composite_pc1(data, gvars)
  }
}

class_list  <- lapply(class_list, function(v) intersect(v, names(data)))
all_vars    <- unlist(class_list, use.names = FALSE)
class_order <- c("C availability", "Energy", "Resource imbalance")

# ============================================================
# 5. Compute tight three-ring correlations: outer ring zero-order,
#    middle/inner rings partial correlations controlling the other two classes
# ============================================================
calc_corr_tight3 <- function(data, resp, vars, class_list) {
  res <- data.frame()
  
  mark_fun <- function(p) {
    ifelse(is.na(p), "",
           ifelse(p < 0.001, "***",
                  ifelse(p < 0.01,  "**",
                         ifelse(p < 0.05,  "*", ""))))
  }
  
  # Precompute PC1 for the three classes
  class_pc1 <- list()
  for (cls in names(class_list)) {
    cv <- intersect(class_list[[cls]], names(data))
    if (length(cv) == 0) {
      class_pc1[[cls]] <- rep(NA_real_, nrow(data))
      next
    }
    fit_mat <- sapply(data[, cv, drop = FALSE], function(z) suppressWarnings(as.numeric(z)))
    if (is.null(dim(fit_mat))) fit_mat <- matrix(fit_mat, ncol = 1)
    ok <- complete.cases(fit_mat)
    if (sum(ok) < 3) {
      class_pc1[[cls]] <- rep(NA_real_, nrow(data))
      next
    }
    pca_fit <- tryCatch(prcomp(fit_mat[ok, , drop = FALSE], scale. = TRUE), error = function(e) NULL)
    if (is.null(pca_fit)) {
      class_pc1[[cls]] <- rep(NA_real_, nrow(data))
    } else {
      if (sum(pca_fit$rotation[, 1]) < 0) pca_fit$rotation[, 1] <- -pca_fit$rotation[, 1]
      scores <- rep(NA_real_, nrow(data))
      scores[ok] <- predict(pca_fit, newdata = fit_mat)[, 1]
      class_pc1[[cls]] <- scores
    }
  }
  class_pc1_df <- as.data.frame(class_pc1, check.names = FALSE)
  
  # Priority order of control classes from outer to inner
  ctrl_priority <- c("Resource imbalance", "C availability", "Energy")
  
  for (v in vars) {
    if (!v %in% names(data)) next
    x <- suppressWarnings(as.numeric(data[[resp]]))
    y <- suppressWarnings(as.numeric(data[[v]]))
    v_class <- names(class_list)[sapply(class_list, function(z) v %in% z)]
    
    # 1. Outer ring: zero-order correlation (Pearson)
    ok_z <- is.finite(x) & is.finite(y)
    r_zero <- NA_real_; p_zero <- NA_real_
    if (sum(ok_z) >= 3) {
      test_z <- tryCatch(cor.test(x[ok_z], y[ok_z], method = "pearson"),
                         error = function(e) list(estimate = NA_real_, p.value = NA_real_))
      r_zero <- unname(test_z$estimate); p_zero <- unname(test_z$p.value)
    }
    
    # 2. Exclude own class; assign the remaining two classes to mid and inner rings
    other_ctrls <- setdiff(ctrl_priority, v_class)
    ctrl_mid <- other_ctrls[1] # control for middle ring
    ctrl_in  <- other_ctrls[2] # control for inner ring
    
    # Helper for partial correlation
    calc_pcor <- function(target_cls) {
      ctrl_df <- class_pc1_df[, target_cls, drop = FALSE]
      ok <- is.finite(x) & is.finite(y) & complete.cases(ctrl_df)
      if (sum(ok) > 2) {
        tt <- tryCatch(pcor.test(x[ok], y[ok], ctrl_df[ok, , drop = FALSE], method = "pearson"),
                       error = function(e) list(estimate = NA_real_, p.value = NA_real_))
        return(list(r = unname(tt$estimate), p = unname(tt$p.value)))
      }
      return(list(r = NA_real_, p = NA_real_))
    }
    
    res_mid <- calc_pcor(ctrl_mid)
    res_in  <- calc_pcor(ctrl_in)
    
    res <- rbind(res, data.frame(
      Response = resp, Category = v_class, Variable = v,
      # outer ring (zero-order)
      R_out = r_zero,       P_out = p_zero,       Mark_out = mark_fun(p_zero),
      # middle ring
      R_mid = res_mid$r,    P_mid = res_mid$p,    Mark_mid = mark_fun(res_mid$p), Ctrl_mid = ctrl_mid,
      # inner ring
      R_in  = res_in$r,     P_in  = res_in$p,     Mark_in  = mark_fun(res_in$p),  Ctrl_in  = ctrl_in,
      stringsAsFactors = FALSE
    ))
  }
  res
}

# Split N0 and N1
if (!"Nadd" %in% names(data)) stop("Column 'Nadd' is missing in data!")
data_N0 <- data[data$Nadd == "N0", ]
data_N1 <- data[data$Nadd == "N1", ]

corr_N0_CUE <- calc_corr_tight3(data_N0, "CUE", all_vars, class_list)
corr_N0_NUE <- calc_corr_tight3(data_N0, "NUE", all_vars, class_list)
corr_N1_CUE <- calc_corr_tight3(data_N1, "CUE", all_vars, class_list)
corr_N1_NUE <- calc_corr_tight3(data_N1, "NUE", all_vars, class_list)

# ============================================================
# 6. Geometry for tight three rings
# ============================================================
# Three consecutive rings with no gaps
r_in_1    <- 1.00;  r_out_1   <- 1.40   # Layer 1 (inner): controls lower-priority class
r_in_2    <- 1.40;  r_out_2   <- 1.80   # Layer 2 (middle): controls higher-priority class
r_in_3    <- 1.80;  r_out_3   <- 2.20   # Layer 3 (outer): zero-order correlation
r_var     <- 2.38                       # radius for variable names
r_ring_in <- 2.58;  r_ring_out <- 2.78  # narrow outer category ring (thickness 0.20)
r_garc    <- 2.68                       # radius for category text

poly <- function(a1, a2, r_in, r_out, n = 60) {
  angles <- seq(a1, a2, length.out = n)
  x_in  <- r_in * cos(angles * pi / 180)
  y_in  <- r_in * sin(angles * pi / 180)
  x_out <- r_out * cos(rev(angles) * pi / 180)
  y_out <- r_out * sin(rev(angles) * pi / 180)
  data.frame(x = c(x_in, x_out), y = c(y_in, y_out))
}

arc_df <- function(a1, a2, r, label, unique_id, n = 60) {
  angles <- seq(a1, a2, length.out = n)
  data.frame(
    x = r * cos(angles * pi / 180),
    y = r * sin(angles * pi / 180),
    id = unique_id,
    label = label
  )
}

rot <- function(angle) {
  angle <- angle %% 360
  ifelse(angle > 90 & angle < 270, angle + 180, angle)
}

# ============================================================
# 7. Build half-circle data (tight three rings, no gaps)
# ============================================================
make_ring_data_half <- function(df_resp, class_list, class_order, start_angle = 0) {
  n_vars_each <- sapply(class_order, function(cls) length(class_list[[cls]]))
  total_vars  <- sum(n_vars_each)
  k_classes   <- length(class_order)
  
  gap <- 12 # large gap between classes
  unit_step <- (180 - k_classes * gap) / total_vars
  
  tile_list <- list()
  num_list  <- list()
  var_list  <- list()
  ring_list <- list()
  garc_list <- list()
  
  current_angle <- start_angle
  side_prefix <- paste0("side_", round(start_angle), "_")
  
  for (i in seq_along(class_order)) {
    cls <- class_order[i]
    vars <- class_list[[cls]]
    n <- length(vars)
    if (n == 0) next
    
    a_start <- current_angle + gap / 2
    a_end   <- a_start + n * unit_step
    current_angle <- a_end + gap / 2
    
    unique_cls_id <- paste0(side_prefix, cls)
    
    for (j in seq_along(vars)) {
      v <- vars[j]
      a1 <- a_start + (j - 1) * unit_step
      a2 <- a_start + j * unit_step
      a_mid <- (a1 + a2) / 2
      row <- df_resp[df_resp$Variable == v, ]
      if (nrow(row) == 0) next
      
      # Tight three-layer structure (every variable has all three rings)
      layers_info <- list(
        list(layer_id = "in",  r_in = r_in_1, r_out = r_out_1, val = row$R_in[1],  p = row$P_in[1],  mark = row$Mark_in[1]),
        list(layer_id = "mid", r_in = r_in_2, r_out = r_out_2, val = row$R_mid[1], p = row$P_mid[1], mark = row$Mark_mid[1]),
        list(layer_id = "out", r_in = r_in_3, r_out = r_out_3, val = row$R_out[1], p = row$P_out[1], mark = row$Mark_out[1])
      )
      
      for (ly in layers_info) {
        is_sig <- !is.na(ly$p) && (ly$p < 0.05)
        
        # Tile
        tile_list[[length(tile_list) + 1]] <- cbind(
          poly(a1, a2, ly$r_in, ly$r_out),
          id = paste0(side_prefix, ly$layer_id, "_", v),
          Correlation = ly$val,
          is_sig = is_sig,
          Layer = ly$layer_id
        )
        
        # Numeric label
        lbl <- if (is.na(ly$val)) "" else paste0(sprintf("%.2f", ly$val), ly$mark)
        num_list[[length(num_list) + 1]] <- data.frame(
          x = ((ly$r_in + ly$r_out) / 2) * cos(a_mid * pi / 180),
          y = ((ly$r_in + ly$r_out) / 2) * sin(a_mid * pi / 180),
          label = lbl,
          Layer = ly$layer_id
        )
      }
      
      # Variable name label
      var_list[[length(var_list) + 1]] <- data.frame(
        x = r_var * cos(a_mid * pi / 180),
        y = r_var * sin(a_mid * pi / 180),
        label = v,
        angle = rot(a_mid)
      )
    }
    
    # Outer category ring:
    # start: center of previous gap (a_start - gap / 2)
    # end: exactly at the last variable of this class (a_end), no overshoot
    a_ring_start <- a_start - gap / 2 + 0.5
    a_ring_end   <- a_end
    
    ring_list[[length(ring_list) + 1]] <- cbind(
      poly(a_ring_start, a_ring_end, r_ring_in, r_ring_out),
      id = unique_cls_id
    )
    garc_list[[length(garc_list) + 1]] <- arc_df(
      a_ring_start + 1.0, a_ring_end - 1.0, r_garc,
      label = cls, unique_id = unique_cls_id
    )
  }
  
  list(
    tile = do.call(rbind, tile_list),
    num  = do.call(rbind, num_list),
    var  = do.call(rbind, var_list),
    ring = do.call(rbind, ring_list),
    garc = do.call(rbind, garc_list)
  )
}

combine_ring <- function(z_top, z_bot) {
  list(
    tile = rbind(z_top$tile, z_bot$tile),
    num  = rbind(z_top$num,  z_bot$num),
    var  = rbind(z_top$var,  z_bot$var),
    ring = rbind(z_top$ring, z_bot$ring),
    garc = rbind(z_top$garc, z_bot$garc)
  )
}

# Combine upper and lower half-circles (upper N0, lower N1)
z_CUE <- combine_ring(
  make_ring_data_half(corr_N0_CUE, class_list, class_order, start_angle = 0),
  make_ring_data_half(corr_N1_CUE, class_list, class_order, start_angle = 180)
)

z_NUE <- combine_ring(
  make_ring_data_half(corr_N0_NUE, class_list, class_order, start_angle = 0),
  make_ring_data_half(corr_N1_NUE, class_list, class_order, start_angle = 180)
)

# ============================================================
# 8. Plot function
# ============================================================
plot_ring_full <- function(z, center_text = "CUE") {
  ggplot() +
    # 1. Tight tile fill layers
    geom_polygon(
      data = z$tile,
      aes(x = x, y = y, group = id, fill = Correlation),
      color = "white", linewidth = 0.25
    ) +
    # 2. Significance (P < 0.05) black bold border
    geom_polygon(
      data = subset(z$tile, is_sig == TRUE),
      aes(x = x, y = y, group = id),
      fill = NA, color = "black", linewidth = 0.5
    ) +
    # 3. Outer category ring background (narrow ring)
    geom_polygon(
      data = z$ring,
      aes(x = x, y = y, group = id),
      fill = "#F5F5F7", color = "grey60", linewidth = 0.35
    ) +
    # 4. Cell values and stars
    geom_text(
      data = z$num,
      aes(x = x, y = y, label = label),
      size = 2.0, color = "black"
    ) +
    # 5. Variable names (upright radial labels)
    geom_text(
      data = z$var,
      aes(x = x, y = y, label = label),
      size = 2.2, color = "black", fontface = "plain"
    ) +
    # 6. Curved category text on outer ring
    geomtextpath::geom_textpath(
      data = z$garc,
      aes(x = x, y = y, label = label, group = id),
      text_only = TRUE, upright = TRUE, size = 2.5, hjust = 0.5,
      color = "black", fontface = "bold"
    ) +
    # 7. Center label and N0/N1
    annotate("text", x = 0, y = 0, label = center_text, size = 5.2, fontface = "bold") +
    annotate("text", x = 0, y = 0.5, label = "N0", size = 3.6, fontface = "bold", color = "grey35") +
    annotate("text", x = 0, y = -0.5, label = "N1", size = 3.6, fontface = "bold", color = "grey35") +
    scale_fill_gradient2(
      low = "#657899", mid = "#F6F2F4", high = "#f0b489",
      midpoint = 0, limits = c(-1, 1),
      name = "Correlation"
    ) +
    coord_fixed() +
    theme_void() +
    theme(
      legend.position = "bottom",
      plot.margin = margin(12, 12, 12, 12)
    )
}

# ============================================================
# 9. Final output and combined plot
# ============================================================
p_CUE <- plot_ring_full(z_CUE, center_text = "CUE")
p_NUE <- plot_ring_full(z_NUE, center_text = "NUE")

p_combined_full <- (p_CUE | p_NUE) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

# Print plot
print(p_combined_full)





# ==============================================================================
# Full script: data preparation -> PC1 -> standardization -> PiecewiseSEM
# ==============================================================================
library(openxlsx)
library(dplyr)
library(piecewiseSEM)

setwd("D:/R code/N+W")
dat <- read.xlsx("NW_DATA.xlsx", sheet = "COR", check.names = FALSE)

# ==============================================================================
# 1. Dummy-variable coding
# ==============================================================================
stopifnot(all(unique(na.omit(dat$Nadd))    %in% c("N0", "N1")))
stopifnot(all(unique(na.omit(dat$Warming)) %in% c("Ambient", "Warming")))

dat$Nadd_num    <- as.numeric(dat$Nadd    == "N1")
dat$Warming_num <- as.numeric(dat$Warming == "Warming")

# ==============================================================================
# 2. Reverse coding (aligned with ecosystem function direction)
# ==============================================================================
dat$"TG-T50[SOM]_rev"          <- -1 * dat$"TG-T50[SOM]"
dat$"SOCStab-OM./.Lab-OM_rev"  <- -1 * dat$"SOCStab-OM./.Lab-OM"
dat$"MAOCStab-OM./.Lab-OM_rev" <- -1 * dat$"MAOCStab-OM./.Lab-OM"
dat$SOC_TN_rev                 <- -1 * dat$"SOC/TN"
dat$Ea_SOM_rev                 <- -1 * dat$"Ea[SOM]"
dat$Ea_oPOM_rev                <- -1 * dat$"Ea[oPOM]"
dat$Ea_MAOM_rev                <- -1 * dat$"Ea[MAOM]"
dat$TER_rev                    <- -1 * dat$"TER"
dat$"MAOC/POC_rev"             <- -1 * dat$"MAOC/POC"
dat$"DOC/DON_rev"              <- -1 * dat$"DOC/DON"
dat$"CN.imbalance_rev"         <- -1 * dat$"CN.imbalance"

# ==============================================================================
# 3. Stab: PC1 of the six stability variables (computed once)
# ==============================================================================
stab_vars <- c("TG-T50[SOM]", "TG-T50[oPOM]", "TG-T50[MAOM]",
               "SOCStab-OM./.Lab-OM", "POCStab-OM./.Lab-OM", "MAOCStab-OM./.Lab-OM")

missing_stab <- setdiff(stab_vars, names(dat))
if (length(missing_stab) > 0) {
  stop("The following Stab variables are not in dat: ", paste(missing_stab, collapse = ", "))
}

stab_mat <- dat[, stab_vars, drop = FALSE]
stab_mat[] <- lapply(stab_mat, as.numeric)
stab_pca <- prcomp(stab_mat, scale. = TRUE)

stab_pc1 <- stab_pca$x[, 1]
# Standardize direction: positively correlated with the first variable (TG-T50[SOM])
if (cor(stab_pc1, stab_mat[[1]]) < 0) stab_pc1 <- -stab_pc1
dat$Stab <- stab_pc1

stopifnot(length(dat$Stab) == nrow(dat), is.numeric(dat$Stab))
cat("Stab PC1 variance explained: ",
    round(summary(stab_pca)$importance[2, 1] * 100, 1), "%\n")

# ==============================================================================
# 4. get_pc1() and PC1 for the three major classes
# ==============================================================================
get_pc1 <- function(df, vars) {
  sub_mat <- na.omit(df[, vars, drop = FALSE])
  sub_mat[] <- lapply(sub_mat, as.numeric)
  fit <- prcomp(sub_mat, scale. = TRUE)
  
  # Standardize direction: positively correlated with the first variable
  if (cor(fit$x[, 1], sub_mat[[1]]) < 0) {
    fit$rotation[, 1] <- -fit$rotation[, 1]
  }
  
  pred <- df[, vars, drop = FALSE]
  pred[] <- lapply(pred, as.numeric)
  predict(fit, newdata = pred)[, 1]
}

# class_list defined once, column names matching actual dat columns
class_list <- list(
  "C_availability" = c("TG-T50[SOM]_rev", "SOCStab-OM./.Lab-OM_rev", "BGB"),
  "Energy"         = c("Enthalpy[oPOM]", "Ea_SOM_rev"),
  "Stoichiometry"  = c("TER", "SOC_TN_rev")   # note: TER_rev, SOC_TN_rev
)

# Defensive: keep only columns present in dat, preserving original order
class_list <- lapply(class_list, function(v) v[v %in% names(dat)])
print(class_list)

# Generate PC1 and write back to dat
for (cls in names(class_list)) {
  if (length(class_list[[cls]]) < 2) {
    warning(cls, " has only 1 variable; PC1 not applicable, skipped")
    next
  }
  dat[[cls]] <- get_pc1(dat, class_list[[cls]])
}

# Check
stopifnot(all(c("C_availability", "Energy", "Stoichiometry") %in% names(dat)))

# ==============================================================================
# 5. Standardization (Z-score for continuous variables; 0/1 treatment variables not standardized)
# ==============================================================================
vars_to_scale <- c("C_availability", "Energy", "Stoichiometry", "Growth.C", "CUE")
dat[vars_to_scale] <- lapply(dat[vars_to_scale], function(x) as.vector(scale(as.numeric(x))))

# ==============================================================================
# 6. Modeling data
# ==============================================================================
model_ready_CUE <- na.omit(dat[, c("Nadd_num", "Warming_num", vars_to_scale)])
cat("Modeling sample size:", nrow(model_ready_CUE), "\n")

# ==============================================================================
# 7. PiecewiseSEM model
# ==============================================================================
sem_model_CUE <- psem(
  lm(C_availability ~ Nadd_num + Warming_num, data = model_ready_CUE),
  lm(Stoichiometry  ~  Nadd_num:Warming_num + Warming_num, data = model_ready_CUE),
  lm(Energy ~   Stoichiometry + C_availability, data = model_ready_CUE),
  lm(Growth.C ~ Nadd_num + Stoichiometry + Energy,
     data = model_ready_CUE),
  lm(CUE ~ Growth.C  + Nadd_num * Warming_num, data = model_ready_CUE)
)

AIC(sem_model_CUE)

# ==============================================================================
# 8. Diagnostics and results
# ==============================================================================
sem_fit_CUE <- summary(sem_model_CUE, standardize = "range")

cat("================ Goodness-of-fit test ================\n")
print(sem_fit_CUE$Cstat)

cat("\n================ Missing path test (d-sep) ================\n")
print(dSep(sem_model_CUE))

cat("\n================ Standardized path coefficients ================\n")
print(sem_fit_CUE$coefficients)



library(dplyr)
library(ggplot2)
library(grid)

# ---------- 1. Extract paths and clean column names ----------
coef_raw <- as.data.frame(sem_fit_CUE$coefficients)

# Replace empty/NA column names with safe names
bad_names <- is.na(names(coef_raw)) | names(coef_raw) == ""
names(coef_raw)[bad_names] <- paste0("V", which(bad_names))

# Confirm key columns exist (Response / Predictor / Estimate / P.Value in your output)
stopifnot(all(c("Response", "Predictor", "Estimate", "P.Value") %in% names(coef_raw)))

path_df <- coef_raw %>%
  subset(!is.na(Predictor) & Predictor != "(Intercept)") %>%
  transmute(
    from  = Predictor,
    to    = Response,
    beta  = Std.Estimate,
    p_val = P.Value
  ) %>%
  # Recode interaction colon name -> node name
  mutate(from = dplyr::recode(from, "Nadd_num:Warming_num" = "Nadd_Warming"))

# Significance, line type, color, label
path_df <- path_df %>%
  mutate(
    sig = ifelse(!is.na(p_val) & p_val < 0.05, TRUE, FALSE),
    stars = case_when(
      is.na(p_val)  ~ "",
      p_val < 0.001 ~ "***",
      p_val < 0.01  ~ "**",
      p_val < 0.05  ~ "*",
      # p_val < 0.1   ~ "†",
      TRUE          ~ ""
    ),
    line_type  = ifelse(sig, "solid", "dashed"),
    line_color = case_when(
      !sig     ~ "grey75",
      beta > 0 ~ "#D73027",
      beta < 0 ~ "#2B83BA"
    ),
    label = paste0(sprintf("%.2f", beta), stars)
  )

print(path_df[, c("from", "to", "beta", "p_val", "stars")])

# ---------- 2. Node coordinates ----------
node_coords <- data.frame(
  name = c("Nadd_num", "Warming_num", "Nadd_Warming",
           "C_availability", "Energy", "Stoichiometry",
           "Growth.C", "CUE"),
  label_name = c("N addition", "Warming", "Nadd × Warming",
                 "C availability", "Energy", "Stoichiometry",
                 "Growth", "CUE"),
  x = c( 1.0,  1.0,  1.0,    2.8,  2.8,  2.8,      4.8,    6.8 ),
  y = c( 3.2,  1.2,  5.0,    5.2,  3.0,  1.0,      2.2,    3.0 ),
  stringsAsFactors = FALSE
)

# ---- R2:
r2_raw <- as.data.frame(sem_fit_CUE$R2)
# Find Response column and R.squared column (compatible with different versions)
resp_col <- intersect(c("Response", "response"), names(r2_raw))[1]
r2_col   <- grep("R\\.?squared|R2", names(r2_raw), value = TRUE)[1]
if (is.na(resp_col) || is.na(r2_col)) {
  stop("Cannot find Response or R.squared column; please check names(sem_fit_CUE$R2)")
}
r2_raw$R.squared <- as.numeric(as.character(r2_raw[[r2_col]]))
r2_vec <- setNames(r2_raw$R.squared, r2_raw[[resp_col]])

node_coords$r2 <- as.numeric(r2_vec[node_coords$name])
node_coords$label <- ifelse(
  is.na(node_coords$r2) | node_coords$r2 == 0,
  node_coords$label_name,
  paste0(node_coords$label_name, "\n(R²=", sprintf("%.2f", node_coords$r2), ")")
)


print(node_coords[, c("name", "r2", "label")])
# ---------- 3.
edges <- path_df %>%
  filter(from %in% node_coords$name & to %in% node_coords$name) %>%
  left_join(node_coords %>% dplyr::select(name, x_start = x, y_start = y),
            by = c("from" = "name")) %>%
  left_join(node_coords %>% dplyr::select(name, x_end = x, y_end = y),
            by = c("to" = "name")) %>%
  mutate(
    dx = x_end - x_start,
    dy = y_end - y_start,
    dist = sqrt(dx^2 + dy^2),
    x_from = x_start + 0.38 * (dx / dist),
    y_from = y_start + 0.26 * (dy / dist),
    x_to   = x_end - 0.38 * (dx / dist),
    y_to   = y_end - 0.26 * (dy / dist),
    x_mid = (x_from + x_to) / 2,
    y_mid = (y_from + y_to) / 2
  )

# Fisher's C text
cstat <- sem_fit_CUE$Cstat
fisher_txt <- sprintf(
  "Fisher's C = %.2f, df = %d, P = %.3f",
  cstat$Fisher.C[1], cstat$df[1], cstat$P.Value[1]
)

# ---------- 4. Fisher's C
cstat <- as.data.frame(sem_fit_CUE$Cstat)
fisher_txt <- sprintf(
  "Fisher's C = %.2f, df = %.0f, P = %.3f",
  cstat$Fisher.C[1], cstat$df[1], cstat$P.Value[1]
)

# ---------- 5. fig ----------
p_sem <- ggplot() +
  # Path arrows
  geom_segment(
    data = edges,
    aes(x = x_from, y = y_from, xend = x_to, yend = y_to,
        linetype = line_type, color = line_color, linewidth = abs(beta)),
    arrow = arrow(length = unit(0.22, "cm"), type = "closed")
  ) +
  # Path coefficient labels
  geom_label(
    data = edges,
    aes(x = x_mid, y = y_mid, label = label, color = line_color),
    size = 3.3, fontface = "bold", fill = "white",
    linewidth = 0, label.padding = unit(0.12, "lines")
  ) +
  # Node labels
  geom_label(
    data = node_coords,
    aes(x = x, y = y, label = label),
    size = 4, fontface = "bold", color = "black", fill = "#F8F9FA",
    label.padding = unit(0.45, "lines"), linewidth = 0.6
  ) +
  scale_linewidth_continuous(range = c(0.7, 2.3), guide = "none") +
  scale_linetype_identity() +
  scale_color_identity() +
  scale_x_continuous(limits = c(0.4, 7.6)) +
  scale_y_continuous(limits = c(0.4, 5.8)) +
  labs(
    title = "Structural Equation Model (piecewiseSEM)",
    subtitle = paste0(
      "Numbers are standardized path coefficients. ",
      "Solid Red: Sig. Positive, Solid Blue: Sig. Negative, ",
      "Dashed Grey: Non-sig (* P < 0.05, ** P < 0.01, *** P < 0.001)\n",
      fisher_txt
    )
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 15),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40",
                                 margin = margin(b = 15)),
    plot.margin = margin(15, 15, 15, 15)
  )

print(p_sem)

# 0. NUE
# ==============================================================================
library(openxlsx)
library(dplyr)
library(piecewiseSEM)
# ==============================================================================
# 1. 读取
# ==============================================================================
setwd("D:/R code/N+W")
dat <- read.xlsx("NW_DATA.xlsx", sheet = "COR", check.names = FALSE)
# ==============================================================================
stopifnot(all(unique(na.omit(dat$Nadd))    %in% c("N0", "N1")))
stopifnot(all(unique(na.omit(dat$Warming)) %in% c("Ambient", "Warming")))

dat$Nadd_num    <- as.numeric(dat$Nadd    == "N1")
dat$Warming_num <- as.numeric(dat$Warming == "Warming")

# ==============================================================================
# 3. 反向编码（确保与生态功能同向）
# ==============================================================================
dat$"TG-T50[SOM]_rev"         <- -1 * dat$"TG-T50[SOM]"
dat$"SOCStab-OM./.Lab-OM_rev" <- -1 * dat$"SOCStab-OM./.Lab-OM"
dat$"MAOCStab-OM./.Lab-OM_rev" <- -1 * dat$"MAOCStab-OM./.Lab-OM"
dat$SOC_TN_rev                <- -1 * dat$"SOC/TN"
dat$DOC_DON_rev                <- -1 * dat$"DOC/DON"
dat$Ea_SOM_rev                <- -1 * dat$"Ea[SOM]"
dat$Ea_oPOM_rev               <- -1 * dat$"Ea[oPOM]"
dat$Ea_MAOM_rev               <- -1 * dat$"Ea[MAOM]"
dat$TER_rev                <- -1 * dat$"TER"
dat$"MAOC/POC_rev"                  <- -1 * dat$"MAOC/POC"
dat$"MAOC_rev"                  <- -1 * dat$"MAOC"
# ==============================================================================
# 4. 统一方向 PC1 提取
# ==============================================================================
get_pc1 <- function(df, vars) {
  sub_mat <- na.omit(df[, vars, drop = FALSE])
  sub_mat[] <- lapply(sub_mat, as.numeric)
  fit <- prcomp(sub_mat, scale. = TRUE)
  
  # 统一方向：让 PC1 与第一个指标正相关
  if (cor(predict(fit, newdata = sub_mat)[, 1], sub_mat[[1]]) < 0) {
    fit$rotation[, 1] <- -fit$rotation[, 1]
  }
  
  pred <- df[, vars, drop = FALSE]
  pred[] <- lapply(pred, as.numeric)
  predict(fit, newdata = pred)[, 1]
}
class_list <- list(
  "C_availability"   = c("MAOC", "BGB"),
  "Energy"    = c( "Enthalpy[MAOM]", "Enthalpy[SOM]"),
  "Stoichiometry" = c( "CN.imbalance","SOC/TN ")
)

class_list <- lapply(class_list, function(v) intersect(v, names(dat)))

for (cls in names(class_list)) {
  dat[[cls]] <- get_pc1(dat, class_list[[cls]])
}

# ==============================================================================
# ==============================================================================
vars_to_scale <- c("C_availability", "Energy", "Stoichiometry", "GNR", "NUE")
dat[vars_to_scale] <- lapply(dat[vars_to_scale], function(x) as.vector(scale(as.numeric(x))))

# ==============================================================================
# 6. 建模数据
# ==============================================================================
model_ready_NUE <- na.omit(dat[, c("Nadd_num", "Warming_num", vars_to_scale)])

cat("NUMBERS:", nrow(model_ready_NUE), "\n")
# ==============================================================================
# 6.  PiecewiseSEM 
# ==============================================================================

sem_model_NUE <- psem(
  lm(C_availability ~   Nadd_num+Warming_num, data = model_ready_NUE),
  lm(Stoichiometry  ~  C_availability+Nadd_num:Warming_num, data = model_ready_NUE),
  lm(Energy ~  Warming_num  +Nadd_num +Stoichiometry, data = model_ready_NUE),
  lm(GNR ~ Warming_num +  Nadd_num + Stoichiometry  , data = model_ready_NUE),
  lm(NUE ~  Warming_num +Energy +GNR, data = model_ready_NUE)
)
AIC(sem_model_NUE)
# ==============================================================================

# ==============================================================================
sem_fit_NUE <- summary(sem_model_NUE)

cat("================  ================\n")
print(sem_fit_NUE$Cstat)


cat("\n================ (d-sep) ================\n")
dSep(sem_model_NUE)

cat("\n================ 标准化路径系数 ================\n")
print(sem_fit_NUE$coefficients)
sem_fit_NUE <- summary(sem_model_NUE, standardize = "range")
# ==============================================================================

# ==============================================================================

# ==============================================================================

# ==============================================================================

library(dplyr)
library(ggplot2)
library(grid)

# ---------- 1.  ----------
sem_fit_NUE  <- summary(sem_model_NUE, standardize = "range")
coef_raw <- as.data.frame(sem_fit_NUE$coefficients)

bad_names <- is.na(names(coef_raw)) | names(coef_raw) == ""
names(coef_raw)[bad_names] <- paste0("V", which(bad_names))

stopifnot(all(c("Response", "Predictor", "Std.Estimate", "P.Value") %in% names(coef_raw)))

path_df <- coef_raw %>%
  subset(!is.na(Predictor) & Predictor != "(Intercept)") %>%
  transmute(
    from  = Predictor,
    to    = Response,
    beta  = Std.Estimate,
    p_val = P.Value
  ) %>%
  mutate(from = dplyr::recode(from, "Nadd_num:Warming_num" = "Nadd_Warming"))

path_df <- path_df %>%
  mutate(
    sig = ifelse(!is.na(p_val) & p_val < 0.05, TRUE, FALSE),
    stars = case_when(
      is.na(p_val)  ~ "",
      p_val < 0.001 ~ "***",
      p_val < 0.01  ~ "**",
      p_val < 0.05  ~ "*",
      TRUE          ~ ""
    ),
    line_type  = ifelse(sig, "solid", "dashed"),
    line_color = case_when(
      !sig     ~ "grey75",
      beta > 0 ~ "#D73027",
      beta < 0 ~ "#2B83BA"
    ),
    label = paste0(sprintf("%.2f", beta), stars)
  )

print(path_df[, c("from", "to", "beta", "p_val", "stars")])

# ---------- 2. 节点坐标（NUE 的节点）----------
node_coords <- data.frame(
  name = c("Nadd_num", "Warming_num", "Nadd_Warming",
           "C_availability",  "Stoichiometry","Energy",
           "GNR", "NUE"),
  label_name = c("N addition", "Warming", "Nadd × Warming",
                 "C availability",  "Stoichiometry","Energy",
                 "GNR", "NUE"),
  x = c( 1.0,  1.0,  1.0,    3.2,  3.2,  3.2,      5.4,    7.4 ),
  y = c( 2.0,  1.0,  5.2,    5.2,  3.2,  1.2,      3.5,    3.2 ),
  stringsAsFactors = FALSE
)

# ---- R2：先转数值，再按 Response 匹配 ----
r2_raw <- as.data.frame(sem_fit_NUE$R2)
resp_col <- intersect(c("Response", "response"), names(r2_raw))[1]
r2_col   <- grep("R\\.?squared|R2", names(r2_raw), value = TRUE)[1]
if (is.na(resp_col) || is.na(r2_col)) {
  stop("unfinding Response or R.squared , names(sem_fit_NUE$R2) ")
}
r2_raw$R.squared <- as.numeric(as.character(r2_raw[[r2_col]]))
r2_vec <- setNames(r2_raw$R.squared, r2_raw[[resp_col]])

node_coords$r2 <- as.numeric(r2_vec[node_coords$name])

node_coords$label <- ifelse(
  is.na(node_coords$r2) | node_coords$r2 == 0,
  node_coords$label_name,
  paste0(node_coords$label_name, "\n(R²=", sprintf("%.2f", node_coords$r2), ")")
)

print(node_coords[, c("name", "r2", "label")])

# ---------- 3. ----------
edges <- path_df %>%
  filter(from %in% node_coords$name & to %in% node_coords$name) %>%
  left_join(node_coords %>% dplyr::select(name, x_start = x, y_start = y),
            by = c("from" = "name")) %>%
  left_join(node_coords %>% dplyr::select(name, x_end = x, y_end = y),
            by = c("to" = "name")) %>%
  mutate(
    dx = x_end - x_start,
    dy = y_end - y_start,
    dist = sqrt(dx^2 + dy^2),
    x_from = x_start + 0.38 * (dx / dist),
    y_from = y_start + 0.26 * (dy / dist),
    x_to   = x_end - 0.38 * (dx / dist),
    y_to   = y_end - 0.26 * (dy / dist),
    x_mid = (x_from + x_to) / 2,
    y_mid = (y_from + y_to) / 2
  )

# ---------- 4. Fisher's C ----------
cstat <- as.data.frame(sem_fit_NUE$Cstat)
fisher_txt <- sprintf(
  "Fisher's C = %.2f, df = %.0f, P = %.3f",
  cstat$Fisher.C[1], cstat$df[1], cstat$P.Value[1]
)

# ---------- 5.----------
p_sem <- ggplot() +
  geom_segment(
    data = edges,
    aes(x = x_from, y = y_from, xend = x_to, yend = y_to,
        linetype = line_type, color = line_color, linewidth = abs(beta)),
    arrow = arrow(length = unit(0.22, "cm"), type = "closed")
  ) +
  geom_label(
    data = edges,
    aes(x = x_mid, y = y_mid, label = label, color = line_color),
    size = 3.3, fontface = "bold", fill = "white",
    linewidth = 0, label.padding = unit(0.12, "lines")
  ) +
  geom_label(
    data = node_coords,
    aes(x = x, y = y, label = label),
    size = 4, fontface = "bold", color = "black", fill = "#F8F9FA",
    label.padding = unit(0.45, "lines"), linewidth = 0.6
  ) +
  scale_linewidth_continuous(range = c(0.7, 2.3), guide = "none") +
  scale_linetype_identity() +
  scale_color_identity() +
  scale_x_continuous(limits = c(0.4, 7.6)) +
  scale_y_continuous(limits = c(0.4, 5.8)) +
  labs(
    title = "Structural Equation Model for Microbial NUE Regulation",
    subtitle = paste0(
      "Standardized path coefficients; ",
      "Solid Red: Sig. Positive, Solid Blue: Sig. Negative, ",
      "Dashed Grey: Non-sig (* P < 0.05, ** P < 0.01, *** P < 0.001)\n",
      fisher_txt
    )
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 15),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40",
                                 margin = margin(b = 15)),
    plot.margin = margin(15, 15, 15, 15)
  )

print(p_sem)


################################################################## FIG4
library(openxlsx)
library(dplyr)
library(tidyr)
library(ggplot2)
library(tibble)
library(openxlsx)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library("pls")
select <- dplyr::select
filter <- dplyr::filter

setwd("D:/R code/N+W")
data <- read.xlsx("NW_DATA.xlsx", sheet = "Metabolism")
group_info <- read.xlsx("NW_DATA.xlsx", sheet = "groupMetabolism")
stopifnot(identical(names(group_info), c("varname", "type")), nrow(group_info) == 27)
resp_vars <- names(data)[5:30]
stopifnot(all(sapply(data[, resp_vars], is.numeric)))

data_log <- data %>%
  mutate(across(all_of(resp_vars), ~ log2(.x)))

calc_sample_diff <- function(df, n_level, vars) {
  amb <- df %>% filter(Nadd == n_level, Warming == "Ambient") %>% select(all_of(vars))
  wrm <- df %>% filter(Nadd == n_level, Warming == "Warming") %>% select(all_of(vars))
  n_pair <- min(nrow(amb), nrow(wrm))
  if (n_pair < 1) return(tibble())
  map_dfr(1:n_pair, function(i) {
    map_dfr(vars, function(v) {
      tibble(
        Sample        = paste0(n_level, "_pair", i),
        Biomarker     = v,
        Ambient_Value = amb[[v]][i],
        Warming_Value = wrm[[v]][i],
        diff          = wrm[[v]][i] - amb[[v]][i],
        Group         = n_level
      )
    })
  })
}

all_sample_effects <- bind_rows(
  calc_sample_diff(data_log, "N0", resp_vars),
  calc_sample_diff(data_log, "N1", resp_vars)
)

biomarker_stats <- all_sample_effects %>%
  group_by(Group, Biomarker) %>%
  summarise(
    n        = n(),
    meanDiff = mean(diff, na.rm = TRUE),
    sd_Diff  = sd(diff, na.rm = TRUE),
    se_Diff  = sd_Diff / sqrt(n),
    .groups  = "drop"
  )

significance_tests <- all_sample_effects %>%
  group_by(Group, Biomarker) %>%
  summarise(
    p_value = t.test(diff, mu = 0)$p.value,
    .groups = "drop"
  ) %>%
  mutate(significance = case_when(
    p_value < 0.001 ~ "***",
    p_value < 0.01  ~ "**",
    p_value < 0.05  ~ "*",
    TRUE            ~ ""
  ))

final_results <- biomarker_stats %>%
  left_join(significance_tests, by = c("Group", "Biomarker"))

valid_order <- resp_vars[resp_vars %in% unique(final_results$Biomarker)]
final_results$Biomarker <- factor(final_results$Biomarker, levels = rev(valid_order))

p_heatmap <- ggplot(final_results, aes(x = Group, y = Biomarker, fill = meanDiff)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_gradient2(
    low = "#62b1ff", mid = "white", high = "#ff6e6e", midpoint = 0,
    name = "Effect (log2FC)"
  ) +
  geom_text(aes(label = significance), color = "black", size = 5, na.rm = TRUE) +
  labs(x = "Group", y = "Biomarker", title = "Warming Effect Heatmap") +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    axis.text.y = element_text(size = 9),
    panel.grid = element_blank(),
    legend.position = "right"
  )

print(p_heatmap)





# -------------------- ------------------ FIG4b
library(pls)
library(ggplot2)
library(dplyr)
library(tidyr)
library(openxlsx)
library(tidytext)
library(patchwork)

setwd("D:/R code/N+W")
data       <- read.xlsx("NW_DATA.xlsx", sheet = "Metabolism")
group_info <- read.xlsx("NW_DATA.xlsx", sheet = "groupMetabolism")

group_col     <- "Nadd"
response_vars <- c("Growth.C", "GNR")

clean_data <- data[, setdiff(5:ncol(data), match(response_vars, names(data))), drop = FALSE]

groups <- data[[group_col]]

# --------------------
group_info <- group_info %>%
  mutate(varname_std = gsub("[ `.]", "", varname))

run_pls_vip <- function(response_var, data, clean_data, groups, group_info,
                        fixed_ncomp = TRUE, ncomp_fixed = 2) {
  
  cue_val <- data[[response_var]]
  if (is.character(cue_val) || is.factor(cue_val)) {
    cue_val <- ifelse(cue_val == "Warming", 1, 0)
  }
  data_all <- cbind(Group = groups, cue = cue_val, clean_data)
  
  group_levels <- unique(groups)
  cat("\n########## treatment: ", response_var, "##########\n")
  cat("group: ", paste(group_levels, collapse = ", "), "\n")
  
  vip_list <- list()
  for (g in group_levels) {
    data_sub <- data_all %>% filter(Group == g) %>% dplyr::select(-Group)
    if (nrow(data_sub) < 3) { warning(paste("group", g, "n<3, skipped")); next }
    
    if (fixed_ncomp) {
      ncomp_use <- min(ncomp_fixed, nrow(data_sub) - 1, ncol(data_sub) - 1)
      if (ncomp_use < 1) ncomp_use <- 1
    } else {
      n_max <- min(10, nrow(data_sub) - 1, ncol(data_sub) - 1)
      if (n_max < 1) next
      set.seed(123)
      pls_cv <- plsr(cue ~ ., data = data_sub, ncomp = n_max, validation = "CV", scale = TRUE)
      rmsep_comp <- sqrt(pls_cv$validation$PRESS / nrow(data_sub))
      ncomp_use <- which.min(rmsep_comp)
    }
    
    set.seed(123)
    pls_fit <- plsr(cue ~ ., data = data_sub, ncomp = ncomp_use, scale = TRUE)
    
    calc_vip <- function(m) {
      W  <- m$loading.weights
      SS <- drop(m$Yloadings)^2 * colSums(m$scores^2)
      sqrt(nrow(W) * apply(SS * t(W^2), 2, sum) / sum(SS))
    }
    vips <- calc_vip(pls_fit)
    coef_vec <- as.numeric(coef(pls_fit, intercept = FALSE))
    
    vip_list[[g]] <- data.frame(
      Variable    = names(vips),
      VIP         = as.numeric(vips),
      Coefficient = coef_vec,
      Direction   = ifelse(coef_vec > 0, "Positive", "Negative"),
      Group       = g,
      Response    = response_var
    )
  }
  
  if (length(vip_list) == 0) stop("Unsuccessful: ", response_var)
  vip_all <- bind_rows(vip_list)
  
  # Merge type information
  vip_all <- vip_all %>%
    mutate(Variable_std = gsub("[ `.]", "", Variable)) %>%
    left_join(group_info %>% dplyr::select(varname_std, type),
              by = c("Variable_std" = "varname_std")) %>%
    dplyr::select(-Variable_std)
  
  miss <- vip_all %>% filter(is.na(type)) %>% pull(Variable) %>% unique()
  if (length(miss) > 0) warning("Not found: ", paste(miss, collapse = ", "))
  
  # Save
  write.csv(vip_all, paste0("PLS_VIP_Coefficients_All_", response_var, ".csv"), row.names = FALSE)
  
  # Plot data
  vip_ordered <- vip_all %>% filter(VIP >= 1)
  if (nrow(vip_ordered) == 0) stop("VIP>=1: ", response_var)
  
  vip_ordered <- vip_ordered %>%
    group_by(Group) %>%
    mutate(
      pos_rank = ifelse(Direction == "Positive", rank(-VIP, ties.method = "first"), NA),
      neg_rank = ifelse(Direction == "Negative", rank(VIP,  ties.method = "first"), NA),
      max_pos  = max(pos_rank, na.rm = TRUE),
      order_val = ifelse(Direction == "Positive", pos_rank, max_pos + neg_rank),
      y_value  = ifelse(Direction == "Positive", VIP, -VIP)
    ) %>%
    ungroup() %>%
    mutate(Variable = reorder_within(Variable, order_val, Group))
  
  type_colors <- c("Biosynthesis" = "#ea8379", "Energy" = "#8bd7bf", "Acquisition" = "#7DAEE0")
  ut <- unique(vip_ordered$type)
  if (any(!ut %in% names(type_colors))) {
    mt <- setdiff(ut, names(type_colors))
    extra <- scales::hue_pal()(length(mt)); names(extra) <- mt
    type_colors <- c(type_colors, extra)
  }
  
  p <- ggplot(vip_ordered, aes(x = Variable, y = y_value, fill = type)) +
    geom_col(width = 0.7) +
    facet_wrap(~Group, scales = "free_x", ncol = 2) +
    scale_x_reordered() +
    geom_hline(yintercept = 0,  linetype = "solid",  color = "black", linewidth = 0.5) +
    geom_hline(yintercept = c(1, -1), linetype = "dashed", color = "red", linewidth = 0.4) +
    scale_fill_manual(values = type_colors, name = "Variable Type") +
    labs(x = " ", y = "VIP Value",
         title = paste0("VIP for ", response_var, " (colored by type, faceted by N addition)")) +
    theme_test() +
    theme(plot.title = element_text(hjust = 0.5, size = 14),
          axis.text.x = element_text(angle = 15, hjust = 1, size = 8),
          axis.text.y = element_text(size = 8),
          legend.position = "right")
  
  list(vip = vip_all, plot = p)
}

# -------------------- 5
res_list <- lapply(response_vars, function(v) {
  run_pls_vip(v, data, clean_data, groups, group_info, fixed_ncomp, ncomp_fixed)
})
names(res_list) <- response_vars

# -------------------- 6. Output and combined plot --------------------
p1 <- res_list[["Growth.C"]]$plot
p2 <- res_list[["GNR"]]$plot

print(p1); print(p2)
wrap_plots(p1, p2, ncol = 1)
###############################################
# ============================================================ FIG4c
setwd("D:/R code/N+W")
data1 <- read.xlsx("NW_DATA.xlsx", sheet = "COR", check.names = FALSE)
data <- data1 %>% dplyr::select(1:4, "Energy.production", "Biosynthesis", "Biosynthesis/Energy")
mydata1 <- melt(
  data,
  id.vars = c("ID", "group", "Nadd", "Warming"),
  variable.name = "variable",
  value.name = "value"
)
format_p_value <- function(p) {
  ifelse(p < 0.001,
         "p<0.001",
         sprintf("p=%.3f", p))
}

p <- ggplot(data = mydata1, aes(x = Nadd, y = value, fill = Warming)) +
  geom_bar(
    stat = "summary",
    fun = "mean",
    position = position_dodge(width = 0.8),
    width = 0.7,
    alpha = 0.7
  ) +
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    color = "black",
    width = 0.2,
    size = 0.5,
    position = position_dodge(width = 0.8)
  ) +
  stat_compare_means(
    aes(label = ifelse(after_stat(p) < 0.001, "p<0.001",
                       sprintf("p=%.3f", after_stat(p)))),
    method = "t.test",
    hide.ns = TRUE,
    label.x = 1.5,
    label.y = Inf,
    size = 4,
    vjust = 1.5
  ) +
  facet_wrap(~variable, ncol = 4, scales = "free_y") +
  facetted_pos_scales(
    y = list(
      variable == "Energy.production" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.96, 0.005)),
        # limits = c(1.38, 1.5)
      ),
      variable == "Biosynthesis" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.95, 0.005)),
        # limits = c(1.38, 1.5)
      ),
      variable == "Biosynthesis/Energy" ~ scale_y_continuous(
        expand = expansion(mult = c(-0.97, 0.002)),
        # limits = c(1.38, 1.5)
      )
    )
  ) +
  scale_fill_manual(
    values = c("#62b1ff", "#ff6e6e"),
    name = " ",
    labels = c("Ambient", "Warming")
  ) +
  theme_test() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 24),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12, color = "black"),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.1, "cm"),
    legend.position = "none",
    legend.title = element_text(face = "bold", size = 12),
    legend.text = element_text(size = 11),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  )

p