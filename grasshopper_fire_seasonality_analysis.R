# Set Seed ----------------------------------------------------------------

set.seed(123)

# Load Libraries ----------------------------------------------------------

library(tidyr)
library(dplyr)
library(emmeans)
library(ggplot2)
library(multcomp)
library(vegan)
library(ggrepel)
library(patchwork)

# Read and Clean Data -----------------------------------------------------

survey <- read.csv("dat/CGR02_0sub_002c_1996_2026.csv") # Aggregate grasshopper survey
phen <- read.csv("dat/CGR02_0sub_002c_1996_2026_phen.csv") # Separated by lifestage

# Spring and Summer Burn
# Filter extraneous summer burn survey data
spr_sub <- survey %>%
  filter(
    !(BURN == "y" & WATERSHED == "0sub" & BURNPERIOD == "post") & # Post summer burn surveys not replicated in spring burn
      RECYEAR >= 1997 # Summer burn began in 1997
)

# Aggregate species abundance across subsamples
comm <- spr_sub %>%
  group_by(DATACODE, RECYEAR, WATERSHED, REPSITE, BURN) %>%
  summarise(
    across(Phoetaliotes.nebrascensis:Unidentified, ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  )

# Calculate total annual abundance and species richness
annual <- comm %>%
  mutate(
    ABUNDANCE = rowSums(
      pick(Phoetaliotes.nebrascensis:Unidentified),
      na.rm = TRUE
    )
  ) %>%
  dplyr::select(-Oedipodinae.spp., -Unidentified, -Arphia.spp., - Hesperotettix.spp., 
         -Mermiria.spp., -Pardalophora.spp., -Encoptolophus.spp., -Melanoplus.spp.,
         -Schistocerca.spp.) %>%
  mutate(
    RICHNESS = rowSums(across(Phoetaliotes.nebrascensis:Paratylotropidia.brunneri) > 0, na.rm = TRUE)
  ) %>%
  dplyr::select(DATACODE, RECYEAR, WATERSHED, REPSITE, BURN, ABUNDANCE, RICHNESS)

# Center numeric predictors and assign factors for random coefficients
str(annual)
annual <- annual %>%
  mutate(
    RECYEAR_C = scale(RECYEAR, center = TRUE, scale = FALSE),
    RECYEAR = factor(RECYEAR),
    WATERSHED = factor(WATERSHED),
    BURN = factor(BURN)
  ) %>%
  relocate(RECYEAR_C, .after = RECYEAR)

# Pre-Post Summer Burn
# Filter summer burn survey data
sub <- survey %>%
  filter(
    (BURN == "y" & WATERSHED == "0sub") & # Summer burn survey
      RECYEAR >= 2016 # Summer burn began 1997
  )

# Aggregate species abundance across subsamples
sub <-  sub %>%
  group_by(DATACODE, RECYEAR, WATERSHED, REPSITE, BURN, BURNPERIOD) %>%
  summarise(
    across(Phoetaliotes.nebrascensis:Unidentified, ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  )

# Calculate total annual abundance and species richness

sub <- sub  %>%
  mutate(
    ABUNDANCE = rowSums(
      pick(Phoetaliotes.nebrascensis:Unidentified),
      na.rm = TRUE
    )
  ) %>%
  dplyr::select(-Oedipodinae.spp., -Unidentified, -Arphia.spp., - Hesperotettix.spp., 
                -Mermiria.spp., -Pardalophora.spp., -Encoptolophus.spp., -Melanoplus.spp.,
                -Schistocerca.spp.) %>%
  mutate(
    RICHNESS = rowSums(across(Phoetaliotes.nebrascensis:Paratylotropidia.brunneri) > 0, na.rm = TRUE)
  ) %>%
  dplyr::select(DATACODE, RECYEAR, WATERSHED, REPSITE, BURN, BURNPERIOD, ABUNDANCE, RICHNESS)

# Center numeric predictors and assign factors for random coefficients
str(sub)
sub <- sub %>%
  mutate(
    RECYEAR_C = scale(RECYEAR, center = TRUE, scale = FALSE),
    RECYEAR = factor(RECYEAR)
  ) %>%
  relocate(RECYEAR_C, .after = RECYEAR)

# Phenology
# Center numeric predictors and assign factors for random coefficients
phen <- phen %>%
  mutate(
    RECYEAR_C = as.numeric(scale(as.numeric(as.character(RECYEAR)),
                                 center = TRUE, scale = FALSE)),
    RECYEAR = factor(RECYEAR)
  ) %>%
  relocate(RECYEAR_C, .after = RECYEAR)

# Set Figure Theme --------------------------------------------------------

# Set color for burned and unburned years

# Define watershed label
ws_label <- c(
  "002c" = "Spring",
  "0sub" = "Summer"
  ) 

# Assign burn season and burn status to each watershed
ws_col <- c(
  "002c" = "#009E73",  # Spring
  "0sub" = "#D89000"   # Summer
)

# Assign burn season and burn status to each watershed
ws_burn_col <- c(
  "002c.n" = "#B2DFDB",  # Spring Unburned
  "002c.y" = "#007F5F",  # Spring Burned
  "0sub.n" = "#F6D58A",  # Summer Unburned
  "0sub.y" = "#B87500"   # Summer Burned
)

base_pt    <- 9
theme_pub <- theme_classic(base_size = base_pt, base_family = "sans") +
  theme(
    axis.text         = element_text(color = "black", size = base_pt),
    axis.title        = element_text(color = "black", size = base_pt + 1, face = "bold"),
    axis.title.x      = element_text(margin = margin(t = 6)),
    axis.title.y      = element_text(margin = margin(r = 6)),
    axis.line         = element_line(color = "black", linewidth = 0.4),
    axis.ticks        = element_line(color = "black", linewidth = 0.4),
    axis.ticks.length = unit(1.5, "mm"),
    legend.title      = element_text(size = base_pt + 1, face = "bold", color = "black"),
    legend.position   = "right",
    legend.text       = element_text(size = base_pt),
    legend.key.size   = unit(3.5, "mm"),
    legend.margin     = margin(0, 0, 2, 0),
    plot.margin       = margin(8, 8, 6, 6),
    plot.background   = element_rect(fill = "white", color = NA),
  )


# 0. Abundance By Species -------------------------------------------------

# Identify species columns
species_cols <- which(names(spr_sub) == "Phoetaliotes.nebrascensis"):
  ncol(spr_sub)

# Total abundance by species
species_abundance <- colSums(spr_sub[, species_cols], na.rm = TRUE)

# Rank species by abundance
species_abundance <- sort(species_abundance, decreasing = TRUE)

# Five dominant species total pro
dom5 <- head(species_abundance, 5)

# Calculate total proportion
dom5_proportion <- data.frame(
  Species = names(dom5),
  Abundance = as.numeric(dom5),
  Proportion = as.numeric(dom5) / sum(species_abundance)
)

# 1. Total Abundance GLMM -------------------------------------------------

# Model
source("model/glmm_mod.R")
mod_abund <- run_glmm(
  response = "ABUNDANCE", 
  data     = annual, 
  fixed    = "WATERSHED * BURN + RECYEAR_C",
  random   = "(1 | RECYEAR) + (1 | WATERSHED:REPSITE)",
  func     = nbinom2(link = "log")
  )

# Calculate r2
r2(mod_abund$full, tolerance = 1e-10)

# Figure 1a
# Predicted slope of decline from 1997 to 2026
pred_abund <- emmeans(
  mod_abund$full,
  ~ WATERSHED * RECYEAR_C,
  at = list(RECYEAR_C = sort(unique(annual$RECYEAR_C))),
  weights = "equal",
  type = "response"
) %>%
  as.data.frame() %>%
  left_join(
    annual %>% distinct(RECYEAR_C, RECYEAR),
    by = "RECYEAR_C"
  ) %>%
  mutate(RECYEAR = as.numeric(as.character(RECYEAR)))

# Create numeric year variable for plotting
annual <- annual %>%
  mutate(RECYEAR_NUM = as.numeric(as.character(RECYEAR)))

# Plot
fig1a <- ggplot() +
  geom_point(
    data = annual,
    aes(x = RECYEAR_NUM, y = ABUNDANCE, color = WATERSHED),
    alpha = 0.6,
    size = 2
  ) +
  geom_ribbon(
    data = pred_abund,
    aes(
      x = RECYEAR,
      ymin = asymp.LCL,
      ymax = asymp.UCL,
      fill = WATERSHED,
      group = WATERSHED
    ),
    alpha = 0.2,
    color = NA
  ) +
  geom_line(
    data = pred_abund,
    aes(
      x = RECYEAR,
      y = response,
      color = WATERSHED,
      group = WATERSHED
    ),
    linewidth = 1.2
  ) +
  scale_color_manual(
    values = ws_col,
    labels = ws_label
  ) +
  scale_fill_manual(
    values = ws_col,
    labels = ws_label
  ) +
  scale_y_continuous(
    breaks = seq(0, 600, by = 200),
    limits = c(0, 625),
    expand = expansion(mult = c(0, 0.10))
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2025, by = 5),
    limits = c(1997, 2026),
    expand = c(0, 0)
  ) +
  labs(
    x = "Year",
    y = "Abundance\n(Ind. / 40 Sweeps)",
    color = "Burn Season",
    fill = "Burn Season"
  ) +
  theme_pub +
  theme(axis.title.x = element_blank())

# Figure 1b
# Season burn abundance comparison
# Estimated marginal means
emm_abund <- emmeans(
  mod_abund$full,
  ~ WATERSHED * BURN,
  type = "response"
) %>%
  cld(
    Letters = letters,
    adjust = "mvt",
    decreasing = TRUE
  ) %>%
  mutate(
    GROUP = interaction(WATERSHED, BURN)
  )

# Plot
fig1b <- ggplot(
  emm_abund,
  aes(x = WATERSHED, y = response, fill = GROUP)
) +
  geom_col(
    width = 0.7,
    position = position_dodge(width = 0.8)
  ) +
  geom_errorbar(
    aes(ymin = response - SE, ymax = response + SE),
    width = 0.2,
    linewidth = 0.5,
    color = "black",
    position = position_dodge(width = 0.8)
  ) +
  geom_text(
    aes(y = response + SE, label = trimws(.group)),
    vjust = -0.6,
    color = "black",
    size = base_pt / .pt,
    position = position_dodge(width = 0.8)
  ) +
  scale_x_discrete(labels = ws_label) +
  scale_fill_manual(
    values = ws_burn_col,
    breaks = c("002c.n", "0sub.n", "002c.y", "0sub.y"),
    labels = c("Spring", "Summer", "Spring", "Summer"),
    name = "Burn Status"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.10))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = "Burn Season",
    y = NULL,
    fill = NULL
  ) +
  theme_pub +
  theme(
    axis.text.x = element_text(color = "black", margin = margin(t = 5)),
    axis.ticks.x = element_blank(),
    axis.title.x = element_blank()
  )

# 2. Total Richness GLMM --------------------------------------------------

# Model
mod_rich <- run_glmm(
  response = "RICHNESS", 
  data     = annual, 
  fixed    = "WATERSHED * BURN + RECYEAR_C",
  random   = "(1 | RECYEAR) + (1 | WATERSHED:REPSITE)",
  func     = gaussian()
)

# Calculate r2
r2(mod_rich$full, tolerance = 1e-10)

# Figure 1c
# Predicted slope of decline from 1997 to 2026
pred_rich <- emmeans(
  mod_rich$full,
  ~ WATERSHED * RECYEAR_C,
  at = list(RECYEAR_C = sort(unique(annual$RECYEAR_C))),
  weights = "equal",
  type = "response"
) %>%
  as.data.frame() %>%
  left_join(
    annual %>% distinct(RECYEAR_C, RECYEAR),
    by = "RECYEAR_C"
  ) %>%
  mutate(RECYEAR = as.numeric(as.character(RECYEAR)))

# Plot
fig1c <- ggplot() +
  geom_point(
    data = annual,
    aes(x = RECYEAR_NUM, y = RICHNESS, color = WATERSHED),
    alpha = 0.6,
    size = 2
  ) +
  geom_ribbon(
    data = pred_rich,
    aes(
      x = RECYEAR,
      ymin = asymp.LCL,
      ymax = asymp.UCL,
      fill = WATERSHED,
      group = WATERSHED
    ),
    alpha = 0.2,
    color = NA
  ) +
  geom_line(
    data = pred_rich,
    aes(
      x = RECYEAR,
      y = emmean,
      color = WATERSHED,
      group = WATERSHED
    ),
    linewidth = 1.2
  ) +
  scale_color_manual(
    values = ws_col,
    labels = ws_label
  ) +
  scale_fill_manual(
    values = ws_col,
    labels = ws_label
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.10))
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2025, by = 5),
    limits = c(1997, 2026),
    expand = c(0, 0)
  ) +
  labs(x = "Year",
       y = "Species Richness\n(Species / 40 Sweeps)",
       color = "Burn Season",
       fill = "Burn Season") +
  theme_pub

# Figure 1d
# Season burn richness comparison
# Estimated marginal means
emm_rich <- mod_rich$full %>%
  emmeans(~ WATERSHED * BURN, type = "response") %>%
  cld(
    Letters = letters,
    adjust = "mvt",
    decreasing = TRUE
  ) %>%
  mutate(
    GROUP = interaction(WATERSHED, BURN)
  )

# Plot
fig1d <- ggplot(
  emm_rich,
  aes(x = WATERSHED, y = emmean, fill = GROUP)
) +
  geom_col(
    width = 0.7,
    position = position_dodge(width = 0.8)
  ) +
  geom_errorbar(
    aes(ymin = emmean - SE, ymax = emmean + SE),
    width = 0.2,
    linewidth = 0.5,
    color = "black",
    position = position_dodge(width = 0.8)
  ) +
  geom_text(
    aes(y = emmean + SE, label = trimws(.group)),
    vjust = -0.6,
    color = "black",
    size = base_pt / .pt,
    position = position_dodge(width = 0.8)
  ) +
  scale_x_discrete(labels = ws_label) +
  scale_fill_manual(
    values = ws_burn_col,
    breaks = c("002c.n", "0sub.n", "002c.y", "0sub.y"),
    labels = c("Spring", "Summer", "Spring", "Summer"),
    name = "Burn Status"
  ) +
  scale_y_continuous(
    breaks = seq(0, 10, by = 2.5),
    labels = c("0", "2.5", "5", "7.5", "10"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    x = "Burn Season",
    y = NULL,
    fill = NULL
  ) +
  theme_pub +
  theme(
    axis.text.x = element_text(color = "black", margin = margin(t = 5)),
    axis.ticks.x = element_blank()
  )

# 3. Pre-Post Summer Burn Abundance and Richness GLMM ---------------------

# Abundance Model
mod_sub_abund <- run_glmm(
  response = "ABUNDANCE", 
  data     = sub, 
  fixed    = "BURNPERIOD",
  random   = "(1 | RECYEAR) + (1 | WATERSHED:REPSITE)",
  func     = nbinom2(link = "log")
)

# Calculate r2
r2(mod_sub_abund$full, tolerance = 1e-10)

# Estimated marginal means
emm_sub_abund <- mod_sub_abund$full%>%
  emmeans(~ BURNPERIOD, type = "response") %>%
  cld(Letters = letters, adjust = "mvt", decreasing = TRUE)

# Richness Model
mod_sub_rich <- run_glmm(
  response = "RICHNESS", 
  data     = sub, 
  fixed    = "BURNPERIOD",
  random   = "(1 | RECYEAR) + (1 | WATERSHED:REPSITE)",
  func     = gaussian()
)

# Calculate r2
r2(mod_sub_rich$full, tolerance = 1e-10)

# Estimated marginal means
emm_sub_rich <- mod_sub_rich$full%>%
  emmeans(~ BURNPERIOD, type = "response") %>%
  cld(Letters = letters, adjust = "mvt", decreasing = TRUE)

# 4. Community Composition Redundancy Analysis ----------------------------

# Remove unidentified taxa and taxa identified only to genus or subfamily
exclude_taxa <- c(
  "Oedipodinae.spp.", "Unidentified", "Arphia.spp.",
  "Hesperotettix.spp.", "Mermiria.spp.", "Pardalophora.spp.",
  "Encoptolophus.spp.", "Melanoplus.spp.", "Schistocerca.spp."
)

comm <- comm %>%
  dplyr::select(-any_of(exclude_taxa))

# Create Hellinger-transformed community matrix
comm_mat <- comm %>%
  dplyr::select(6:44) %>%
  vegan::decostand(method = "hellinger")

# Model
source("model/rda_mod.R")
rda_comm <- run_rda(
  comm_mat = comm_mat,
  data = comm,
  fixed = "WATERSHED * BURN",
  cond = "RECYEAR",
  blocks = "interaction(WATERSHED, REPSITE)",
  nperm = 999
)

# Extract site scores and metadata
rda_site <- vegan::scores(
  rda_comm$mod,
  display = "sites",
  choices = 1:2
) %>%
  as.data.frame() %>%
  dplyr::bind_cols(
    comm %>%
      dplyr::select(WATERSHED, BURN, RECYEAR, REPSITE)
  ) %>%
  dplyr::mutate(
    WATERSHED = factor(WATERSHED),
    BURN = factor(BURN),
    GROUP = interaction(WATERSHED, BURN)
  )

# Fit species vectors
rda_envfit <- vegan::envfit(
  rda_comm$mod,
  comm_mat,
  permutations = 999,
  choices = 1:2
)

# Sort by r2
env_r2 <- vegan::scores(rda_envfit, display = "vectors") %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Species") %>%
  dplyr::mutate(
    r2 = rda_envfit$vectors$r,
    p_value = rda_envfit$vectors$pvals
  ) %>%
  dplyr::arrange(dplyr::desc(r2))

# Extract five strongest significant species vectors
env_vector <- env_r2 %>%
  dplyr::filter(p_value < 0.05) %>%
  dplyr::slice_max(r2, n = 5, with_ties = FALSE)

# Figure 1e
# Plot
fig1e <- ggplot(
  rda_site,
  aes(
    x = RDA1,
    y = RDA2,
    group = GROUP
  )
) +
  geom_point(
    aes(fill = GROUP),
    shape = 21,
    color = "black",
    size = 2.5,
    alpha = 1
  ) +
  stat_ellipse(
    aes(
      fill = GROUP,
      color = GROUP
    ),
    type = "t",
    level = 0.95,
    geom = "polygon",
    alpha = 0,
    linewidth = 1.3
  ) +
  geom_segment(
    data = env_vector,
    aes(
      x = 0,
      y = 0,
      xend = RDA1,
      yend = RDA2
    ),
    inherit.aes = FALSE,
    color = "black",
    linewidth = 0.6,
    arrow = arrow(length = unit(0.2, "cm"))
  ) +
  # Assigns species vectors to labels, remove for photoshop
  geom_text_repel(
    data = env_vector,
    aes(
      x = RDA1,
      y = RDA2,
      label = Species
    ),
    inherit.aes = FALSE,
    color = "black",
    point.padding = 0.8,
    box.padding = 0.2,
    bg.color = "white",
    bg.r = 0.12,
    size = 3,
    fontface = "italic"
  ) +
  scale_fill_manual(
    name = "Burn Season",
    values = ws_burn_col,
    guide = "none"
  ) +
  scale_color_manual(
    values = ws_burn_col,
    guide = "none"
  ) +
  labs(
    x = "RDA1 (6.4%)",
    y = "RDA2 (3.9%)",
    fill = "Burn Season"
  ) +
  theme_pub

# 5. Phenology GLMM -------------------------------------------------------

# Model
mod_phen <- run_glmm(
  response = "DWSM",
  data = phen, 
  fixed = "WATERSHED * BURN",
  random   = "(1 | RECYEAR) + (1 | WATERSHED:REPSITE)",
  func = gaussian()
  )

# Calculate r2
r2(mod_phen$full, tolerance = 1e-10)

# Estimated marginal means
emm_phen <- mod_phen$full %>%
  emmeans(~ WATERSHED * BURN, type = "response") %>%
  cld(Letters = letters, adjust = "mvt", decreasing = TRUE)

# Figure 1 ----------------------------------------------------------------

# Plot
fig1 <- (
  (fig1a | fig1b) /
    (fig1c | fig1d) /
    (fig1e)
) +
  plot_layout(
    guides = "collect",
    heights = c(1, 1, 2)
  ) +
  plot_annotation(
    tag_levels = "a"
  ) &
  theme(
    legend.position = "right",
    plot.tag = element_text(
      size = base_pt + 2,
      face = "bold"
    ),
    plot.tag.position = c(0, 1)
  )

# Edit final figure in photoshop to clean legend and assign species to vectors 
ggsave(
  "figure/figure1_true.png",
  fig1,
  width = 165,
  height = 230,
  units = "mm",
  dpi = 1000,
  bg = "white"
)
