## ============================
## Shared plot settings
## ============================

region_colors <- c(
  "Bering Sea"      = "#56B4E9",
  "Gulf of Alaska"  = "#E69F00",
  "Aleutian Islands"= "#999999"
)

species_labels <- c(
  "ATF"      = "Arrowtooth/Kamchatka flounder<br>*Atheresthes* sp.",
  "Atka"     = "Atka mackerel<br>*Pleurogrammus monopterygius*",
  "Dusky"    = "Dusky rockfish<br>*Sebastes variabilis*",
  "G.Gren"   = "Giant grenadier<br>*Albatrossia pectoralis*",
  "NRF"      = "Northern rockfish<br>*Sebastes polyspinis*",
  "Rocksole" = "Northern/Southern rock sole<br>*Lepidopsetta* sp.",
  "P.cod"    = "Pacific cod<br>*Gadus macrocephalus*",
  "POP"      = "Pacific ocean perch<br>*Sebastes alutus*",
  "YFS"      = "Yellowfin sole<br>*Limanda aspera*"
)

theme_density <- function() {
  list(
    theme_minimal(base_size = 11, base_family = "sans"),
    annotate("segment", x = -Inf, xend = Inf,  y = -Inf, yend = -Inf),
    annotate("segment", x = -Inf, xend = -Inf, y = -Inf, yend =  Inf),
    scale_color_manual(values = region_colors, name = "Region"),
    scale_fill_manual(values  = region_colors, name = "Region"),
    facet_wrap(~species, scales = "free_y", ncol = 3),
    labs(y = expression(bold("Catch Density (t/m"^3*")"))),
    theme(
      panel.grid.minor    = element_blank(),
      panel.grid.major    = element_line(color = "grey95"),
      strip.text          = ggtext::element_markdown(lineheight = 1.2, face = "plain"),
      strip.background    = element_blank(),
      legend.position     = "bottom",
      legend.title        = element_text(face = "bold"),
      axis.line           = element_line(color = "black"),
      axis.title          = element_text(face = "bold"),
      panel.spacing.x     = unit(1.5, "lines"),
      panel.spacing.y     = unit(1.5, "lines"),
      plot.margin         = margin(10, 10, 10, 15)
    )
  )
}

figure_data <- clean_obs_data %>%
  mutate(
    species = factor(recode(species, !!!species_labels)),
    region3 = factor(
      recode(region3, "EBS" = "Bering Sea", "GOA" = "Gulf of Alaska", "AI" = "Aleutian Islands"),
      levels = c("Bering Sea", "Gulf of Alaska", "Aleutian Islands")
    )
  )


## ============================
## Figure 1: Temporal trends
## ============================
# regional_means <- clean_obs_data %>%
#   group_by(species, region3) %>%
#   summarise(mean_density = mean(density), .groups = "drop") %>%
#   mutate(
#     species = factor(recode(species, !!!species_labels)),
#     region3 = factor(
#       recode(region3, "EBS" = "Bering Sea", "GOA" = "Gulf of Alaska", "AI" = "Aleutian Islands"),
#       levels = c("Bering Sea", "Gulf of Alaska", "Aleutian Islands")
#     )
#   )
# 
# 
# figure_data %>% 
#   left_join(regional_means, by = c("species", "region3")) %>%
#   ggplot(aes(x = year, y = density, color = region3)) +
#   geom_point(size = 1.5, alpha = 0.2, stroke = 0) +
#   geom_line(aes(y = mean_density, group = region3),
#             linewidth = 0.8) +
#   theme_density()


figure_data %>%
  ggplot(aes(x = year, y = density, color = region3, fill = region3)) +
  geom_point(size = 1.5, alpha = 0.2, stroke = 0) +
  stat_smooth(method = "glm", se = TRUE, linewidth = 1.1, alpha = 0.15) +
  scale_x_continuous(breaks = scales::pretty_breaks(n = 5)) +
  labs(x = "Year") +
  theme_density()

#ggsave("outputs/temporal_density_trends.pdf", width = 10, height = 6, dpi = 600)
ggsave(
  filename = "outputs/temporal_density_trends.png",
  width = 10,              # Physical width
  height = 6,             # Physical height
  units = "in",           # "in", "cm", "mm", or "px"
  dpi = 600,              # 300 for print; 600+ for ultra-sharp publication
  bg = "white"            # Prevents transparent backgrounds on minimal themes
)

## ============================
## Figure 2: Regional boxplots
## ============================

figure_data %>%
  ggplot(aes(x = region3, y = density, fill = region3)) +
  geom_jitter(aes(color = region3), width = 0.2, size = 0.7,
              alpha = 0.25, show.legend = FALSE) +
  geom_boxplot(width = 0.5, alpha = 0.3, outlier.shape = NA,
               linewidth = 0.5, median.linewidth = 0.5, color = "grey20") +
  labs(x = NULL) +
  theme(
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank()
  ) +
  theme_density()

#ggsave("outputs/regional_density_trends.pdf", width = 10, height = 6, dpi = 600)
ggsave(
  filename = "outputs/regional_density_trends.png",
  width = 10,              # Physical width
  height = 6,             # Physical height
  units = "in",           # "in", "cm", "mm", or "px"
  dpi = 600,              # 300 for print; 600+ for ultra-sharp publication
  bg = "white"            # Prevents transparent backgrounds on minimal themes
)