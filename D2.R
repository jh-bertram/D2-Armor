armor <- read.csv("D2_Armor.csv", header=T)
str(armor)
library(ggplot2)
library(dplyr)
library(ggrepel)

# Assuming your data is already loaded as 'armor'
# If not, you can load it with: armor <- read.csv("your_file.csv")

# Set up factor levels and colors
armor$Weight <- factor(armor$Weight, levels = c("Light", "Medium", "Heavy"))
weight_colors <- c("Light" = "#F6CC4B", "Medium" = "#E69A1A", "Heavy" = "#9F361A")

# Custom theme with serif fonts
gothic_theme <- theme_minimal() +
  theme(
    text = element_text(family = "serif"),
    plot.title = element_text(size = 14, face = "bold", family = "serif"),
    axis.title = element_text(family = "serif"),
    axis.text = element_text(family = "serif"),
    legend.title = element_text(family = "serif"),
    legend.text = element_text(family = "serif"),
    strip.text = element_text(family = "serif")
  )

# 1. Defense vs Strength Requirements by Weight Class
p1 <- ggplot(armor, aes(x = Strength.Req, y = (Minimum.Defense + Maximum.Defense)/2, 
                        color = Weight, size = Durability)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", size = 0.5) +
  geom_text_repel(aes(label = Type, color="black"), 
                  size = 3, 
                  max.overlaps = Inf,
                  box.padding = 0.3,
                  point.padding = 0.2,
                  segment.size = 0.2,
                  segment.alpha = 0.6,
                  family = "serif") +
  scale_size_continuous(range = c(2, 8), name = "Durability") +
  scale_color_manual(values = weight_colors, name = "Armor Weight") +
  labs(title = "Armor Defense vs Strength Requirements",
       subtitle = "Bubble size represents durability",
       x = "Strength Requirement",
       y = "Average Defense",
       caption = "Data: Diablo II: Resurrected") +
  gothic_theme +
  theme(legend.position = "bottom",
        legend.box = "vertical") +
  guides(color = guide_legend(override.aes = list(size = 4), order = 1),
         size = guide_legend(order = 2))

# Save mobile-friendly version
ggsave("armor_defense_vs_strength.png", p1, width = 6, height = 8, dpi = 300)
print(p1)

# 2. Durability Distribution by Weight Class - faceted by sockets
armor_with_avg <- armor %>%
  mutate(Avg.Defense = (Minimum.Defense + Maximum.Defense)/2)

p2 <- ggplot(armor_with_avg, aes(x = Weight, y = Durability, color = Weight)) +
  geom_violin(aes(fill = Weight), alpha = 0.3, trim = FALSE) +
  geom_boxplot(width = 0.2, fill = "white", alpha = 0.8, outlier.shape = NA) +
  geom_jitter(aes(size = Avg.Defense), width = 0.15, alpha = 0.7) +
  scale_color_manual(values = weight_colors, guide = "none") +
  scale_fill_manual(values = weight_colors, guide = "none") +
  scale_size_continuous(range = c(2, 4), name = "Avg Defense") +
  facet_wrap(~paste("Sockets:", Max.Sockets), ncol = 1) +
  labs(title = "Durability Distribution by Armor Weight Class",
       subtitle = "Faceted by socket count, point size shows average defense",
       x = "Armor Weight Category",
       y = "Durability Points") +
  gothic_theme +
  theme(axis.text.x = element_text(size = 10),
        legend.position = "bottom")

# Save mobile-friendly version
ggsave("durability_distribution.png", p2, width = 6, height = 10, dpi = 300)
print(p2)

# 3. Defense Range (Min to Max) Visualization with socket numbers
armor_range <- armor %>%
  mutate(Defense.Range = Maximum.Defense - Minimum.Defense,
         Avg.Defense = (Minimum.Defense + Maximum.Defense)/2)

p3 <- ggplot(armor_range, aes(x = reorder(Type, Avg.Defense))) +
  geom_segment(aes(y = Minimum.Defense, yend = Maximum.Defense, 
                   color = Weight), size = 3, alpha = 0.7) +
  geom_text(aes(y = Avg.Defense, label = Max.Sockets), 
            color = "white", size = 2.5, fontface = "bold", family = "serif") +
  scale_color_manual(values = weight_colors, name = "Weight Class") +
  coord_flip() +
  labs(title = "Defense Ranges by Armor Type",
       subtitle = "Lines show min-max defense range, numbers show socket count",
       x = "Armor Type",
       y = "Defense Points",
       caption = "White numbers show socket capacity") +
  gothic_theme +
  theme(axis.text.y = element_text(size = 8),
        legend.position = "bottom")

# Save mobile-friendly version
ggsave("defense_ranges.png", p3, width = 6, height = 10, dpi = 300)
print(p3)

# 4. Strength Requirements vs Level Requirements with socket sizing
p4 <- ggplot(armor, aes(x = Level.Req, y = Strength.Req)) +
  geom_point(aes(color = Weight, size = Max.Sockets), alpha = 0.7) +
  geom_text_repel(aes(label = Type), 
                  size = 3, 
                  color = "black",
                  max.overlaps = Inf,
                  box.padding = 0.3,
                  point.padding = 0.2,
                  segment.size = 0.2,
                  segment.alpha = 0.6,
                  family = "serif") +
  scale_size_continuous(range = c(3, 10), name = "Sockets", breaks = 1:4, labels = 1:4) +
  scale_color_manual(values = weight_colors, name = "Weight Class") +
  scale_x_continuous(breaks = seq(0, max(armor$Level.Req), by = 5)) +
  labs(title = "Strength Requirements vs Level Requirements",
       subtitle = "Circle size shows socket capacity with armor labels",
       x = "Level Requirement",
       y = "Strength Requirement") +
  gothic_theme +
  theme(panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.box = "vertical") +
  guides(color = guide_legend(override.aes = list(size = 4), order = 1),
         size = guide_legend(order = 2))

# Save mobile-friendly version
ggsave("strength_vs_level_req.png", p4, width = 6, height = 8, dpi = 300)
print(p4)

# 5. Multi-dimensional armor comparison with better labeling
armor_scaled <- armor %>%
  mutate(Avg.Defense = (Minimum.Defense + Maximum.Defense)/2,
         Efficiency = Avg.Defense / Strength.Req,
         Value.Score = (Avg.Defense * Durability) / (Strength.Req + Level.Req))

p5 <- ggplot(armor_scaled, aes(x = Efficiency, y = Value.Score)) +
  geom_point(aes(color = Weight, size = Max.Sockets), alpha = 0.7) +
  geom_text_repel(aes(label = Type), 
                  size = 3, 
                  max.overlaps = Inf,
                  box.padding = 0.3,
                  point.padding = 0.2,
                  segment.size = 0.2,
                  segment.alpha = 0.6,
                  family = "serif") +
  scale_color_manual(values = weight_colors, name = "Weight Class") +
  scale_size_continuous(range = c(3, 10), name = "Max Sockets", 
                        breaks = 1:4, labels = 1:4) +
  labs(title = "Armor Efficiency vs Overall Value",
       subtitle = "Defense efficiency vs weighted value score with labels",
       x = "Defense Efficiency (Defense/Strength Req)",
       y = "Value Score (Defense×Durability)/(Str+Level Req)",
       caption = "Higher values = better armor performance") +
  gothic_theme +
  theme(legend.position = "bottom")
ggsave("efficiency_vs_value.png", p5, width = 6, height = 8, dpi = 300)

print(p5)

# Summary statistics
cat("\n=== ARMOR DATA SUMMARY ===\n")
cat("Total armor pieces:", nrow(armor), "\n")
cat("Weight class distribution:\n")
print(table(armor$Weight))
cat("\nTop 5 most efficient armors (Defense/Strength Req):\n")
top_efficient <- armor_scaled %>% 
  arrange(desc(Efficiency)) %>% 
  select(Type, Weight, Efficiency) %>% 
  head(5)
print(top_efficient)