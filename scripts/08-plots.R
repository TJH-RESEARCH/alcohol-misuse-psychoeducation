library(ggtext)
library(MetBrewer)

data_wide <-
  alcohol %>%
  filter(match_before_after == 1) %>%
  select(id, police, after, know_signs, know_effects, know_reduction) %>%
  mutate(after = ifelse(after == 0, "pre", "post")) %>%
  pivot_wider(
    id_cols = c(id, police),
    names_from = after,
    values_from = c(know_signs, know_effects, know_reduction),
    values_fn = list
  ) %>%
  unnest(-1) %>%
  mutate(
    know_signs_diff = know_signs_post - know_signs_pre,
    know_effects_diff = know_effects_post - know_effects_pre,
    know_reduction_diff = know_reduction_post - know_reduction_pre
  )

data_wide %>%
  select(id, police, contains("diff")) %>%
  pivot_longer(-c(id, police)) %>%
  group_by(police, name) %>%
  summarize(mean = mean(value, na.rm = TRUE)) %>%
  mutate(
    occupation = ifelse(is.na(police), "Fire", "Police"),
    name = case_when(
      name == "know_effects_diff" ~ "Effects of alcohol",
      name == "know_signs_diff" ~ "Signs of misuse",
      name == "know_reduction_diff" ~ "How to reduce drinking",
      .default = NA
    )
  ) %>%
  ggplot(aes(occupation, mean)) +
  geom_col(aes(fill = occupation), color = 'black', linewidth = .09) +
  facet_wrap(~name) +
  scale_y_continuous(breaks = seq(0, .5, .1), limits = c(0, .5)) +
  theme(
    panel.background = element_rect(fill = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.border = element_blank(),
    panel.grid.minor.y = element_blank(),
    plot.title = element_markdown(),
    plot.subtitle = element_markdown(color = "#3e3e3e"),
    plot.caption = element_markdown(color = "#3e3e3e", hjust = 0),
    axis.line = element_line(color = "#3e3e3e"),
    axis.ticks.x = element_blank(),
    axis.title.x = element_text(hjust = 0, color = "#3D3D3D"),
    axis.title.y = element_text(size = 10, face = "bold"),
    axis.text.y = element_text(size = 8, color = "#3D3D3D"),
    legend.position = "none",
    strip.background = element_blank(),
    strip.text = element_markdown(face = "bold", vjust = -1)
  ) +
  labs(
    title = "**Training improved first responders' knowledge of alcohol misuse**",
    subtitle = "Mean differences from pre- to post-training",
    x = NULL,
    y = "Difference",
    caption = "Individual differences ranged from -1 to +4 on a five point scale. N = 131."
  ) +
  #MetBrewer::MetPalettes$Benedictus
  scale_fill_manual(values = c("#ce2029", "#135DD8"))


# Write the plot to file
ggsave(filename = here::here("output/plot.jpg"), height = 4, width = 7)
