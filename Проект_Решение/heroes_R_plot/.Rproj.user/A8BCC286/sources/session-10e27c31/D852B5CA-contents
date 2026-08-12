library(tidyverse)
df <- read_csv("heroes.csv")

df_filtered <- df %>% filter(Publisher %in% c("Marvel Comics", "DC Comics"))

#Объединим "neutral" и "-" в одну группу neutral, чтобы учитывать как отдельную третью группу
df_clean <- df_filtered %>% mutate(
  Alignment = case_when(
    Alignment %in% c("neutral", "-") ~ "neutral",
    TRUE ~ Alignment
  ),
  Alignment = factor(Alignment, levels = c("good", "bad", "neutral"))
)

df_counts <- df_clean %>% count(Publisher, Alignment)

df_share <- df_counts %>% 
  group_by(Publisher) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

p <- ggplot(df_share, aes(x = Publisher, y = share, fill = Alignment)) + 
  
  geom_col() +
  
  geom_text(
    aes(label = scales::percent(share, accuracy = 1)),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3,
    fontface = "bold"
  ) +
  
  scale_y_continuous(labels = scales::percent_format()) +
  
  scale_fill_manual(
    values = c(
      "good" = "#4C8C6B",
      "bad" = "#B24C4C",
      "neutral" = "#8C8B85"
    )
  ) +
  
  labs(
    title = "The proportion of good, bad and neutral heroes",
    subtitle = "DC Comics (n = 215) vs Marvel Comics (n = 388)",
    x = NULL,
    fill = "Character type",
    ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.title.y = element_blank(),
    legend.position = "top",
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

ggsave("heroes_share.png", plot = p, width = 7, height = 6, dpi = 300)
