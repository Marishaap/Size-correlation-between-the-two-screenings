setwd(r"(C:/Users/Gebruiker/Downloads/Thesis data)")

Data_round2 <- read.table(
  file="Cleaned_data_round2.csv",
  header = TRUE,
  sep = ","
)

Data_round1 <- read.table(
  file="Cleaned_data_round1.csv",
  header = TRUE,
  sep = ","
)


library(dplyr)

Data_round2 <- Data_round2 %>%
  mutate(TREATMENT = case_when(
    TABLE == 1 ~ "LP",
    TABLE %in% c(2, 3) ~ "C",
    TRUE ~ NA_character_  # Optioneel: voor alle andere waarden
  ))

Data_round1 <- Data_round1 %>%
  mutate(TREATMENT = case_when(
    TABLE == 3 ~ "C",
    TABLE %in% c(1, 2) ~ "LP",
    TRUE ~ NA_character_  # Optioneel: voor alle andere waarden
  ))
# Selecteer alleen de gedeelde fenotypes

# Filter op alleen LP (Low P) treatment en selecteer relevante kolommen
Size1_LowP <- Data_round1 %>%
  filter(TREATMENT == "LP") %>%
  select(Round.Order, LK_ID, Size)

Size2_LowP <- Data_round2 %>%
  filter(TREATMENT == "LP") %>%
  select(Round.Order, LK_ID, Size)


Size1_LowP <- Size1_LowP %>%
  mutate(LK_ID = as.character(LK_ID))

Size2_LowP <- Size2_LowP %>%
  mutate(LK_ID = as.character(LK_ID))

combined_size_LowP <- inner_join(
  Size1_LowP,
  Size2_LowP,
  by = c("LK_ID", "Round.Order"),
  suffix = c("_S1", "_S2")
)

combined_size_LowP <- combined_size_LowP %>%
  filter(if_all(c("Size_S1", "Size_S2"), ~ .x >= 30))

# Stap 2: Vind LK_ID's met Size < 300 in Round.Order 90
te_kleine_lk_ids <- combined_size_LowP %>%
  filter(Round.Order == 91 & (Size_S1 < 300 | Size_S2 < 300)) %>%
  pull(LK_ID) %>%
  unique()

# Stap 3: Verwijder die LK_IDs uit de hele dataset
combined_size_LowP <- combined_size_LowP %>%
  filter(!(LK_ID %in% te_kleine_lk_ids))


combined_size_LowP_95 <- combined_size_LowP %>%
  filter(Round.Order == 95)


cor_per_round_size_LowP <- combined_size_LowP %>%
  group_by(Round.Order) %>%
  summarise(correlatie = cor.test(Size_S1, Size_S2, use = "complete.obs"))

cor_per_round_size_LowP <- combined_size_LowP %>%
  group_by(Round.Order) %>%
  group_modify(~ {
    test <- cor.test(.x$Size_S1, .x$Size_S2, method = "spearman")
    tibble(
      rho = test$estimate,
      p_value = test$p.value
    )
  })

library(ggplot2)

combined_size_LowP <- combined_size_LowP %>%
  filter(Round.Order == 95)

ggplot(combined_size_LowP, aes(x = Size_S1, y = Size_S2)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(title = "Correlatie van Size tussen screenings",
       x = "Size Screening 1", y = "Size Screening 2") +
  theme_minimal()

# Selecteer alleen de gedeelde fenotypes

# Filter op alleen LP (Low P) treatment en selecteer relevante kolommen
Size1_Control <- Data_round1 %>%
  filter(TREATMENT == "C") %>%
  select(Round.Order, LK_ID, Size)

Size2_Control <- Data_round2 %>%
  filter(TREATMENT == "C") %>%
  select(Round.Order, LK_ID, Size)


Size1_Control <- Size1_Control %>%
  mutate(LK_ID = as.character(LK_ID))

Size2_Control <- Size2_Control %>%
  mutate(LK_ID = as.character(LK_ID))

combined_size_Control <- inner_join(
  Size1_Control,
  Size2_Control,
  by = c("LK_ID", "Round.Order"),
  suffix = c("_S1", "_S2")
)


combined_size_Control <- combined_size_Control %>%
  filter(if_all(c("Size_S1", "Size_S2"), ~ .x >= 30))

# Stap 2: Vind LK_ID's met Size < 300 in Round.Order 90
te_kleine_lk_ids <- combined_size_Control %>%
  filter(Round.Order == 91 & (Size_S1 < 300 | Size_S2 < 300)) %>%
  pull(LK_ID) %>%
  unique()

# Stap 3: Verwijder die LK_IDs uit de hele dataset
combined_size_Control <- combined_size_Control %>%
  filter(!(LK_ID %in% te_kleine_lk_ids))


cor_per_round_size_C <- combined_size_Control %>%
  group_by(Round.Order) %>%
  summarise(correlatie = cor(Size_S1, Size_S2, use = "complete.obs"))

cor_per_round_size_C <- combined_size_C %>%
  group_by(Round.Order) %>%
  group_modify(~ {
    test <- cor.test(.x$Size_S1, .x$Size_S2, method = "spearman")
    tibble(
      rho = test$estimate,
      p_value = test$p.value
    )
  })

combined_size_Control <- combined_size_Control %>% 
  filter(Round.Order == 95)

library(ggplot2)

ggplot(combined_size_Control, aes(x = Size_S1, y = Size_S2)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(title = "Correlatie van Size tussen screenings",
       x = "Size Screening 1", y = "Size Screening 2") +
  theme_minimal()

