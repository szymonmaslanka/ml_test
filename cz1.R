# PROJEKT: Analiza snu i stylu życia
# CEL: Przewidywanie czasu snu (Sleep Duration) na kilku modelach z różnymi interakcjami oraz najlepszymi hiperparametrami

# Setup
library(tidyverse)
library(tidymodels)
library(skimr)
library(naniar)
library(GGally)
library(vip)
library(finetune)
library(doParallel)
library(rules)
library(Cubist)
library(finetune)
library(dplyr)
library(purrr)

tidymodels_prefer()
set.seed(123)

# Wczytanie danych
df <- read_csv("Sleep_health_and_lifestyle_dataset.csv")

# Eksploracja danych

# Przegląd struktury
glimpse(df)
skim(df)

# Wizualizacja braków danych
vis_missing_plot <- vis_miss(df) + ggtitle("Mapa brakujących danych")
print(vis_missing_plot)


# Rozdzielenie ciśnienia krwi na dwie kolumny
df <- df %>%
  separate(`Blood Pressure`, into = c("Systolic_BP", "Diastolic_BP"), sep = "/", convert = TRUE) %>%
  mutate(across(where(is.character), as.factor))

# Rozkład zmiennej docelowej

ggplot(df, aes(x = `Sleep Duration`)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  theme_minimal() +
  labs(title = "Rozkład czasu snu", x = "Sleep Duration", y = "Liczba obserwacji")

# Korelacje między zmiennymi numerycznymi
df %>%
  select(where(is.numeric)) %>%
  ggpairs()

# Boxploty do wykrycia wartości odstających
df %>%
  select(where(is.numeric)) %>%
  pivot_longer(everything()) %>%
  ggplot(aes(x = name, y = value)) +
  geom_boxplot(fill = "lightblue") +
  theme_minimal() +
  labs(title = "Wartości odstające w danych")

# Interakcje: aktywność fizyczna vs stres a sen
ggplot(df, aes(x = `Physical Activity Level`, y = `Stress Level`, color = `Sleep Duration`)) +
  geom_jitter(width = 1, height = 1, size = 3, alpha = 0.6) +
  theme_minimal() +
  labs(title = "Aktywność fizyczna vs stres a sen")

# Interakcje: jakość snu vs zaburzenia
ggplot(df, aes(x = `Sleep Disorder`, y = `Quality of Sleep`, fill = `Sleep Disorder`)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Jakość snu a zaburzenia snu")

# Wpływ zawodu na stres i aktywność
ggplot(df, aes(x = `Occupation`, y = `Stress Level`, fill = `Occupation`)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Poziom stresu w różnych zawodach") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(df, aes(x = `Occupation`, y = `Physical Activity Level`, fill = `Occupation`)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Aktywność fizyczna w różnych zawodach") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Daily Steps są nieistotne(związane z aktywnością fizyczną)
#Nie ma braków danych
#Jest korelacja między snem, chorobami sennymi, jakością snu,stresem oraz aktywnością fizyczną
