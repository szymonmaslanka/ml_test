# Przygotowanie danych 

# Usunięcie zmiennej Daily Steps
df <- df %>% select(-`Daily Steps`)

# Usunięcie braków danych
df <- df %>% drop_na()

# Podział danych 
split <- initial_split(df, prop = 0.8, strata = `Sleep Duration`)
train <- training(split)
test <- testing(split)
folds <- vfold_cv(train, v = 5,repeats = 5)

# Przepisy (interakcje te które zkorelowane)

# Przepis bazowy: dummy + normalizacja
rec_base <- recipe(`Sleep Duration` ~ ., data = train) %>%
  update_role(`Person ID`, new_role = "ID") %>%
  step_dummy(all_nominal_predictors()) %>%
  step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors())

# Przepis z interakcjami 1
rec_interact <- recipe(`Sleep Duration` ~ ., data = train) %>%
  update_role(`Person ID`, new_role = "ID") %>%
  step_dummy(all_nominal_predictors()) %>%
  step_interact(terms = ~ `Quality of Sleep`:`Stress Level` ) %>%
  step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors())

# Przepis z interakcjami 2
rec_interact2 <- recipe(`Sleep Duration` ~ ., data = train) %>%
  update_role(`Person ID`, new_role = "ID") %>%
  step_dummy(all_nominal_predictors()) %>%
  step_interact(terms = ~ `Stress Level`:`Physical Activity Level` + `Quality of Sleep`:`Sleep Disorder_None` + `Quality of Sleep`:`Sleep Disorder_Sleep.Apnea`) %>%
  step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors())

rec_dummy <- recipe(`Sleep Duration` ~ ., data = train) %>%
  step_dummy(all_nominal_predictors())

prep(rec_dummy) %>% juice() %>% names()