library(tidyverse)
library(naniar)
library(psych)
library(misty)
library(nhanesA)
library(purrr)

getwd()
dane <- read_rds("data/nhanes_2021_2023_raw.rds")

# ETAP 1

#zmiana nazw zmiennych
dane_ETAP1 <- dane%>%
  select(
    # Identyfikator i demografia
    id = SEQN,
    wiek = RIDAGEYR,
    plec = RIAGENDR,
    pochodzenie_etniczne = RIDRETH3,
    wyksztalcenie = DMDEDUC2,
    stan_cywilny = DMDMARTZ,
    wskaznik_dochodow = INDFMPIR,
    status_badania_mec = RIDSTATR,
    
    # Zdrowie i metabolizm
    bmi = BMXBMI,
    cholesterol_total = LBXTC,
    cholesterol_hdl = LBDHDD,
    hba1c_pct = LBXGH,
    glukoza_na_czczo = LBXGLU,
    nadcisnienie_diagnoza = BPQ020,
    wysoki_cholesterol_diagnoza = BPQ080,
    cukrzyca_diagnoza = DIQ010,
    
    # Sen
    sen_robocze_h = SLD012,
    sen_weekend_h = SLD013,
    zasypianie_robocze = SLQ300,
    budzenie_robocze = SLQ310,
    zasypianie_weekend = SLQ320,
    budzenie_weekend = SLQ330,
    
    # Praca
    status_pracy = OCD150,
    godziny_pracy = OCQ180,
    praca_pelny_etat = OCQ210,
    
    # Samopoczucie / PHQ-9
    phq_01 = DPQ010,
    phq_02 = DPQ020,
    phq_03 = DPQ030,
    phq_04 = DPQ040,
    phq_05 = DPQ050,
    phq_06 = DPQ060,
    phq_07 = DPQ070,
    phq_08 = DPQ080,
    phq_09 = DPQ090,
    trudnosci_przez_objawy = DPQ100
  )

saveRDS(dane_ETAP1, "data/dane_ETAP1.rds")

# Sprawdzenie liczby braków - po wybraniu konkretnych zmiennych mamy 152407 (spadek z ~53,4% do ~36,5%, co jest 
# również spowodowane wybraniem zmiennych dla węższych grup)
sum(is.na(dane_ETAP1))
round(pct_miss(dane_ETAP1a), 1)

# kontrola które zmienne "generują" najwięcej braków - na wykresie widać wyraźnie że zmienna praca_pelny_etet ma
# ok. 10 tys. braków danych
dane_ETAP1%>%
  gg_miss_var()

# wyrzucenie zmiennej praca_pelny_etat z powodu prawie 90% NA oraz znikomej przydatnosci dla późniejszych analiz
dane_ETAP1a <- dane_ETAP1%>%
  select(-praca_pelny_etat)
saveRDS(dane_ETAP1a, "data/dane_ETAP1a.rds")

# xxxxxxxxxxxxxxxxxxxxxxxxxxx



# ETAP 2

# Kolejny krok to weryfikacja typów danych w poszczególnych zmiennych
glimpse(dane_ETAP1a)

# Wybór unikalnych (unique) wartości z każdej kolumny, które są factorem albo characterem i zmiana tych wartości na 
# character dzięki czemu można je sortować alfabetycznie
dane_ETAP1a%>%
  select(where(is.factor), where(is.character), -starts_with("zasypianie_robocze"), -starts_with( "budzenie_robocze"), -starts_with("zasypianie_weekend"), -starts_with("budzenie_weekend"))%>%
  lapply(function(x) sort(unique(as.character(x)), na.last = T))

# Sprawdzam min i max dla każdej zmiennej żeby zdekodować ewentualne duże wartości np. "999"
dane_ETAP1a%>%
  select(where(is.numeric))%>%
  summary()
# Jedyne gdzie się pojawiają jakieś esktremalne i mało realne to gdziny_pracy więc w kolejnym korku zmieniamy je na braki

# Dodajemy wszystkie zmiany w jednym ciągu
dane_ETAP2 <- dane_ETAP1a%>%
  
  # 1. Zmiana odstajacych wartości uzupełniających na NA w celu ujednolicenia zapisu w kolumnie
  mutate(godziny_pracy = ifelse(godziny_pracy >= 77777, NA, godziny_pracy))%>% 
    # 77777 dla bezpieczeństwa jeżeli trafi się coś innego niż 99999
  
  # 2. Zmiana "Don't know" oraz "Refused" na NA dla wszystkich zmiennych factor (i tak działają jak braki więc lepiej tak)
  mutate(across(where(is.factor),
                ~ na_if(as.character(.), "Don't know")%>%
                  na_if("Refused")%>%
                  factor()
                )) %>%
  
  # 3. Przeliczenie pytań PHQ-9 na punkty (0-3) dzięki czemu będziemy można je zsumować do finalnego wyniku (0-27)
  mutate(across(
         phq_01:phq_09,
         function(x) case_when(
          as.character(x) ==  "Not at all" ~ 0,
          as.character(x) ==  "Several days" ~ 1,
          as.character(x) ==  "More than half the days" ~ 2,
          as.character(x) ==  "Nearly every day" ~ 3,
          TRUE ~ NA_real_
          )
        ))%>%
  mutate(phq_9_wynik = rowSums(across(starts_with("phq_")), na.rm = F))
    #na.rm = F: jeśli uczestnik pominął choćby jedno pytanie (ma w nim NA), cały wynik phq9_suma również dostaje NA

# Werfyfikacja czy zmiany w 2. zadziałały - tak, nie ma już nigdzie opcji "Don't know" lub "Refused"
dane_ETAP2%>%
  select(where(is.factor), where(is.character), -starts_with("zasypianie_robocze"), -starts_with( "budzenie_robocze"), -starts_with("zasypianie_weekend"), -starts_with("budzenie_weekend"))%>%
  lapply(function(x) sort(unique(as.character(x)), na.last = T))

# Następnie ograniczamy obserwacje włącznie do osób powyżej 18 roku życia, ponieważ w większości zmiennych
# osoby niepełnoletnie miały NA
dane_ETAP2 <- dane_ETAP2%>%
  filter(wiek>=18)


# Tworzymy wektor zawierający kategorie wyniku testu phq
poziomy_phq <- c(
  "Brak / minimalne (0-4)",
  "Łagodne (5-9)",
  "Umiarkowane (10-14)",
  "Umiarkowanie cięzkie (15-19)",
  "Ciężkie (20-27)"
)

# Kolejna seria kilku operacji
dane_ETAP2 <- dane_ETAP2%>%
  
  # Dodajemy nową zmienną kategoryzującą wyniki z testu phq na podstawie zawartości poziomy_phq
  mutate(phq_9_kategoria = case_when(
    phq_9_wynik >= 0 & phq_9_wynik <= 4 ~ poziomy_phq[1],
    phq_9_wynik >= 5 & phq_9_wynik <= 9 ~ poziomy_phq[2],
    phq_9_wynik >= 10 & phq_9_wynik <= 14 ~ poziomy_phq[3],
    phq_9_wynik >= 15 & phq_9_wynik <= 19 ~ poziomy_phq[4],
    phq_9_wynik >= 20 & phq_9_wynik <= 27 ~ poziomy_phq[5],
    TRUE ~ NA_character_
  ),
  
  # Po dodaniu zmienej musimy od razu ustawić ją jako factor oraz wykorzystując funkcję levels pokazujemy właściwą 
  # kolejność (domyślnie była alfabetyczna więc kategoria "cięzkie" trafiłoby na drugie miejsce)
  phq_9_kategoria = factor(phq_9_kategoria, levels = poziomy_phq)
  )%>%
  
  #Ostatnią dodatkową zmienną będzie zmienna roznica_snu_weekend aby pokazać efekt "odsypiania w weekend"
  mutate(roznica_snu_weekend = sen_weekend_h - sen_robocze_h)

# xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx



# ETAP 3

# Po dodaniu koniecznych zmiennych przyszedł czas na dekodowanie (a bardziej przetłumaczenie) wartości z 
# j.angielskiego na j.polski

dane_ETAP3 <- dane_ETAP2 %>%
  mutate(
    plec = recode_factor(plec, "Female" = "Kobieta", "Male" = "Mężczyzna"),
    
    
    across(c(nadcisnienie_diagnoza, wysoki_cholesterol_diagnoza),
           function(x) recode_factor(x, "Yes" = "Tak", "No" = "Nie")
    ),
    cukrzyca_diagnoza = recode_factor(cukrzyca_diagnoza,
                                      "Yes" = "Tak",
                                      "Borderline" = "Stan przedcukrzycowy",
                                      "No" = "Nie"
                                      ),
    wyksztalcenie = recode_factor(wyksztalcenie,
                                  "Less than 9th grade" = "Podstawowe",
                                  "9-11th grade (Includes 12th grade with no diploma)" = "Niepełne średnie",
                                  "High school graduate/GED or equivalent" = "Średnie",
                                  "Some college or AA degree" = "Policealne / niepełne wyższe",
                                  "College graduate or above" = "Wyższe"
                                  ),
    stan_cywilny = recode_factor(stan_cywilny,
                                 "Married/Living with partner" = "W związku (małżeństwo/partnerstwo)",
                                 "Never married" = "Nigdy nieżonaty / niezamężna",
                                 "Widowed/Divorced/Separated" = "Wdowiec / Rozwiedziony / W separacji"
                                 ),
    status_pracy = recode_factor(status_pracy,
                                 "Working at a job or business," = "Pracuje",
                                 "With a job or business but not at work," = "Zatrudniony (nieobecny w pracy)",
                                 "Looking for work, or" = "Szuka pracy",
                                 "Not working at a job or business?" = "Nie pracuje"
                                 ),
    status_badania_mec = recode_factor(status_badania_mec,
                                       "Both interviewed and MEC examined" = "Wywiad i badanie MEC",
                                       "Interviewed only" = "Tylko wywiad"
                                       )
  )

# Tworzymy wektory zawierające kategorie zmiennych związanych z pracą oraz trudnościami
poziomy_pracy <- c(
  "Nie dotyczy (nie pracuje)",
  "Poniżej etatu (< 35h)",
  "Pełny etat (35–44h)",
  "Nadgodziny (45h+)"
)
poziomy_trudości <- c(
  "Nie dotyczy (brak objawów)",
  "Wcale nie utrudniają",
  "Trochę utrudniają",
  "Bardzo utrudniają",
  "Niezwykle utrudniają"
)

dane_ETAP3 <- dane_ETAP3%>%
  mutate(
    
    # 1. Nowa zmienna kategoryczna dla godzin i statusu pracy
    wymiar_pracy = case_when(
      status_pracy %in% c("Nie pracuje", "Szuka pracy") ~ poziomy_pracy[1],
      godziny_pracy < 35 ~ poziomy_pracy[2],
      godziny_pracy >= 35 & godziny_pracy < 45 ~ poziomy_pracy[3],
      godziny_pracy >= 45 ~ poziomy_pracy[4],
      TRUE ~ NA_character_
    ),
    wymiar_pracy = factor(wymiar_pracy, levels = poziomy_pracy),
    
    # 2. Przekodowanie "trudności" - zamiana NA na "Nie dotyczy" przypadku kiedy phq_9_wynik == 0
    trudnosci_przez_objawy = case_when(
      is.na(trudnosci_przez_objawy) & phq_9_wynik == 0 ~ poziomy_trudości[1],
      as.character(trudnosci_przez_objawy) == "Not difficult at all" ~ poziomy_trudości[2],
      as.character(trudnosci_przez_objawy) == "Somewhat difficult" ~ poziomy_trudości[3],
      as.character(trudnosci_przez_objawy) == "Very difficult" ~ poziomy_trudości[4],
      as.character(trudnosci_przez_objawy) == "Extremely difficult" ~ poziomy_trudości[5],
      TRUE ~ NA_character_
    ),
    trudnosci_przez_objawy = factor(trudnosci_przez_objawy, levels = poziomy_trudości)
  )
    
dane_gotowe <- dane_ETAP3
saveRDS(dane_gotowe, "data/dane_gotowe_PROJEKT.rds")
    
sum(is.na(dane_ETAP3))
sum(dane_ETAP3)
