install.packages("plotly")
library(ggplot2)
library(plotly)

dane_lab6 <- readRDS("data/dane_gotowe_PROJEKT.rds")

# R colors - przydatne do kolorów wykresów
# plotly.com/R - biblioteka wykresów z własną skłądnią (Nie pobieraj! bo chcą piniendzy)
# R.bootcamp.netlify

ggplot2(data = dane_lab6, aes(x=wiek, y=wyksztalcenie))

# dodajemy nowy wymiar jeżeli to dajemy do aes 
fill # wypełnienie, możemy usatwić od jakiejś zmiennej dzięki temu np. czy była promocja lub nie będzie w dwóch 
# różnych kolorach; może być też kolor np blue czy coś 
size # rozmiar
color / col # wiadomo lol
shape # kształt

ggplot(data = dane_lab6, aes(x=plec, y=wiek)) + 
          geom_point()

xlim(0,10) # ograniczenie osi x
ylim(0,10) # ograniczenie osi y
xlab("teskt") # etykiety dla osi x
ylab("teskt") # etykiety dla osi y
ggtitle("teskt") # tytuł wykresu
theme_sth # motywy wykresów
ggsave() # (funkcja) można zapisać wykres

geom_smooth(method = "lm", se = T) # se = T to będzie widoczny przedział ufności (F to nie)
theme(legend.position = c(0.08, 0.87)) # umiejscowienie legendy zgodnie z podanymi współrzędnymi

geom_histogram(bins=12) # myślę, że wiadomo o co chodzi; bins to liczba słupków
binwidth # szerokość słupka

geom_density() # wykres gęstości (oszacowany histogram); w środku też może być fill ale nie musi
alpha # przezroczystość

geom_bar() # wyliczony przez R; tylko dla zmiennej jakościowej / kategorycznej !!!
geom_col() # wyliczasz sam, mogą być procenty, cokolwiek 

facet_wrap( ~ zmienna) # bierze wartości (jeżeli binarna to 0-1, tak/nie itp.) i tworzy miniwykresy dla każdej z nich
facet_wrap(zmienna ~ zmienna) # jedna w zależności od drugiej w sensie wszystkie kombinacje dla np. dni tygodnia i co 
# jest jak jest promocja

geom_boxplot() # wykres pudełkowy; min, q1, mediana, q3, max + outliery z każdej strony; do porówania grup według jakichś kategorii
coord_flip() # odwaraca koordy (osie)
