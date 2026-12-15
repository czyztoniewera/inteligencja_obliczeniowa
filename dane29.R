library(readxl)
dane29 <- read_excel("Przykład_TSP_29.xlsx")
View(dane29)

d <- as.matrix(dane29[,-1])
d[is.na(d)]=0

#f celu
tour_length <- function(tour, d) {
  
  dlugosc <- 0
  n <- length(tour)
  
  for (i in 1:(n - 1)) {
    dlugosc <- dlugosc + d[tour[i], tour[i + 1]]
  }
  
  return(dlugosc)
}

nearest_neighbor <- function(d, start) {
  
  n <- nrow(d)
  
  #lista odwiedzonych miast
  tour <- c(start)
  
  #miasta nieodwiedzone
  unvisited <- setdiff(1:n, start)
  
  current <- start
  
  while (length(unvisited) > 0) {
    
    #odległości do nieodwiedzonych miast
    distances <- d[current, unvisited]
    
    #wybór najbliższego miasta
    next_city <- unvisited[which.min(distances)]
    
    #dodanie miasta do trasy
    tour <- c(tour, next_city)
    
    #usunięcie odwiedzonego miasta
    unvisited <- setdiff(unvisited, next_city)
    
    current <- next_city
  }
  
  #powrót do miasta początkowego
  tour <- c(tour, start)
  
  return(tour)
}

trasa <- nearest_neighbor(d, 1)
wynik <- tour_length(trasa, d)
wynik

#pomiar czasu rozpoczęcia
czas_start <- Sys.time()

trasa <- nearest_neighbor(d, 1)
czas_koniec <- Sys.time()
wynik <- tour_length(trasa, d)

czas_wykonania <- as.numeric(
  difftime(czas_koniec, czas_start, units = "secs")
)

cat("Trasa:\n")
print(trasa)
cat("\nDługość trasy:", wynik)
cat("\nCzas wykonania:", format(czas_wykonania, scientific = FALSE), "sekund\n")


swap <- function(s, i, j) {
  nowa <- s
  nowa[i] <- s[j]
  nowa[j] <- s[i]
  return(nowa)
}

insert <- function(s, i, j) {
  nowa <- s
  element <- nowa[i]
  nowa <- nowa[-i]
  nowa <- append(nowa, element, after = j - 1)
  return(nowa)
}

invert <- function(s, i, j) {
  nowa <- s
  nowa[i:j] <- rev(nowa[i:j])
  return(nowa)
}

# generator całego sąsiedztwa
generuj_sasiedztwo <- function(s, typ) {
  wynik <- list()
  
  for (i in 1:length(s)) {
    for (j in 1:length(s)) {
      
      if (i < j && typ != "insert") {
        if (typ == "swap") wynik <- append(wynik, list(swap(s, i, j)))
        if (typ == "invert") wynik <- append(wynik, list(invert(s, i, j)))
      }
      
      if (i != j && typ == "insert") {
        wynik <- append(wynik, list(insert(s, i, j)))
      }
    }
  }
  
  return(wynik)
}

# 3. wspinaczka
wspinaczka <- function(s, typ, d) {
  
  repeat {
    sasiedzi <- generuj_sasiedztwo(s, typ)
    
    for (i in 1:length(sasiedzi)) {
      if (tour_length(sasiedzi[[i]], d) < tour_length(s, d)) {
        s <- sasiedzi[[i]]
        break
      }
      
      if (i == length(sasiedzi)) {
        return(s)
      }
    }
  }
}

# 4. implementacja IHC
IHC <- function(k, typ, n, d) {
  
  najlepszy <- NULL
  
  for (i in 1:k) {
    
    s <- sample(1:n)
    wynik <- wspinaczka(s, typ, d)
    
    if (is.null(najlepszy) || tour_length(wynik, d) < tour_length(najlepszy, d)) {
      najlepszy <- wynik
    }
  }
  
  return(najlepszy)
}

# 5. testowanie
set.seed(1)

for (i in 1:5) {
  
  s <- sample(1:29)
  
  print(paste("Start:", i))
  
  print(tour_length(wspinaczka(s, "swap", d), d))
  print(tour_length(wspinaczka(s, "insert", d), d))
  print(tour_length(wspinaczka(s, "invert", d), d))
}

#zadanie 3
#1 implementacja
SA <- function(s, T0, alfa, L, Tmin, d) {
  
  best <- s
  T <- T0
  
  while (T > Tmin) {
    for (i in 1:L) {
      
      i1 <- sample(2:28, 1)
      j <- sample((i1+1):29, 1)
      
      nowa <- invert(s, i1, j)
      delta <- tour_length(nowa, d) - tour_length(s, d)
      
      if (delta <= 0 || runif(1) < exp(-delta/T)) s <- nowa
      
      if (tour_length(s, d) < tour_length(best, d)) best <- s
    }
    
    T <- alfa * T
  }
  
  return(best)
}

# 2
set.seed(1)

s <- sample(1:29)

wynik <- SA(s, 580, 0.99, 200, 0.001, d)

tour_length(wynik, d)