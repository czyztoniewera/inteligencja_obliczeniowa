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
