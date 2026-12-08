library(readxl)
dane48 <- read_excel("Dane_TSP_48.xlsx")
View(dane48)

d48 <- as.matrix(dane48[,-1])
d48[is.na(d48)]=0

#f celu
tour_length <- function(tour, d48) {
  
  dlugosc <- 0
  n <- length(tour)
  
  for (i in 1:(n - 1)) {
    dlugosc <- dlugosc + d48[tour[i], tour[i + 1]]
  }
  
  return(dlugosc)
}

nearest_neighbor <- function(d48, start) {
  
  n <- nrow(d48)
  
  #lista odwiedzonych miast
  tour <- c(start)
  
  #miasta nieodwiedzone
  unvisited <- setdiff(1:n, start)
  
  current <- start
  
  while (length(unvisited) > 0) {
    
    #odległości do nieodwiedzonych miast
    distances <- d48[current, unvisited]
    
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

trasa <- nearest_neighbor(d48, 1)
wynik <- tour_length(trasa, d48)
wynik

#pomiar czasu rozpoczęcia
czas_start <- Sys.time()

trasa <- nearest_neighbor(d48, 1)
czas_koniec <- Sys.time()
wynik <- tour_length(trasa, d48)

czas_wykonania <- as.numeric(
  difftime(czas_koniec, czas_start, units = "secs")
)

cat("Trasa:\n")
print(trasa)
cat("\n Długość trasy:", wynik)

cat("\n Czas wykonania:", format(czas_wykonania, scientific = FALSE), "sekund\n")
