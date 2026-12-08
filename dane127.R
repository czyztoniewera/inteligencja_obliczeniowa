library(readxl)
dane127 <- read_excel("Dane_TSP_127.xlsx")
View(dane127)

d127 <- as.matrix(dane127[,-1])
d127[is.na(d127)]=0

#f celu
tour_length <- function(tour, d127) {
  
  dlugosc <- 0
  n <- length(tour)
  
  for (i in 1:(n - 1)) {
    dlugosc <- dlugosc + d127[tour[i], tour[i + 1]]
  }
  
  return(dlugosc)
}

nearest_neighbor <- function(d127, start) {
  
  n <- nrow(d127)
  
  #lista odwiedzonych miast
  tour <- c(start)
  
  #miasta nieodwiedzone
  unvisited <- setdiff(1:n, start)
  
  current <- start
  
  while (length(unvisited) > 0) {
    
    #odległości do nieodwiedzonych miast
    distances <- d127[current, unvisited]
    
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

trasa <- nearest_neighbor(d127, 1)
wynik <- tour_length(trasa, d127)
wynik

#pomiar czasu rozpoczęcia
czas_start <- Sys.time()

trasa <- nearest_neighbor(d127, 1)
czas_koniec <- Sys.time()
wynik <- tour_length(trasa, d127)

czas_wykonania <- as.numeric(
  difftime(czas_koniec, czas_start, units = "secs")
)

cat("Trasa:\n")
print(trasa)
cat("\n Długość trasy:", wynik)

cat("\n Czas wykonania:", format(czas_wykonania, scientific = FALSE), "sekund\n")
