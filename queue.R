
simulate_queue <- function(customers, number_of_servers, priority_queue = FALSE) {
  n <- nrow(customers)
  
  wynik <- customers[, c("id", "arrival", "duration", "priority")]
  wynik$server <- 0
  wynik$start <- 0
  wynik$end <- 0
  wynik$waiting <- 0
  
  wolny_od <- rep(0, number_of_servers)
  
  for (k in 1:n) {
    nieobsluzeni <- which(wynik$server == 0)
    
    czas_serwera <- min(wolny_od)
    czas_klienta <- min(wynik$arrival[nieobsluzeni])
    t <- max(czas_serwera, czas_klienta)
    
    for (i in 1:number_of_servers) {
      if (wolny_od[i] <= t) {
        s <- i
        break
      }
    }
    
    kandydaci <- which(wynik$server == 0 & wynik$arrival <= t)
    klient <- kandydaci[1]
    
    for (i in kandydaci) {
      if (priority_queue == TRUE) {
        if (wynik$priority[i] > wynik$priority[klient]) {
          klient <- i
        } else if (wynik$priority[i] == wynik$priority[klient] & wynik$arrival[i] < wynik$arrival[klient]) {
          klient <- i
        }
      } else {
        if (wynik$arrival[i] < wynik$arrival[klient]) {
          klient <- i
        }
      }
    }
    
    wynik$server[klient] <- s
    wynik$start[klient] <- t
    wynik$end[klient] <- t + wynik$duration[klient] - 1
    wynik$waiting[klient] <- t - wynik$arrival[klient]
    
    wolny_od[s] <- wynik$end[klient] + 1
  }
  
  return(wynik)
}

visualize_queue <- function(q, col1 = "steelblue1", col2 = "steelblue4", col3 = "lightgray") {
  n <- nrow(q)
  max_t <- max(q$end)
  
  q <- q[order(q$arrival), ]
  
  plot(0, 1, type = "n",
       xlim = c(0, max_t),
       ylim = c(1, n),
       xlab = "time",
       ylab = "client")
  
  abline(v = 0:max_t, col = col3)
  abline(h = 1:n, col = col3)
  
  for (i in 1:n) {
    lines(c(q$start[i], q$end[i]), c(i, i), col = col1, lwd = 6)
    lines(c(q$arrival[i], q$end[i]), c(i, i), col = col2, lwd = 1.5)
  }
}