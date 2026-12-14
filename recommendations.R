
get_recommendations <- function(ratings_matrix, user_id, top_n = 3) {
  n_users <- nrow(ratings_matrix)
  n_items <- ncol(ratings_matrix)
  docelowy <- ratings_matrix[user_id, ]
  
  podobienstwa <- rep(NA, n_users)
  
  for (i in 1:n_users) {
    if (rownames(ratings_matrix)[i] != user_id) {
      inny <- ratings_matrix[i, ]
      wspolne <- which(is.na(docelowy) == FALSE & is.na(inny) == FALSE)
      
      if (length(wspolne) >= 2) {
        x <- docelowy[wspolne]
        y <- inny[wspolne]
        mianownik_r <- sqrt(sum((x - mean(x))^2) * sum((y - mean(y))^2))
        
        if (mianownik_r > 0) {
          r <- sum((x - mean(x)) * (y - mean(y))) / mianownik_r
          if (r > 0) {
            podobienstwa[i] <- r
          }
        }
      }
    }
  }
  
  predykcje <- c()
  nazwy <- c()
  
  for (p in 1:n_items) {
    if (is.na(docelowy[p])) {
      licznik <- 0
      mianownik <- 0
      
      for (i in 1:n_users) {
        if (is.na(podobienstwa[i]) == FALSE & is.na(ratings_matrix[i, p]) == FALSE) {
          licznik <- licznik + podobienstwa[i] * ratings_matrix[i, p]
          mianownik <- mianownik + podobienstwa[i]
        }
      }
      
      if (mianownik > 0) {
        predykcje <- c(predykcje, licznik / mianownik)
        nazwy <- c(nazwy, colnames(ratings_matrix)[p])
      }
    }
  }
  
  if (length(predykcje) == 0) {
    warning("brak rekomendacji dla uzytkownika")
    return(NULL)
  }
  
  names(predykcje) <- nazwy
  wynik <- predykcje[order(predykcje, decreasing = TRUE)]
  
  if (length(wynik) > top_n) {
    wynik <- wynik[1:top_n]
  }
  
  return(wynik)
}