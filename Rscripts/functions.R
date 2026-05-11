################################################################################
# FUNKCJE


################################################################################
# przeliczenie wyników w postaci percentyli na rozkład o szerokości klas 10%
centyle_10 = function(centyle, procenty){
  centyl_0 <- centyle[1]        # zawiera liczb? procent os?b z wynikiem 0%
  # tworzenie wektora centyle_100 zawieraj?cego u?rednione frakcje (jako liczby procent) os?b z wynikami 1%, 2%, ... 100%
  centyle_100 <- c()
  for(i in 2:length(centyle)){
    n <- procenty[i]-procenty[i-1]
    centyle_100 <- c(centyle_100, rep((centyle[i]-centyle[i-1])/n, n))
  }
  
  # tworzenie wektora centyle_by_10 zawieraj?cego frakcje (jako liczby procent) os?b z wynikami 0-10%, 11-20%, ... 91-100% 
  centyle_by_10 <- c()
  p <- 10
  for(i in 1:(100/p)){
    centyle_by_10 <- c(centyle_by_10, sum(centyle_100[((i-1)*p+1):(i*p)]))
  }
  centyle_by_10[1] = centyle_by_10[1] + centyl_0
  
  return(centyle_by_10)
}


################################################################################
# utworzenie rozkładu o szerokości klas 10% na podstawie próbki
wyniki_10 = function(wyniki){
  # tworzenie wektora centyle_by_10 zawieraj?cego frakcje (jako liczby procent) os?b z wynikami 0-10%, 11-20%, ... 91-100% 
  wyniki_by_10 <- rep(0, 10)
  for(i in 1:length(wyniki)){
    n <- ceiling((wyniki[i])/10)
    wyniki_by_10[n] = wyniki_by_10[n] + 1/length(wyniki)
  }
  wyniki_by_10 <- 100*wyniki_by_10
  
  return(wyniki_by_10)
}


check = function(vect, sum_val){
  print(paste0(sum(vect), " == ", sum_val))
}


################################################################################
# inicjacja wykresu
setup_and_gridlines_PL = function(max_procent, kolor_background, kolor_gridlines){
  set.seed(1)
  par(bg = kolor_background)
  par(mfrow=c(1,1))

  plot(1, type="n", xlim = c(-10,100), ylim = c(0,max_procent), asp = 1)
  for(y in seq(5, max_procent, 5)){
    segments(-1, y, 100, y, col = kolor_gridlines)
  }
}


################################################################################
# rysowanie rozkładu w postaci trapezów lub słupków - różne wersje graficzne
trapezy_PL = function(x, y, kolor){
  polygon(c(0, x, 100), c(0, y, 0), col = kolor, border = kolor)
}

trapezy_PL_2 = function(x, y, kolor){
  polygon(c(0, 0, x, 100, 100), c(0, y[1], y, y[length(y)], 0), col = kolor, border = kolor)
}

trapezy_PL_3 = function(x, y, kolor, d = 3){
  xx <- c(0)
  yy <- c(0)
  for(i in 1:length(x)){
    xx <- c(xx, x[i]-d)
    xx <- c(xx, x[i]+d)
    yy <- c(yy, c(y[i], y[i]))
  }
  xx <- c(xx, 100)
  yy <- c(yy, 0)
  
  polygon(xx, yy, col = kolor, border = kolor)
}


slupki = function(x, y, kolor, szer, border_kol = rgb(0, 0, 0)){
  rect(x-szer, 0, x+szer, y, col = kolor, border = border_kol)
}

slupki_2 = function(x, y, kolor, szer, border_kol = rgb(0, 0, 0)){
  rect(x-szer, 0, x+szer, y, col = kolor, border = NA)
}


################################################################################
# rysowanie osi na wykresie
horizontal_axis = function(rozm){
  segments(-1, 0, 100, 0)
  segments(10*(0:10), -1, 10*(0:10), 1)
  for(i in 0:10){
    text(i*10, -2, paste0(i*10,"%"), cex = 0.9*rozm)
  }
  text(50, -7, "Wynik procentowy", cex = rozm)
}

vertical_axis = function(max_procent, rozm){
  segments(0,0,0,max_procent)
  for(i in 1:(max_procent/10)){
    text(-2.5, i*10, procent_strs[i], cex = 0.9*rozm)
  }
  text(-7, 0.5*max_procent, "Procent uczniów w danym przedziale", srt = 90, cex = 0.9*rozm)
}


################################################################################
# rysowanie legendy
legend = function(x_lgr, y_lgr, kolor_border = rgb(0, 0, 0), S){
  leg <- c(x_lgr, y_lgr)         # x_lgr, y_lgr - coordinates of the left top corner of the legend
  rect(leg[1], leg[2]-1.9*S, leg[1]+2*S, leg[2]-1.1*S, col = kolor_CKE, border = kolor_CKE)
  rect(leg[1], leg[2]-0.9*S, leg[1]+2*S, leg[2]-0.1*S, col = kolor_FH, border = kolor_border)
  text(leg[1] + 2*S, leg[2]-S/2, "Foster High", pos = 4, cex = rozm)
  text(leg[1] + 2*S, leg[2] - 1.5*S, "CKE", pos = 4, cex = rozm)
}

