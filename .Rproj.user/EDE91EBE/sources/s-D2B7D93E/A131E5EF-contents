################################################################################
# SKRYPTY
{
  source("Rscripts/functions.R")
  source("Rscripts/design.R")
}


################################################################################
# DANE
{
  procenty_P <- c(0,	2,	4,	7,	9,	11,	13,	15,	17,	20,	22,	24,	26,	28,	30,	33,	35,	37,	39,	41,	43,	46,	48,	50,	52,	54,	57,	59,	61,	63,	65,	67,	70,	72,	74,	76,	78,	80,	83,	85,	87,	89,	91,	93,	96,	98,	100)
  centyle_P <- c(1,	1,	1,	1,	1,	1,	2,	3,	4,	5,	7,	9,	10,	12,	14,	16,	18,	20,	23,	25,	27,	30,	32,	34,	37,	40,	42,	45,	47,	50,	52,	55,	57,	60,	62,	65,	67,	70,	72,	75,	78,	81,	84,	88,	92,	96,	100)

  wyniki_FH_P <- c(37, 43, 43, 54,	57,	59,	59,	59,	60,	63,	63, 63, 70, 70,	72,	74,	74,	74,	76,	78,	78,	78, 78,	83,	83,	83,	84,	85,	85,	85,	87, 87,	89,	91,	91,	91,	91, 91,	91,	91,	93,	93,	93,	93,	96,	96,	96,	96,	96,	96, 96,	96,	98,	98,	98,	98,	98,	98,	98,	98,	100,	100,	100,	100,	100, 100)
}


################################################################################
# FORMATOWANIE DANYCH
{
  centyle_10_P = centyle_10(centyle_P, procenty_P)
  wyniki_10_P = wyniki_10(wyniki_FH_P)
}


################################################################################
# SPRAWDZENIE
{
  check(centyle_10_P, 100)
  check(wyniki_10_P, 100)
}


################################################################################
# TWORZENIE PLIKÓW PNG

png(
  file = "graphs/wyniki_PL_P.png", 
  height=20, 
  width=20, 
  units="in", 
  res=100)
{
  max_procent <- 60
  rozm <- 2
  S <- 5
  
  setup_and_gridlines_PL(max_procent, kolor_background, kolor_gridlines)
  
  trapezy_PL(procenty_10, centyle_10_P, kolor = kolor_CKE)
  #  trapezy_PL_2(procenty_10, centyle_10_P, kolor = kolor_CKE)
  #  trapezy_PL_2(procenty_10, wyniki_10_P, kolor = kolor_FH)
  slupki(procenty_10, wyniki_10_P, kolor = kolor_FH, szer = 5, border_kol = kolor_CKE)
  
  horizontal_axis(rozm)
  vertical_axis(max_procent, rozm)
  
  legend(5, max_procent, kolor_CKE, S)
  
  text(50, max_procent + 2.5, "Matura 2023 - Matematyka - poziom podstawowy", cex = 1.25*rozm)
  
}
dev.off()

