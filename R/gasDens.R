# Calculate pure gas density for gravimetric and GD methods
# S. Hafner

gasDens <- function(
  comp = NULL,
  xCH4 = 0,
  xCO2 = 0,
  xN2 = 0,
  xO2 = 0,
  xAr = 0,
  xH2O = 0,
  value = 'dens'
) {

  if (!is.null(comp)) {
    rat <- getGasRats(comp)
  } else {
    rat <- c(CH4 = xCH4, CO2 = xCO2, N2 = xN2, O2 = xO2, Ar = xAr, H2O = xH2O)
  }

  vol <- molVolMix(rat)
  mass <- molMassMix(rat)
  dens <- mass/vol
  
  if (value == 'dens') return(dens)
  if (value == 'all') return(c(dens = dens, mol.vol = vol, mol.mass = mass))

}

molVolMix <- function(rat) {
  return(sum(rat * vol.mol[names(rat)])/sum(rat))
}

molMassMix <- function(rat) {
  return(sum(rat * molMass(names(rat)))/sum(rat))
}

# Get ratio of gases from e.g. 50N2:20CO2:30CH4
# Returns named vector
getGasRats <- function(comp) {
  comps <- trimws(strsplit(comp, ':')[[1]])
  num.txt <- sub('[A-Za-z].*$', '', comps)
  gas.names <- sub('^[^A-Za-z]*', '', comps)
  num.txt[!nzchar(num.txt)] <- '1'
  rat <- as.numeric(num.txt)
  if (any(is.na(rat)) || any(!nzchar(gas.names))) {
    stop('Could not parse gas composition string: ', comp)
  }
  rat <- rat / sum(rat)
  names(rat) <- gas.names
  return(rat)
}

