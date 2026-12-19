# Estimate air density

airDens <- function(
  temp,
  pres,
  rh = 0,
  unit.temp = getOption('unit.temp', 'C'),
  unit.pres = getOption('unit.pres', 'atm'),
  xdryair = c(N2 = 0.7810, O2 = 0.2095, Ar = 0.0092, CO2 = 0.0003), # From Table 2 in Lemmon et al. 2000
  tp.message = TRUE
) {

  # Check arguments
  checkArgClassValue(temp, c('integer', 'numeric'))
  checkArgClassValue(pres, c('integer', 'numeric'))
  checkArgClassValue(rh, c('integer', 'numeric'), expected.range = c(0, 1))
  checkArgClassValue(unit.temp, 'character')
  checkArgClassValue(unit.pres, 'character')
  checkArgClassValue(xdryair, c('integer', 'numeric'))
  checkArgClassValue(tp.message, 'logical')

  pres.pa <- unitConvert(x = pres, unit = unit.pres, to = 'Pa')
  temp.k <- unitConvert(x = temp, unit = unit.temp, to = 'K')

  if(tp.message) message('You specified an air pressure of ', pres, ' ', unit.pres, ' and temperature of ', temp, ' ', unit.temp, '.')

  # Water vapor pressure
  pH2O <- rh*watVap(temp.k = temp.k, pres.pa = pres.pa)
  xH2O <- pH2O / pres.pa

  xair <- c((1 - xH2O) * xdryair, H2O = xH2O)

  # Density at 273.15 K and 1 atm
  xco2 <- if ('CO2' %in% names(xair)) xair[['CO2']] else 0
  dens.std <- gasDens(xN2 = xair[['N2']], xO2 = xair[['O2']], xAr = xair[['Ar']], xCO2 = xco2, xH2O = xair[['H2O']])

  # Density at specified temperature and pressure
  dens <- 273.15 / temp.k * pres.pa / 101325 * dens.std

  return(dens)

}


