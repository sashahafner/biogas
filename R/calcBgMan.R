calcBgMan <- function(
  # Main arguments
  dat,
  comp = NULL,                # Composition of biogas measurement
  xCH4 = NULL,               # Single numeric methane mole fraction, alternative to comp
  temp,                       # Temperature for biogas measurement
  interval = TRUE,            # Indicates if pressure measurements are from time interval only 
  data.struct = 'longcombo',  # long, wide, longcombo
  # Column names 
  id.name = 'id',             # Name of column containing reactor identification code
  time.name = 'time',         # Name of time column 
  pres.name = 'pres',          # Name of column containing headspace pressure measurements
  comp.name = NULL,           # Name of xCH4 column in the data frame
  # Additional arguments 
  pres.resid = NULL,          # Headspace pressure after venting
  temp.init = NULL,           # Initial headspace temperature
  pres.init = NULL,           # Initial headspace pressure
  rh.resid = NULL,            # Relative humidity of gas in headspace 
  rh.resid.init = 1,          # Initial relative humidity of gas in headspace
  headspace = NULL,           # Name of data frame containing headspace volume(s)
  vol.hs.name = 'vol.hs',     # Name of column containing headspace volume data
  absolute = TRUE,            # Unit of measured headspace pressure
  pres.amb = NULL,            # Absolute ambient pressure
  # Calculation method and other settings
  cmethod = 'removed',        # Method for calculating cumulative methane production
  imethod = 'linear',         # Method used for interpolation of xCH4
  extrap = FALSE,
  addt0 = TRUE,
  showt0 = TRUE,
  # Warnings and messages
  std.message = !quiet,
  check = TRUE,
  # Units and standard conditions
  temp.std = getOption('temp.std', as.numeric(NA)),
  pres.std = getOption('pres.std', as.numeric(NA)),
  unit.temp = getOption('unit.temp', 'C'),
  unit.pres = getOption('unit.pres', 'atm'),
  quiet = FALSE
){

  temp.std.missing <- missing(temp.std)
  pres.std.missing <- missing(pres.std)

  # Check arguments
  checkArgClassValue(dat, 'data.frame')
  checkArgClassValue(comp, c('data.frame', 'NULL'))
  checkArgClassValue(xCH4, c('integer', 'numeric', 'NULL'), expected.range = c(0, 1))
  if (!is.null(comp) && !is.null(xCH4)) stop('Provide either comp or xCH4, not both.')
  checkArgClassValue(temp, c('integer', 'numeric', 'character'))
  checkArgClassValue(interval, 'logical')
  checkArgClassValue(data.struct, 'character', expected.values = c('long', 'wide', 'longcombo'))
  checkArgClassValue(id.name, 'character')
  checkArgClassValue(time.name, 'character')
  checkArgClassValue(pres.name, 'character')
  checkArgClassValue(comp.name, c('character', 'NULL'))
  checkArgClassValue(headspace, c('data.frame', 'integer', 'numeric'))
  checkArgClassValue(vol.hs.name, 'character')
  checkArgClassValue(absolute, 'logical')
  checkArgClassValue(pres.amb, c('integer', 'numeric', 'NULL'))
  checkArgClassValue(temp.init, c('integer', 'numeric'))
  checkArgClassValue(pres.init, c('integer', 'numeric'))
  checkArgClassValue(pres.resid, c('integer', 'numeric', 'character'))
  checkArgClassValue(rh.resid.init, c('integer', 'numeric', 'NULL'), expected.range = c(0, 1))
  checkArgClassValue(cmethod, 'character', expected.values = c('removed', 'total'))
  # Skip imethod, checked in interp
  checkArgClassValue(extrap, 'logical')
  checkArgClassValue(addt0, 'logical')
  checkArgClassValue(showt0, 'logical')
  checkArgClassValue(std.message, 'logical')
  checkArgClassValue(check, 'logical')
  checkArgClassValue(temp.std, c('integer', 'numeric'))
  checkArgClassValue(pres.std, c('integer', 'numeric'))
  checkArgClassValue(unit.temp, 'character')
  checkArgClassValue(unit.pres, 'character')

  if(pres.std.missing && !is.na(pres.std)) {
    pres.std <- unitConvert(x = pres.std, unit = getOption('unit.pres', 'atm'), to = unit.pres)
  }
  if(temp.std.missing && !is.na(temp.std)) {
    temp.std <- unitConvert(x = temp.std, unit = getOption('unit.temp', 'C'), to = unit.temp)
  }

  dat <- as.data.frame(dat)
  if (is.data.frame(comp)) comp <- as.data.frame(comp)
  if (is.data.frame(headspace)) headspace <- as.data.frame(headspace)

  # Create logical variable showing whether composition data were included
  have.comp <- TRUE
  if(data.struct == 'longcombo') {
    if(is.null(comp.name) && is.null(xCH4)) {
      have.comp <- FALSE
    }
  } else {
    if(is.null(comp.name) && is.null(xCH4)) {
      stop('comp.name argument needed if data.struct != "longcombo".')
    }
    if(is.null(comp) && is.null(xCH4)) {
      have.comp <- FALSE
    }
  }
  
  # Check for input errors in reactor identification code column
  if(!is.null(id.name) & id.name %in% names(dat)) {
    if(any(is.na(dat[, id.name]))) {
      w <- which(is.na(dat[, id.name]))
      stop('Missing values in id.name column! See rows ', paste(w, collapse = ', '), '.')
    }
  }
  
  # For pressure dat missing values are OK only if they are cumulative (NAs obs can be dropped with no error in cvBg)
  if(!is.null(pres.name)) {
    if(any(is.na(dat[, pres.name])) & interval & data.struct != 'wide') {
      w <- which(is.na(dat[, pres.name]))
      stop('Missing values in pres.name column! See rows ', paste(w, collapse = ', '), '.')
    }
  }
  
  if(!is.null(time.name)) {
    if(any(is.na(dat[, time.name]))) {
      w <- which(is.na(dat[, time.name]))
      stop('Missing values in time.name column! See rows ', paste(w, collapse = ', '), '.')
    }
  }
  
  # Create standardized binary variable that indicates when vBg has been standardized
  standardized <- FALSE

  if(!is.null(xCH4) && is.null(comp.name)) {
    comp.name <- 'xCH4'
  }

  # Data preparation (structuring and sorting)
  # Returns dat as data.struct = 'longcombo'
  dat <- cumBgDataPrep(dat = dat, dat.type = 'pres', dat.name = pres.name,
                       comp.name = comp.name, id.name = id.name, time.name = time.name,
                       data.struct = data.struct, comp = comp,
                       xCH4 = xCH4, have.comp = have.comp,
                       interval = interval, imethod = imethod,
                       headspace = headspace, vol.hs.name = vol.hs.name,
                       extrap = extrap, check = check)
  
  # Temperature was added to dat if single numeric values were provided
  if(!is.null(temp)) {
    if(is.numeric(temp)) {
      dat[, 'temperature'] <- temp
      temp <- 'temperature'
    } 
  }
  
  # For data.struct = 'wide', data and composition names are fixed, added manually in cumBgDataPrep()
  if(data.struct == 'wide') {
    pres.name <- 'pres'
    if(have.comp) {
      comp.name <- 'xCH4'
    }
  }

  # Manometric calculation methods
  # Function needs id, time, and pres and will add columns
  # Note that temperature and pressure units are not converted at all in cumBg (but are in stdVol of course)
  if(!quiet) message('Pressure measurements are', if (absolute) ' ABSOLUTE.' else ' GAUGE.', 
                      ' If this is incorrect, change \'absolute\' argument to ', !absolute, '.')
      
  # Add pres.resid to dat if it isn't already present
  if(is.numeric(pres.resid) | is.integer(pres.resid)) {
    dat$pres.resid <- pres.resid
    pres.resid <- 'pres.resid'
  }
      
  # If absolute != TRUE, calculate absolute pressure and add to dat
  if(!absolute) {
    if(is.null(pres.amb)) stop('Pressure measurements are GAUGE but pres.amb argument was not provided.')
        
    dat[, aa <- paste0(pres.name, '.abs')] <- dat[, pres.name] + pres.amb
    pres.name <- aa
        
    dat[, aa <- paste0(pres.resid, '.abs')] <- dat[, pres.resid] + pres.amb
    pres.resid <- aa
        
    pres.init <- pres.init + pres.amb
  }
      
  # Add residual rh (after pressure measurement and venting)
  if(interval) {
    if(is.null(rh.resid)) {
      dat$rh.resid <- dat[, pres.resid]/dat[, pres.name]
      dat$rh.resid[dat$rh.resid > 1] <- 1
    } else {
      dat$rh.resid <- rh.resid
    }
  }
      
  # Sort to add *previous* residual pressure, rh, and temperature columns
  dat <- dat[order(dat[, id.name], dat[, time.name]), ]
  
  # Standardize total gas volumes and calculate biogas and methane production     
  # Standardized headspace volume before venting
  # Hard-code rh to 1
  vHS <- stdVol(dat[, vol.hs.name], temp = dat[, temp], pres = dat[, pres.name], rh = 1, 
                pres.std = pres.std, temp.std = temp.std, unit.temp = unit.temp, 
                unit.pres = unit.pres, std.message = FALSE, warn = FALSE) 
    
  # Calculate volume of gas in bottle headspace
  if(interval) {
        
    # Add previous residual pressure, residual rh, temperature, and residual xCH4 columns
    for(i in unique(dat[, id.name])) {
      pr <- dat[dat[, id.name]==i, pres.resid]
      tt <- dat[dat[, id.name]==i, temp]
      rhr <- dat[dat[, id.name]==i, 'rh.resid']
      if(have.comp) {
        xr <- dat[dat[, id.name]==i, comp.name]
      }
      dat[dat[, id.name]==i, 'pres.resid.prev'] <- c(pres.init, pr[-length(pr)])
      dat[dat[, id.name]==i, 'rh.resid.prev'] <- c(rh.resid.init, rhr[-length(rhr)])
      dat[dat[, id.name]==i, 'temp.prev'] <- c(temp.init, tt[-length(tt)])
      if(have.comp) {
        dat[dat[, id.name]==i, paste0(comp.name, '.prev')] <- c(0, xr[-length(xr)])
      }
    }
        
    # Standardize residual headspace volume at end of previous interval
    vHSr <- stdVol(dat[, vol.hs.name], temp = dat[, 'temp.prev'], pres = dat$pres.resid.prev, 
                   rh = dat$rh.resid.prev,  pres.std = pres.std, temp.std = temp.std, 
                   unit.temp = unit.temp, unit.pres = unit.pres, std.message = std.message,
                   warn = FALSE)
        
    # Calculate biogas production, vBg
    dat$vBg <- vHS - vHSr
      
    # Calculate methane production, vCH4
    # Method 1  
    if(have.comp) {
      if(cmethod == 'removed') {
        dat$vCH4 <- dat$vBg*dat[, comp.name]
      } else { # Method 2
        dat$vCH4 <- vHS * dat[, comp.name] - vHSr * dat[, paste0(comp.name, '.prev')]
      }
    }
    
  } else {
    # For cumulative data
    # Standardize initial headspace volume
    vHSi <- stdVol(dat[, vol.hs.name], temp = temp.init, pres = pres.init, rh = rh.resid.init,  
                    pres.std = pres.std, temp.std = temp.std, unit.temp = unit.temp, 
                    unit.pres = unit.pres, std.message = std.message, warn = FALSE)
        
        
    # vHSi is original bottle headspace (standardized), assumed to start at first pres.resid 
    # Calculate biogas and methane production. These are actually cumulative volumes, changed below.
    dat$vBg <- vHS - vHSi
    if(have.comp) {
      if(cmethod == 'removed') {
        dat$vCH4 <- dat$vBg * dat[, comp.name]
      } else {
        dat$vCH4 <- vHS * dat[, comp.name]
      }
    }
  }
    
  # Add t0 row if requested
  # Not added if column is not numeric, integer, or difftime (e.g., date/time)
  if(addt0 & !inherits(dat[, time.name], c('numeric', 'integer', 'difftime'))) addt0 <- FALSE
  # Not added if there are already zeroes present!
  if(addt0 & !any(dat[, time.name]==0)) {
    t0 <- data.frame(id = unique(dat[, id.name]), tt = 0, check.names = FALSE)
    names(t0) <- c(id.name, time.name)
    t0[, 'vBg'] <- 0 
    
    # This messy, but needed for calculating vCH4 by diff when this method is used and interval = FALSE
    if(have.comp) {
      t0[, 'vCH4'] <- 0
    }
      
    dat <- rbindf(dat, t0)
  }
    
  # Calculate delta t, cumulative/interval volumes, and rates
  dat <- dat[order(dat[, id.name], dat[, time.name]), ]
  dt  <- calcDeltaT(dat, id.name, time.name, quiet)
  dat <- calcCumVol(dat, id.name, interval, have.comp, cmethod = 'removed')
  dat <- calcRates(dat, dt, have.comp)
    
  # Drop t0 if not requested (whether originally present or added)
  if(!showt0) {
    dat <- dat[dat[, time.name] != 0, ]
  }
    
  # Sort and return results
  dat <- dat[order(dat[, id.name], dat[, time.name]), ]
    
  if(!have.comp) {
    warning('Biogas composition date (\'comp\' argument) not provided so CH4 results will not be returned.')
    #dat <- dat[, ! names(dat) %in% c(comp.name, 'vCH4', 'cvCH4', 'rvCH4')]
  }
    
  if(all(is.na(dt))) {
    dat <- dat[, ! grepl('^rv', names(dat))]
  }
    
  # Drop NAs if they extend to the latest time for a given bottle (based on problem with wide (originally AMPTSII) data, sometimes shorter for some bottles)
  dat <- trimTrailingNAs(dat, id.name, pres.name)
    
  rownames(dat) <- 1:nrow(dat)
  
  # Return results  
  return(dat)
    
} 
