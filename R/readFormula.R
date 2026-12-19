# Modified: 4 April 2016 SDH
# Note: not vectorized. calcCOD works around this.

readFormula <-
function(
  form,
  elements = NULL,        # Set of elements returned, all others ignored, e.g., c('C', 'H', 'N', 'O')
  min.elements = NULL,    # Minimum set of elements, will return error if these at least are not included
  cdigits = 6,
  value = 'numeric'       # Type of output, 'numeric' for named vector, 'shortform' for shortened formula
  ) {

  form.orig <- form

  # Remove spaces
  form <- gsub(' ', '', form)
  if (!nzchar(form)) stop('Empty chemical formula.')

  all.lower <- !grepl('[A-Z]', form)
  n <- nchar(form)
  pos <- 1L

  readNum <- function() {
    sub <- substring(form, pos)
    m <- regexpr('^[0-9]*\\.[0-9]+|^[0-9]+', sub)
    if (m == 1L) {
      len <- attr(m, 'match.length')
      val <- as.numeric(substring(form, pos, pos + len - 1L))
      pos <<- pos + len
      return(val)
    }
    return(1)
  }

  addCount <- function(counts, elem, cnt) {
    if (elem %in% names(counts)) {
      counts[elem] <- counts[elem] + cnt
    } else {
      counts[elem] <- cnt
    }
    counts
  }

  # Optional leading stoichiometric coefficient
  lead.mult <- readNum()

  # Stack-based parser supporting arbitrary nested parentheses
  stack <- list(numeric(0))
  while (pos <= n) {
    ch <- substring(form, pos, pos)
    if (ch == '(') {
      pos <- pos + 1L
      stack[[length(stack) + 1L]] <- numeric(0)
    } else if (ch == ')') {
      if (length(stack) == 1L) {
        stop('Unmatched closing parenthesis in formula: ', form.orig)
      }
      pos <- pos + 1L
      mult <- readNum()
      top <- stack[[length(stack)]] * mult
      stack <- stack[-length(stack)]
      cur <- stack[[length(stack)]]
      for (el in names(top)) {
        cur <- addCount(cur, el, top[[el]])
      }
      stack[[length(stack)]] <- cur
    } else if ((all.lower && grepl('^[a-z]$', ch)) || (!all.lower && grepl('^[A-Z]$', ch))) {
      sub <- substring(form, pos)
      pat <- if (all.lower) '^[a-z]' else '^[A-Z][a-z]*'
      m <- regexpr(pat, sub)
      len <- attr(m, 'match.length')
      elem <- substring(form, pos, pos + len - 1L)
      pos <- pos + len
      cnt <- readNum()
      cur <- stack[[length(stack)]]
      stack[[length(stack)]] <- addCount(cur, elem, cnt)
    } else {
      stop('Unexpected character "', ch, '" in formula: ', form.orig)
    }
  }

  if (length(stack) != 1L) {
    stop('Unmatched opening parenthesis in formula: ', form.orig)
  }

  cc <- stack[[1L]] * lead.mult
  if (length(cc) == 0L) {
    stop('No elements found in formula: ', form.orig)
  }

  # Sort out elements to return
  if (is.null(elements)) elements <- unique(names(cc))
  fc <- numeric(length(elements))
  names(fc) <- elements

  for (el in intersect(elements, names(cc))) {
    fc[el] <- cc[[el]]
  }

  # Simplify form based on fc (for output only)
  fc.pos <- fc[fc > 0]
  if (length(fc.pos) > 0L) {
    vals <- signif(fc.pos / min(fc.pos), cdigits)
    val.txt <- vapply(vals, function(v) {
      if (v == 1) '' else gsub(' ', '', format(v, scientific = FALSE))
    }, character(1))
    form <- paste0(names(fc.pos), val.txt, collapse = '')
  } else {
    form <- ''
  }
  
  # Check for minimum set of elements
  if(!is.null(min.elements)) if(any(!min.elements %in% names(fc)) | any(fc[min.elements] == 0)) stop('Minimum elements required are ', min.elements, ' (from min.elements argument), but form is ', form.orig, ', interpreted as ', form)

  if(value == 'numeric') return(fc)
  if(value == 'shortform') as.vector(form)

}
