# Day 5, part 1
#--------------
library(hash)
library(stringr)
library(gtools)

buttons <- read.table("Day 5 demo.txt", header = FALSE)

bksp <- function(x) {
  if (x != 0 & length(strsplit(as.character(x), "")[[1]]) > 1) {
    x <- strsplit(as.character(x), "")[[1]]
    x <- x[-length(x)]
    x <- as.numeric(str_flatten(x))
    return(x)
  } else if (x == 0 | length(strsplit(as.character(x), "")[[1]]) == 1) {
    x <- 0
    return(x)
  }
}

rules <- list(a = function(x) as.numeric(paste0(x, 9)),
              b = function(x) as.numeric(paste0(x, 7)),
              c = function(x) x*7,
              d = function(x) x*9,
              e = function(x) as.integer(x/3),
              f = function(x) as.numeric(str_replace_all(as.character(x), "0" , "3")),
              g = function(x) as.numeric(str_replace_all(as.character(x), "1" , "9")),
              h = function(x) as.numeric(sprintf("%o", x)),
              i = function(x) bksp(x))

allResults <- c()
pressCount <- 0
display <- 0

repeat {
  for (r in names(rules)) {
    results <- unlist(lapply(display, rules[[r]]))
    
    allResults <- append(allResults, results)
  }
  display <- unique(allResults)
  pressCount <- pressCount + 1
  
  if (pressCount == 3) {
    break
  }
}

sum(unique(allResults))

# Day 5, part 2
#--------------

pressButtons <- function(rules, display) {
  
  allResults <- c()
  
  # Create an empty environment to store numbers that have already been reached.
  previousDisplay <- new.env()
  
  # Store results to do further calculations on.
  displayStore <- c(display)
  
  # For each number in the displayStore.
  i <- 1
  
  while (i <= length(displayStore)) {
    
    currentDisplay <- displayStore[i]
    i <- i + 1
    
    env_key <- as.character(currentDisplay)
    
    # Check whether this number has already been reached.
    # If it has, skip it and move on to the next number.
    if (exists(env_key, envir = previousDisplay, inherits = FALSE)) {
      next
    }
    
    # If a new number is reached, add it to the displayStore.
    assign(env_key, TRUE, envir = previousDisplay)
    
    # Try button on the current number.
    for (r in names(rules)) {
      
      newDisplay <- rules[[r]](currentDisplay)
      
      # Only keep numbers with fewer than 5 digits.
      if (nchar(newDisplay) < 5) {
        allResults <- c(allResults, newDisplay)

        displayStore <- c(displayStore, newDisplay)
      }
    }
  }
  
  # Return unique all unique nummbers reached.
  return(unique(allResults))
}

allResults <- pressButtons(rules, 0)
sum(allResults)