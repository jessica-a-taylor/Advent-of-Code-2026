# Day 2, part 1
#--------------

program <- read.table("Day 2.txt", header = FALSE)
program <- unlist(strsplit(program$V1, "")) 

lights <- c("r", "o", "y", "g", "b", "v")

distance <- 0
start <- "r"

for (p in program) {
  if (which(lights == p) > which(lights == start)) {
    distance <- distance + (which(lights == p) - which(lights == start))
    start <- p
  }
  else if (which(lights == p) < which(lights == start)) {
   distance <- distance + (length(lights) - which(lights == start) + which(lights == p)) 
   start <- p
  }
  else if (which(lights == p) == which(lights == start)) {
    distance <- distance + 6
    start <- p
  }
}

# Day 2, part 2
#--------------
program_sorted <- sort(factor(program, levels = c("r", "v", "b", "g", "y", "o")))

distance <- 0
start <- "r"

for (p in program_sorted) {
  if (which(lights == p) > which(lights == start)) {
    distance <- distance + (which(lights == p) - which(lights == start))
    start <- p
  }
  else if (which(lights == p) < which(lights == start)) {
    distance <- distance + (length(lights) - which(lights == start) + which(lights == p)) 
    start <- p
  }
  else if (which(lights == p) == which(lights == start)) {
    distance <- distance + 6
    start <- p
  }
}
