# Day 3, part 1
#--------------
library(operator.tools)

treeMap <- readLines("Day 3.txt")

squareCounts <- 0

for (i in 1:length(treeMap)) {
  for(j in i:1) {
    
    # for all pairwise comparisons
    if (i == j) {
      next
    }
    
    # convert # to 1
    t1 <- unlist(strsplit(treeMap[j], "")) 
    t2 <- unlist(strsplit(treeMap[i], "")) 
    
    t1[which(t1 == "#")] <- 1
    t2[which(t2 == "#")] <- 1
    
    # find where 1 occurs in the same position in both lines (= 0)
    difference <- as.numeric(t2)-as.numeric(t1)
    
    # if there is more than one matching position
    if (length(which(difference == 0)) > 1) {
      
      # get the distance between the 
      combinations <- combn(which(difference == 0), 2) 
      difference <- diff(combinations)
      
      for (d in difference[1,]) {
        if (d == i-j) {
          squareCounts <- squareCounts + 1
        }
      }
    }
  }
}
squareCounts