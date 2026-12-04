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
      
      # get the distance between the positions
      combinations <- combn(which(difference == 0), 2) 
      difference <- diff(combinations)
      
      # if the distance is equal to the number of lines separated
      for (d in difference[1,]) {
        if (d == i-j) {
          # + 1 to squareCounts
          squareCounts <- squareCounts + 1
        }
      }
    }
  }
}
squareCounts

# Day 3, part 1
#--------------
library(foreach)

treeMap_mat <- unlist(strsplit(treeMap, "")) 
treeMap_mat <- matrix(treeMap_mat, 
                      nrow = length(strsplit(treeMap, "")[[1]]),
                      byrow = TRUE)

rotatedSquareCounts <- 0

for (row in 1:(nrow(treeMap_mat)-1)) {
  for (col in 1:(ncol(treeMap_mat)-1)) {
    if (treeMap_mat[row,col]=="#") { # this is the top tree
      
      # search for trees in next row
      for (nextRow in (row+1):nrow(treeMap_mat)) {
        for (nextCol in (col+1):ncol(treeMap_mat)) {
          if (treeMap_mat[nextRow,nextCol]=="#") { # this is the right-hand tree
            
            # find the distance between this and the top tree
            distance_row <- nextRow-row
            distance_col <- nextCol-col
            
            if (col-distance_row > 0 & nextRow+distance_col <= nrow(treeMap_mat)) {
              
              # search for left-hand tree
              leftTree <- treeMap_mat[(row+distance_col),(col-distance_row)]
              
              # search for bottom tree
              bottomTree <- treeMap_mat[(nextRow+distance_col),(nextCol-distance_row)]
              
              if  (leftTree == "#" & bottomTree == "#") {
                rotatedSquareCounts <- rotatedSquareCounts + 1
              }
            }
          }
        }
      }
    }
  }
}

rotatedSquareCounts

squareCounts + rotatedSquareCounts