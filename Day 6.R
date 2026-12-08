# Day 6, part 1
#--------------
library(stringr)

lights <- read.table("Day 6 demo.txt", header = FALSE)

# Resolve all connections
allConnections <- data.frame(L1 = character(),
                             L2 = character())

for (l in lights$V1) {
  oneConnection <- str_match(l, "^([0-9]+)-([0-9]+)$")
    
  if (!is.na(oneConnection[,1])) {
    allConnections <- rbind(allConnections, data.frame(L1 = oneConnection[,2],
                                                       L2 = oneConnection[,3]))
  }
  
  else if (is.na(oneConnection[,1])) {
    otherConnections <- str_match(l, "^([0-9]+)-([0-9]+)(.*)")

    allConnections <- rbind(allConnections, data.frame(L1 = otherConnections[,2],
                                                       L2 = otherConnections[,3]))
    
    L1 <- otherConnections[,2]
    
    otherConnections <- otherConnections[,4]
    otherConnections <- unlist(strsplit(otherConnections, ","))[-1]
    
    for (L2 in otherConnections) {
      allConnections <- rbind(allConnections, data.frame(L1 = L1,
                                                         L2 = L2))
    }
  }
}

removeOuter <- function(allConnections) {
  
  lightCounts <- table(c(allConnections$L1, allConnections$L2))
  
  # Remove connections involving corner lights
  cornerLights <- names(lightCounts[which(lightCounts==2)])
  allConnections <- allConnections[-which(allConnections$L1 %in% cornerLights |
                                            allConnections$L2 %in% cornerLights),]
  
  # Remove connections involving edge lights
  edgeLights <- names(lightCounts[which(lightCounts==3)])
  allConnections <- allConnections[-which(allConnections$L1 %in% edgeLights |
                                            allConnections$L2 %in% edgeLights),]
  
  return(allConnections)
}

while(length(unique(c(allConnections$L1, allConnections$L2))) > 9) {
  allConnections <- removeOuter(allConnections)
  removeOuter(allConnections)
  
  lightCounts <- table(c(allConnections$L1, allConnections$L2))
  centreLight <- names(lightCounts[which(lightCounts==4)])
}
centreLight