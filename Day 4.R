# Day 4, part 1
#--------------
library(stringr)
library(operators)

is_whole <- function(x) {
  x %% 1 == 0
}

barcodes <- read.table("Day 4.txt", header = FALSE)
barcodes <- as.list(strsplit(barcodes$V1, ""))

instructionCounts <- 0

uniqueValues <- lapply(barcodes, unique)

# if there is only '?' or one value plus '?', instruction count = 1
uniqueValues_flat <- lapply(uniqueValues, str_flatten)
uniqueValues_flat <- as.list(str_remove_all(uniqueValues_flat, "\\?"))

uniqueValues_flat <- str_split(uniqueValues_flat, "")

instructionCounts <- instructionCounts + length(which(lapply(uniqueValues_flat, length) == 1 |
                                                        lapply(uniqueValues_flat, length) == 0))

barcodes <- barcodes[-which(lapply(uniqueValues_flat, length) == 1 |
                              lapply(uniqueValues_flat, length) == 0)]

# for each possible pattern length
maxLength <- max(unlist(lapply(barcodes, length)))

for (l in 2:maxLength) {
  if (length(barcodes) > 0) {

    barcodesToRemove <- c()
    for (b in 1:length(barcodes)) {
      
      currentBarcode <- barcodes[[b]]
      
      # if the number of unique values is greater than l, skip to next
      if (length(unique(currentBarcode[-which(currentBarcode == "?")])) <= l) {
        
        # remove all ? at the start of the barcode
        while(currentBarcode[1]=="?") {
          currentBarcode <- currentBarcode[-1]
        }
        
        # add ? onto end of barcode until divisible by pattern length
        while (is_whole(length(currentBarcode)/l)==FALSE) {
          currentBarcode <- append(currentBarcode, "?")
        }
        # take first l values from barcode
        firstSegment <- currentBarcode[1:l]
        
        # does the first segment match the remaining segments in the barcode
        matches <- c()
        
        for (s in seq(1,length(currentBarcode), by = l)[-1]) {
          nextSegment <- currentBarcode[s:(s+l-1)]
          
          matches <- append(matches,
                            all(firstSegment == nextSegment | firstSegment == "?" | nextSegment == "?"))    
        }
        if (FALSE %in% matches) {
          instructionCounts <- instructionCounts
        } 
        if (FALSE %!in% matches) {
          instructionCounts <- instructionCounts + l
          barcodesToRemove <- append(barcodesToRemove, b)
          print(c(barcodes[[b]], l))
        }   
      }
    }
    if (length(barcodesToRemove) != 0) {
      barcodes <- barcodes[-barcodesToRemove]  
    }
  }
}
instructionCounts
