# Day 1, part 1
#--------------

# Identify three most common IDs

ID_list <- read.table("Day 1.1.txt")
mostCommon <- sort(table(ID_list))[(length(table(ID_list))-2):length(table(ID_list))]

# 245*857*198

# Day 1, part 2
#--------------

# Identify three least common IDs

leastCommon <- (sort(table(ID_list)))[c(1:3)]

# 294*928*628
