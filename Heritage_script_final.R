# load packages
library(stringr) #common string operations
library(xml2)    #XML parsing
library(maps)    #Drawing Geographical Maps
library(bitops)  #bitwise operations on integers
library(RCurl)   #HTTP requests to fetch URLs
library(rvest)   #html parser

#read html and table
heritage_parsed <- read_html("http://en.wikipedia.org/wiki/List_of_World_Heritage_in_Danger", encoding = "UTF-8")
tables <- html_table(heritage_parsed, fill = TRUE)

#check tables, select the ones of interest, view
danger_table <- danger_table <- tables[[2]]
names(danger_table)

#keep selected tables, rename column names, view
danger_table <- danger_table[, c(1,3,4,6,7,8)]
colnames(danger_table) <- c("name", "locn", "crit", "yins", "yend", "reason")
danger_table$name[1:3]

#3 go to crit column, if string = Natural, replace with nat otherwise cult, view
danger_table$crit <- ifelse(str_detect(danger_table$crit, "Natural") == TRUE, "nat", "cult")
danger_table$crit[1:3]

#clean up year columns
danger_table$yins <- as.numeric(danger_table$yins)
danger_table$yins[1:4]

yend_clean <- str_extract_all(danger_table$yend, "^\\d{4}")
danger_table$yend <- as.numeric(yend_clean)
danger_table$yend[1:20]

#extract long and lat from locn column, delete locn and add two new x y coordinates, view
reg_y <- "[/][ -]*[[:digit:]]*[.]*[[:digit:]]*[;]"
reg_x <- "[;][ -]*[[:digit:]]*[.]*[[:digit:]]*"
y_coords <- str_extract(danger_table$locn, reg_y)
y_coords <- as.numeric(str_sub(y_coords, 3, -2))
danger_table$y_coords <- y_coords
x_coords <- str_extract(danger_table$locn, reg_x)
x_coords <- as.numeric(str_sub(x_coords, 3, -1))
danger_table$x_coords <- x_coords
danger_table$locn <- NULL
round(danger_table$y_coords, 2)[1:3]
round(danger_table$x_coords, 2)[1:3]

#check table
dim(danger_table)
head(danger_table)

#simple map
pch <- ifelse(danger_table$crit == "nat", 19, 2)
map("world", col = "darkgrey", lwd = 0.5, mar = c(0.1, 0.1, 0.1, 0.1))
points(danger_table$x_coords, danger_table$y_coords, pch = pch)
box()