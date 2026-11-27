#Install Packages
install.packages("readr","dplyr","tibble","tidyr","ggplot2")
.("tibble")
install.packages("tidyr")
install.packages("ggplot2")
library(readr, tibble, tidyverse)
library(readr)
library(dplyr)
##Investigating Ghana's Inflation trens(CPI)

#1.Load and Explore
cpi_raw<-read_delim("CPI_20261125-105442.csv",delim=",", na="..",show_col_types = FALSE)
cpi<- as tibble_(cpi_raw)
list.files()
glimpse(cpi_raw)
dim(cpi_raw)
cpi_raw<-read_delim("CPI_20261125-105442.csv",delim=",", na="..",skip=2,col_names = c("year_raw", "month", "items", "all_sources", "local", "import"),
,show_col_types = FALSE)
head(cpi_raw,5)
cpi_raw<-read_delim("CPI_20261125-105442.csv",delim=",", na="..",skip=3,col_names = c("year_raw" ,"month" ,"items", "all_sources","local","import"),show_col_types=FALSE)
glimpse(cpi_raw)
library(tidyr)
cpi <- cpi_raw[!(cpi_raw$year_raw %in% "Year-on-year inflation (%)") & !is.na(cpi_raw$items), ]
nrow(cpi)
library(tidyr)
cpi <- cpi %>% fill(year_raw, .direction = "down")
cpi <- cpi %>% fill(month, .direction = "down")
head(cpi,3)
cpi <- cpi[!is.na(cpi$items) & !is.na(cpi$all_sources) & grepl("^[0-9]{4}M[0-9]{2}$", cpi$month), ]
cpi <- cpi_raw %>% fill(month, .direction = "down")
head(cpi,6)
cpi <- cpi %>% mutate(month_date = as.Date(paste0(sub("M","-",month),"-01")), year = as.integer(substr(month,1,4)))
head(cpi, 3)
headline <- cpi[cpi$items == "All products", ]
headline[which.max(headline$all_sources), c("month","all_sources")]
headline[which.min(headline$all_sources), c("month","all_sources")]
headline <- cpi[cpi$items == "All products", ]
yearly <- aggregate(all_sources~year,data = headline , FUN = mean) 
head(cpi, 3)
lowest5 <- headline[order(headline$all_sources), c("month","all_sources")]
worst5 <- headline[order(-headline$all_sources), c("month","all_sources")]
head(worst5, 5)

2.##Highest inflation,long run vs short run
exclude <- c("All products","Food","Food and non alcoholic-beverages","Non-food")
cats <- cpi[!cpi$items %in% exclude,]
exclude <- c("All products", "Food", "Food and non-alcoholic beverages", "Non-food")
cats <- cpi[!cpi$items %in% exclude, ]
longrun <- aggregate(all_sources ~ items, data = cats, FUN = mean)
unique(cpi$items)  
##library(readr)
library(dplyr)
library(tidyr)

cpi_raw <- read_delim("CPI_20261125-105442.csv", delim = ",", na = "..", skip = 3,
                      col_names = c("year_raw","month","items","all_sources","local","import"),
                      show_col_types = FALSE)

# Fill month down FIRST, before any filtering
cpi <- cpi_raw %>% fill(month, .direction = "down")
unique(cpi$items)
library(dplyr)
library(tidyr)

cpi <- cpi_raw %>% fill(month, .direction = "down")

cpi <- cpi[cpi$items != "" & !is.na(cpi$all_sources) &
             grepl("^[0-9]{4}M[0-9]{2}$", cpi$month), ]

cpi <- cpi %>%
  mutate(
month = recode(month, "2026MO1"="2026M01", "2O25M12"="2025M12", "2025M13"="2025M09"),
month_date = as.Date(paste0(sub("M","-",month),"-01")),
year = as.integer(substr(month,1,4))
  )
length(unique(cpi$items))
table(cpi$items)
head(cpi_raw, 25)

###Q2.1long Run Average per categories
sort(tapply(cats$all_sources, cats$items, mean, na.rm = TRUE), decreasing = TRUE)
unique(cpi$items)
cpi_raw <- read_delim("CPI_20261125-105442.csv", delim = ",", na = "..", skip = 3,
                      col_names = c("year_raw","month","items","all_sources","local","import"),
                      show_col_types = FALSE)

# Fill month down FIRST, before any filtering
cpi <- cpi_raw %>% fill(month, .direction = "down")
unique(cpi$items)
library(dplyr)
library(tidyr)
nrow(cpi)
library(ggplot2)
ggplot(headline, aes(x = month_date, y = all_sources)) +
  geom_line(color = "steelblue") +
  labs(title = "Headline Inflation in Ghana, 1999–2026",
       x = "Year", y = "Year-on-year inflation (%)") +
  theme_minimal()
headline <- cpi[cpi$items == "All products", ]
names(headline)
library(ggplot2)
ggplot(headline, aes(x = month_date, y = all_sources)) +
  geom_line(color = "steelblue") +
  labs(title = "Headline Inflation in Ghana, 1999–2026",
       x = "Year", y = "Year-on-year inflation (%)") +
  theme_minimal()
###Q2.1long Run Average per categories
cats <- cpi[!cpi$items %in% c("All products","Food","Food and non-alcoholic beverages","Non-food"), ]
recent <- cats[cats$month_date >= as.Date("2021-02-01"), ]
top5_recent <- aggregate(all_sources ~ items, data = recent, FUN = mean)
top5_recent <- top5_recent[order(-top5_recent$all_sources), ]
head(top5_recent, 5)
library(ggplot2)
top5 <- head(top5_recent, 5)
cats <- cpi[!cpi$items %in% c("All products","Food","Food and non-alcoholic beverages","Non-food"), ]
recent <- cats[cats$month_date >= as.Date("2021-02-01"), ]
top5_recent <- aggregate(all_sources ~ items, data = recent, FUN = mean)
top5_recent <- top5_recent[order(-top5_recent$all_sources), ]
head(top5_recent, 5)
top5_recent <- aggregate(all_sources ~ items, data = recent, FUN = mean)
cats <- cpi[!cpi$items %in% c("All products","Food","Food and non-alcoholic beverages","Non-food"), ]
recent <- cats[cats$month_date >= as.Date("2021-02-01"), ]
nrow(recent)
range(cats$month_date, na.rm = TRUE)
nrow(cpi)
unique(cpi$items)[1:20]
cpi <- cpi_raw
cpi <- cpi[!is.na(cpi$all_sources), ]
cpi <- cpi %>% fill(month, .direction = "down") %>% fill(year_raw, .direction = "down")
cpi <- cpi[!is.na(cpi$items) & !is.na(cpi$all_sources), ]
cpi <- cpi[grepl("^[0-9]{4}M[0-9]{2}$", cpi$month), ]
cpi <- cpi %>% mutate(month_date = as.Date(paste0(sub("M","-",month),"-01")), year = as.integer(substr(month,1,4)))
nrow(cpi)
library(dplyr)
library(tidyr)

cpi <- cpi_raw
cpi <- cpi[!is.na(cpi$all_sources), ]
cpi <- fill(cpi, month, .direction = "down")
cpi <- fill(cpi, year_raw, .direction = "down")
cpi <- cpi[!is.na(cpi$items) & !is.na(cpi$all_sources), ]
cpi <- cpi[grepl("^[0-9]{4}M[0-9]{2}$", cpi$month), ]
cpi$month_date <- as.Date(paste0(sub("M","-",cpi$month),"-01"))
cpi$year <- as.integer(substr(cpi$month,1,4))
requireNamespace("tidyr", quietly = TRUE)
cpi <- cpi_raw
cpi <- cpi[!is.na(cpi$all_sources), ]

for (i in 2:nrow(cpi)) {
  if (is.na(cpi$month[i]) || cpi$month[i] == "") cpi$month[i] <- cpi$month[i-1]
}
for (i in 2:nrow(cpi)) {
  if (is.na(cpi$year_raw[i]) || cpi$year_raw[i] == "") cpi$year_raw[i] <- cpi$year_raw[i-1]
}

cpi <- cpi[!is.na(cpi$items) & !is.na(cpi$all_sources), ]
cpi <- cpi[grepl("^[0-9]{4}M[0-9]{2}$", cpi$month), ]
cpi$month_date <- as.Date(paste0(sub("M","-",cpi$month),"-01"))
cpi$year <- as.integer(substr(cpi$month,1,4))

nrow(cpi)
cats <- cpi[!cpi$items %in% c("All products","Food","Food and non-alcoholic beverages","Non-food"), ]
recent <- cats[cats$month_date >= as.Date("2021-02-01"), ]
top5_recent <- aggregate(all_sources ~ items, data = recent, FUN = mean)
top5_recent <- top5_recent[order(-top5_recent$all_sources), ]
head(top5_recent, 5)
head(top5_recent, 5)
##Q3.Product categories with highest and lowest inflation in the latest month 
latest <- cats[cats$month_date == max(cats$month_date, na.rm = TRUE), c("items","all_sources")]
latest <- latest[order(-latest$all_sources), ]
head(latest, 5)
latest <- cats[cats$month_date == max(cats$month_date, na.rm = TRUE), c("items","all_sources")]
latest <- latest[order(-latest$all_sources), ]
head(latest, 5)

##Q4 
headline <- cpi[cpi$items == "All products", ]
li <- headline[!is.na(headline$local) & !is.na(headline$import), ]
li$gap <- li$local - li$import
c(local_higher = sum(li$gap > 0), import_higher = sum(li$gap < 0), avg_gap = mean(li$gap))
max(li$local); li$month[which.max(li$local)]
max(li$import); li$month[which.max(li$import)]
##Q5
headline$decade <- paste0(floor(headline$year/10)*10, "s")
agg <- aggregate(all_sources ~ decade, data = headline, FUN = mean)
agg$share_below_10 <- tapply(headline$all_sources < 10, headline$decade, mean)[agg$decade]
