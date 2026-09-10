####################################
# Reading and visualising the data #
####################################

portland <- read.csv("data/portland.csv")
site <- read.csv("data/siteinfo.csv")
portland <- merge(portland, site, by = "curbid")
portland <- portland[portland$watershed != "Columbia Slough", ]
# Removing duplicate spring measurements from some sites
portland <- portland[!(portland$synoptic_event == "4a" & portland$watershed == "Willamette"), ]
# Removing a site with no tree canopy cover
portland <- portland[portland$curbid != 4084, ]
portland <- portland[portland$do_pctsat < 180, ]

# Dividing the data to Fanno Creek and the rest.

fanno <- portland %>% filter(watershed == "Fanno Creek")
rest <- portland %>% filter(watershed !=  "Fanno Creek")

portland$capital_season <- as.factor(portland$season)
levels(portland$capital_season) <- c("Fall", "Spring", "Summer", "Winter")
portland$target <- ifelse(portland$watershed == "Fanno Creek", "Target", "Source")
