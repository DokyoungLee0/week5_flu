# Load libraries
library(tidyverse)

# Load data
dictionary <- read.csv("data_raw/flunet_data_dictionary.csv")

southafrica <- read.csv("data_raw/flunet_south_africa.csv")
str(southafrica)
summary(southafrica)

usa <- read.csv("data_raw/flunet_usa.csv")
str(usa)
summary(usa)

chile <- read.csv("data_raw/flunet_chile.csv")
str(chile)
summary(chile)

australia <- read.csv("data_raw/flunet_australia.csv")
japan <- read.csv("data_raw/flunet_japan.csv")
singapore <- read.csv("data_raw/flunet_singapore.csv")

all <- rbind(southafrica, usa, australia, chile, japan, singapore)

# Data cleaning
southafrica$ISO_WEEKSTARTDATE <- as.Date(southafrica$ISO_WEEKSTARTDATE)
usa$ISO_WEEKSTARTDATE <- as.Date(usa$ISO_WEEKSTARTDATE)

all$ISO_WEEKSTARTDATE <- as.Date(all$ISO_WEEKSTARTDATE)

# When is flu season in each country?
table(southafrica$FLUSEASON)
table(usa$FLUSEASON)

#southafrica$INF_ALL
#southafrica$INF_NEGATIVE
#southafrica$SPEC_RECEIVED_NB

southafrica$INF_ALL_noNA <- ifelse(is.na(southafrica$INF_ALL), 0, southafrica$INF_ALL)
southafrica$INF_NEGATIVE_noNA <- ifelse(is.na(southafrica$INF_NEGATIVE), 0, southafrica$INF_NEGATIVE)

southafrica$INF_ALL_noNA
southafrica$INF_NEGATIVE_noNA

# southafrica$test_positive <- southafrica$INF_ALL / (southafrica$INF_ALL + southafrica$INF_NEGATIVE)
southafrica$test_positive <- southafrica$INF_ALL / southafrica$SPEC_PROCESSED_NB
southafrica$test_positive

sum(is.na(southafrica$SPEC_PROCESSED_NB))
sum(is.na(southafrica$INF_ALL))

sum(is.na(southafrica$SPEC_PROCESSED_NB) >= is.na(southafrica$INF_ALL))

# --- usa
usa$INF_ALL_noNA <- ifelse(is.na(usa$INF_ALL), 0, usa$INF_ALL)
usa$INF_NEGATIVE_noNA <- ifelse(is.na(usa$INF_NEGATIVE), 0, usa$INF_NEGATIVE)

usa$INF_ALL_noNA
usa$INF_NEGATIVE_noNA

usa$test_positive <- usa$INF_ALL / southafrica$SPEC_PROCESSED_NB
usa$test_positive

plot(southafrica$ISO_WEEKSTARTDATE, southafrica$test_positive)

ggplot(southafrica, aes(x = ISO_WEEKSTARTDATE, y = INF_ALL)) +
  geom_line() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed")

ggplot(southafrica, aes(x = ISO_WEEKSTARTDATE, y = test_positive)) +
  geom_line() +
  geom_line(aes(x = ISO_WEEKSTARTDATE, y = test_positive), data = usa) +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed")



ggplot(all, aes(x = ISO_WEEKSTARTDATE, y = INF_ALL)) +
  geom_point() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed") +
  facet_wrap(~ COUNTRY_CODE)

ggplot(all, aes(x = ISO_WEEKSTARTDATE, y = INF_ALL, colour = COUNTRY_CODE, alpha = 0.3)) +
  geom_point() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed") +
  scale_y_continuous(limits = c(0, 10000))




all <- all %>%
  filter(!is.na(INF_ALL))
all <- all %>%
  filter(!is.na(SPEC_PROCESSED_NB)) %>%
  filter(SPEC_PROCESSED_NB > 0) %>%
  filter(SPEC_PROCESSED_NB >= INF_ALL)

all$test_positive <- all$INF_ALL / all$SPEC_PROCESSED_NB

ggplot(all, aes(x = ISO_WEEKSTARTDATE, y = test_positive, colour = COUNTRY_CODE, alpha = 0.3)) +
  geom_point() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed")

ggplot(all, aes(x = ISO_WEEKSTARTDATE, y = test_positive, colour = COUNTRY_CODE)) +
  geom_line() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed")

ggplot(all, aes(x = ISO_WEEKSTARTDATE, y = test_positive, colour = COUNTRY_CODE)) +
  geom_point() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed") +
  facet_wrap(~ COUNTRY_CODE)

ggplot(all, aes(x = ISO_WEEKSTARTDATE, y = test_positive, colour = COUNTRY_CODE)) +
  geom_line() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed") +
  facet_wrap(~ COUNTRY_CODE)

ggplot(subset(all, COUNTRY_CODE == "AUS"), aes(x = ISO_WEEKSTARTDATE, y = test_positive, colour = COUNTRY_CODE)) +
  geom_line() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed") +
  facet_wrap(~ COUNTRY_CODE)

ggplot(subset(all, COUNTRY_CODE %in% c("AUS", "USA")), aes(x = ISO_WEEKSTARTDATE, y = test_positive, colour = COUNTRY_CODE)) +
  geom_line() +
  geom_vline(xintercept = as.Date("2009-01-01"), linetype = "dashed") +
  facet_wrap(~ COUNTRY_CODE)
