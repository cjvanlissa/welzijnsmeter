# In this file, write the R-code necessary to load your original data file
# (e.g., an SPSS, Excel, or SAS-file), and convert it to a data.frame. Then,
# use the function open_data(your_data_frame) or closed_data(your_data_frame)
# to store the data.

library(worcs)
library(foreign)
library(tidySEM)
library(psych)
library(lavaan)
data <- read.spss("Welzijnsmeter_SPSS.01.sav.aangepast met leeftijd en hercoderingCaspar.sav", to.data.frame = TRUE, use.value.labels = TRUE)
names(data)[grep("^inst_", names(data), perl = TRUE)] <- paste0("inst_", c(
  "GP",
  "Residential_care",
  "Mental_Health_Care_Institute",
  "Hospital",
  "Basic_Mental_Healthcare",
  "Supported_sheltered_living",
  "Addiction_Care",
  "Other"
))
# Calculate age
date <- data$id
date <- sprintf("%f", date)
date <- substr(date, 1, 10)
date <- as.numeric(date)
date <- as.Date(as.POSIXct(date, origin="1970-01-01"))
data$questionnairedate <- date


age <- data[grep("^ager(da|mo|ye)", names(data))]
age <- apply(age, 1, function(i){paste0(i[3], "-", i[2], "-", i[1])})
dob <- as.Date(age)
data$dateofbirth <- dob
data$ager <- as.numeric(difftime(data$questionnairedate, data$dateofbirth, unit="weeks"))/52.25
data[grep("^ager(da|mo|ye)", names(data))] <- NULL
# Remove useless
data[c("id", "versie", "leeftijdpat_cat", "instand", "contentand", "diagnand", "symptand")] <- NULL

# Code missings
tmp <- data[grep("^content\\d", names(data))]
tmp[is.na(tmp)] <- 0
data[grep("^content\\d", names(data))] <- tmp

tmp <- data[grep("^inst_", names(data))]
tmp[is.na(tmp)] <- 0
data[grep("^inst_", names(data))] <- tmp

# Reversecode
names(data) <- tolower(names(data))
revthese <- grep("^\\w+\\d{1,}r$", names(data), value = TRUE)
data[gsub("r$", "", revthese)] <- NULL
names(data)[names(data) %in% revthese] <- gsub("r$", "", names(data)[names(data) %in% revthese])


# Rename
renamz <- list(oldname = names(data), newname = gsub("^([a-z]+)(\\d{1,})$", "\\1_\\2", names(data)))

names(data) <- renamz$newname
names(data)[grep("content_\\d+", names(data))] <- paste0("act_", c("huishoud", "administratie", "sociaal", "emotioneel", "medicijn", "middelen", "NSSI", "anders"))

names(data)[grep("diagn_\\d+", names(data))] <- paste0("diag_", c("depressie",
"man_dep",
"schizo",
"angst",
"borderline",
"middelen",
"psychisch",
"lichamelijk",
"ouderdom",
"anders"))

names(data)[grep("sympt_\\d+", names(data))] <- paste0("symp_", c("zintuig",
"wanen",
"activiteit",
"geheugen",
"gevaarlijk",
"storend",
"omgang",
"anders"))

names(data)[grep("^motiv", names(data))] <- c("mot_liefde", "mot_plicht", "mot_voldoening", "mot_voorkeur", "mot_relatie", "mot_conflict", "mot_nuttig", "mot_geen")

# Type relatie

data$relatie_type <- factor(data$relatie_aangepast, levels = 1:5, labels = c("Partner", "Ouder", "Kind", "Familie", "Anders"))
data[c("relatie", "relatie_aangepast")] <- NULL

# Remove variables
data$duur <- (data$duuryear*12)+data$duurmo
data$comorbidity <- as.integer(substr(data$comorbidity, 1,1))
data$illnesses <- as.integer(substr(data$ilnessesm, 1,1))
data[c("duuryear", "duurmo", "comorbidity_2", "comorbidity_3", "comorbidity_4", "comorbidity_5", "ilnessesm", "relatie_tot", "steun_tot", "belast_tot", "deskundigheid_tot", "vrijheid_tot", "gedachtes_tot", "questionnairedate", "dateofbirth", "agem", "leeftijd_10", "type_mantelzorger", "medemens", "supporter", "lonely", "entrapped")] <- NULL

closed_data(data)


# Retest data -------------------------------------------------------------

data2 <- read.spss("Recovered data 1-9-2022.sav", to.data.frame = TRUE, use.value.labels = TRUE)
names(data2) <- tolower(names(data2))

names(data2)[grep("^inst_", names(data2), perl = TRUE)] <- paste0("inst_", c(
  "GP",
  "Residential_care",
  "Mental_Health_Care_Institute",
  "Hospital",
  "Basic_Mental_Healthcare",
  "Supported_sheltered_living",
  "Addiction_Care",
  "Other"
))

data2$instand[grepl("020", data2$instand) & grepl("psychiatrie", data2$instand, ignore.case = TRUE)]

data2$idnum <- gsub(".{0,}(\\d{6}).*", "\\1", data2$instand)

# Remove duplicated 020
#data2<- data2[!duplicated(data2$idnum), ]
data2$occasion <- as.integer(grepl("^440", data2$idnum))+1
data2$idnum <- substr(data2$idnum, 4, 6)
data2$idnum <- as.integer(factor(data2$idnum))
table(data2$idnum)
# tmp <- data2[data2$idnum %in% c("020"), ]
# Calculate age

age <- data2[grep("^ager(da|mo|ye)", names(data2))]
age <- apply(age, 1, function(i){paste0(i[3], "-", i[2], "-", i[1])})
dob <- as.Date(age)
data2$dateofbirth <- dob
data2$ager <- as.numeric(difftime(Sys.Date(), data2$dateofbirth, unit="weeks"))/52.25
data2[grep("^ager(da|mo|ye)", names(data2))] <- NULL
pss2date <- function(x) as.Date(x/86400, origin = "1582-10-14")
data2$datum_invullen <- pss2date(data2$datum_invullen)
dates <- data2[, c("datum_invullen", "occasion", "idnum")]
dates <- reshape(dates, v.names = "datum_invullen", timevar = "occasion", idvar = "idnum", direction = "wide")
dates$dif <- dates$datum_invullen.2 - dates$datum_invullen.1
writeLines(as.character(dates$dif), "date_difs.txt")
mean(abs(dates$dif), na.rm = T)
range(abs(dates$dif), na.rm = T)

# Remove useless
data2[c("id", "versie", "leeftijdpat_cat", "instand", "contentand", "diagnand", "symptand")] <- NULL

# Code missings
tmp <- data2[grep("^content\\d", names(data2))]
tmp[is.na(tmp)] <- 0
data2[grep("^content\\d", names(data2))] <- tmp

tmp <- data2[grep("^motiv\\d", names(data2))]
tmp[is.na(tmp)] <- 0
data2[grep("^motiv\\d", names(data2))] <- tmp

tmp <- data2[grep("^inst_", names(data2))]
tmp[is.na(tmp)] <- 0
data2[grep("^inst_", names(data2))] <- tmp

tmp <- data2[grep("^diagn\\d", names(data2))]
tmp[is.na(tmp)] <- 0
data2[grep("^diagn\\d", names(data2))] <- tmp

tmp <- data2[grep("^sympt\\d", names(data2))]
tmp[is.na(tmp)] <- 0
data2[grep("^sympt\\d", names(data2))] <- tmp

# Reversecode
revthese <- gsub("r$", "", revthese)
#names(data)[names(data) %in% revthese] <- gsub("r$", "", names(data)[names(data) %in% revthese])
data2[revthese] <- lapply(data2[revthese], function(x){
  (max(x)+1) - x
})

# Rename
renamz <- list(oldname = names(data2), newname = gsub("^([a-z]+)(\\d{1,})$", "\\1_\\2", names(data2)))

names(data2) <- renamz$newname
names(data2)[grep("content_\\d+", names(data2))] <- paste0("act_", c("huishoud", "administratie", "sociaal", "emotioneel", "medicijn", "middelen", "NSSI", "anders"))

names(data2)[grep("diagn_\\d+", names(data2))] <- paste0("diag_", c("depressie",
                                                                    "man_dep",
                                                                    "schizo",
                                                                    "angst",
                                                                    "borderline",
                                                                    "middelen",
                                                                    "psychisch",
                                                                    "lichamelijk",
                                                                    "ouderdom",
                                                                    "anders"))

names(data2)[grep("sympt_\\d+", names(data2))] <- paste0("symp_", c("zintuig",
                                                                    "wanen",
                                                                    "activiteit",
                                                                    "geheugen",
                                                                    "gevaarlijk",
                                                                    "storend",
                                                                    "omgang",
                                                                    "anders"))

names(data2)[grep("^motiv", names(data2))] <- c("mot_liefde", "mot_plicht", "mot_voldoening", "mot_voorkeur", "mot_relatie", "mot_conflict", "mot_nuttig", "mot_geen")

# Type relatie
data2$relatie_type <- factor(trimws(data2$relatie), levels = c("(schoon) zus / broer", "ander familielid", "kind", "ouder", "partner"),
                             labels = c("Familie", "Familie", "Kind", "Ouder",
                                          "Partner"))
data2[c("relatie", "relatie_aangepast")] <- NULL

# Remove variables
data2$duur <- (data2$duuryear*12)+data2$duurmo

data2[c("duuryear", "duurmo", "comorbidity_2", "comorbidity_3", "comorbidity_4", "comorbidity_5", "ilnessesm", "relatie_tot", "steun_tot", "belast_tot", "deskundigheid_tot", "vrijheid_tot", "gedachtes_tot", "questionnairedate", "dateofbirth", "agem", "leeftijd_10", "type_mantelzorger", "medemens", "supporter", "lonely", "entrapped", "ipadres", "v_121", "v_122", "IPadres", "datum", "datum_invullen")] <- NULL

data2[names(data2)[sapply(data2, function(i)length(unique(i))) == 1]] <- NULL
closed_data(data2)
