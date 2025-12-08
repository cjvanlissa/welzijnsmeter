
library(foreign)
library(dplyr)
library(MplusAutomation)
library(lavaan)

data <- read.spss("Welzijnsmeter_SPSS.sav",use.value.labels = FALSE,to.data.frame = TRUE)

#variables
#BELASTING: Scores op de vragen belast1 t/m belast14 moeten worden opgeteld en gedeeld door 70 om een score tussen de 0 en 1 (of om precies te zijn tussen 0,014 en 1) te krijgen (hogere score meer belasting).
#COMPETENTIE: Scores op de vragen sscq1 t/m sscq7 moeten worden opgeteld en gedeeld door 35 om een score tussen de 0 en 1 te krijgen (hogere score meer competentie).
#BOOSHEID: score op other4, gedeeld door 5 levert een score tussen 0,2 en 1 (hogere score meer boosheid).
#BELEMMERING VAN SOCIALE LEVEN: score op steun7, gedeeld door 5 voor een score tussen 0,2 en 1. (hogere score betekent meer belemmering)

# BELASTING                  belast1-belast14
# COMPETENTIE                sscq1-sscq7
# BOOSHEID                   other4
# BELEMMERING SOCIAAL LEVEN  steun7

#exacte replicatie
data %>% mutate_at(vars(starts_with("content")), ~replace(., is.na(.), 0)) -> data # missing coded as 0, might underestimate
data %>% rename(SocLev = steun7, boos = other4) %>%
  rowwise() %>%
  mutate(ediz = sum(belast1,belast2,belast3,belast4,belast5,belast6,belast7,
                    belast8,belast9,belast10,belast11,belast12,belast13),
         compet = sum(sscq1,sscq2,sscq3,sscq4,sscq5,sscq6,sscq7)) %>%
  dplyr::select(c(SocLev,boos,ediz,compet)) -> data.e

#create Mplus syntax for 1-7 classes.
createMixtures(classes=1:7,filename_stem = "LCA_rep", rdata=data.e,
               usevariables = names(data.e),
               ANALYSIS = "STARTS = 100 20; STITERATIONS = 20;",
               OUTPUT = "TECH11 TECH14;")

#run models
runModels(filefilter = "LCA_rep")

#read results
results_rep <- readModels(filefilter = "LCA_rep")

#summary table results comparing solutions
rep_sum <- mixtureSummaryTable(results_rep)
rep_sum
plot(1:7,rep_sum$AIC,bty="n",type = "o",ylim=c(9000,10500))
points(1:7,rep_sum$BIC,bty="n",type = "o",col="blue")

#plots for results
plotMixtures(results_rep[2:5],rawdata = TRUE,alpha_range = c(0, 0.5))
plotMixtureDensities(results_rep$LCA_rep_2_class.out)
plotMixtureDensities(results_rep$LCA_rep_4_class.out)
plotMixtureDensities(results_rep$LCA_rep_5_class.out)


#categorical ####
#create Mplus syntax for 1-7 classes.
createMixtures(classes=1:7,filename_stem = "LCA_crep", rdata=data.e,
               usevariables = names(data.e),
               VARIABLE = "CATEGORICAL = SocLev boos;",
               ANALYSIS = "STARTS = 100 20; STITERATIONS = 20;",
               OUTPUT = "TECH11 TECH14;")

#run models
runModels(filefilter = "LCA_crep")

#read results
results_rep <- readModels(filefilter = "LCA_crep")

#summary table results comparing solutions
rep_sum <- mixtureSummaryTable(results_rep)
rep_sum
plot(1:7,rep_sum$AIC,bty="n",type = "o",ylim=c(8600,9100))
points(1:7,rep_sum$BIC,bty="n",type = "o",add=TRUE,col="blue")

#plots for results (categorische variabelen worden niet meegenomen)
plotMixtures(results_rep[2:5],rawdata = TRUE,alpha_range = c(0, 0.5))


