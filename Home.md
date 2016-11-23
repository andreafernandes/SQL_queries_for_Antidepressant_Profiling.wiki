
### Start of Linear Determinant Analysis. 

```{r setup, echo = FALSE, results = "hide", warning= FALSE}
# Setup and Loading Data
# loading libraries and loading dataset

rm(list=ls())
gc()

# for toc
#http://rmarkdown.rstudio.com/html_document_format.html

suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tidyr))
suppressPackageStartupMessages(library(lubridate))
suppressPackageStartupMessages(library(ggplot2))
suppressPackageStartupMessages(library(rmarkdown))
suppressPackageStartupMessages(library(knitr))
suppressPackageStartupMessages(library(markdown))
#suppressPackageStartupMessages(library(stargazer))
suppressPackageStartupMessages(library(gmodels))
suppressPackageStartupMessages(library(GGally))


load("/Users/andreafernandes/Desktop/Google Drive/2_Research/PhD work/PhD work/Phase_3_Data_Analysis/Antidepressant_Predictors/Data/Part_4_Data_analysis_Predicting/ad_new_features.Rdata")

setwd("/Users/andreafernandes/Desktop/Google Drive/2_Research/PhD work/PhD work/Phase_3_Data_Analysis/Antidepressant_Predictors/Data/Part_5_Data_analysis_LDA_Prediction/")
```




```{r, echo=FALSE, results = "hide", warning = FALSE}
# Perusing through the data. 
names(ad_new_features)
```

--------------------------------------------------------------------------------

### Identifying the most common monotherapy AD user groups

```{r Monotherapy_user_groups, echo=FALSE}
# weird amendment to the summarise function. for some reason we need to use
# summarise_ instead of summarise and ~ before each function
# https://groups.google.com/forum/#!msg/manipulatr/63hAJ-OsSVQ/-ikVYcLuAwAJ
ad_new_features %>% filter(Type.of.user == "Single") %>% 
          gather(Antidepressant, Flag, TCA_AmitriptylineFlag:MirtazapineFlag) %>% 
          filter(Flag == 1) %>%
          group_by(Antidepressant) %>%
          summarise_(count = ~n()) %>% 
          arrange(desc(count)) %>% 
          data.frame() %>% kable(align = "l")

# |Antidepressant              |count |
# |:---------------------------|:-----|
# |SSRI_SERTRALINEFlag         |360   |
# |MirtazapineFlag             |305   |
# |SSRI_CITALOPRAMFlag         |213   |
# |SSRI_FLUOXETINEFlag         |200   |
# |OTHERAD_VENLAFAXINEFlag     |143   |
# |SSRI_ESCITALOPRAMFlag       |52    |
# |SNRI_DOLUXETINEFlag         |43    |
# |SSRI_PAROXETINEFlag         |28    |
# |TCA_AmitriptylineFlag       |19    |
# |TCA_DOSULEPINFlag           |12    |
# |OTHERAD_BUPROPIONFlag       |9     |
# |TCA_CLOMIPRAMINEFlag        |8     |
# |TCA_LOFEPRAMINEFlag         |6     |
# |REVERSEMAOI_MOCLOBEMIDEFlag |4     |
# |TCA_NORTRIPTYLINEFlag       |4     |
# |OTHERAD_AGOMELATINFlag      |3     |
# |OtherAD_TrazodoneFlag       |3     |
# |MAOI_PHENELZINEFlag         |2     |
# |SNRI_REBOXETINEFlag         |2     |
# |TCA_IMIPRAMINEFlag          |2     |
# |MAOI_TRANYLCYPROMAINEFlag   |1     |
# |SSRI_FLUVOXAMINEFlag        |1     |
# |TCA_DOXEPINFlag             |1     |


#### Common single use antidepressants groups to analyse will be:

#       - Sertraline, 
#       - Mirtazapine, 
#       - Citalopram, 
#       - Fluoxetine, 
#       - Venlafaxine, 
#       - Escitalopram, 
#       - Duloxetine and 
#       - Other Single 
```


--------------------------------------------------------------------------------

#### Starting LDA analysis with Two Single Antidepressants: Mirtazapine and Fluoxetine

```{r defining classes, echo = FALSE, results="hide"}
ad_new_features_common_single_classes <- ad_new_features %>% 
                    filter(Type.of.user == "Single") %>%
                    mutate(Antidepressant_numeric =
                            ifelse(SSRI_SERTRALINEFlag == 1, "Sert", 
                             ifelse(MirtazapineFlag == 1, "Mirt", 
                             ifelse(SSRI_CITALOPRAMFlag == 1, "Cital",
                             ifelse(SSRI_FLUOXETINEFlag == 1, "Fluox",
                             ifelse(OTHERAD_VENLAFAXINEFlag == 1, "Venla", 
                             ifelse(SSRI_ESCITALOPRAMFlag == 1, "Escital",
                             ifelse(SNRI_DOLUXETINEFlag == 1, "Dolux", 
                             "Other"))))))))
```

```{r, echo = FALSE, results = "hide"}
# head(ad_new_features_single)
# table(ad_new_features_single$Antidepressant_numeric)
# table(ad_new_features_single$marital_status)
# (ad_new_features_single$AppetitePast)
```


```{r defining classes_test run, echo = TRUE, results="hide", message=FALSE, warning = FALSE}
ad_new_features_single_test <- ad_new_features %>% 
                    filter(Type.of.user == "Single") %>%
                    mutate(Antidepressant_numeric =
                            ifelse(MirtazapineFlag     == 1, "Mirt",
                            ifelse(SSRI_FLUOXETINEFlag == 1, "Fluox",
                            NA)))
```


--------------------------------------------------------------------------------

#### Loading MASS package for LDA analysis

```{r LDA, warning = FALSE, message= FALSE}
suppressPackageStartupMessages(library(MASS))
```

--------------------------------------------------------------------------------

#### Linear Discriminant Analysis (LDA) model with all the variables: Full Model

Below is the code written to conduct a linear discriminant analysis. 
Two Antidepressants classes are the dependent variables and all other variables
are independent variables. All independent variables are binary variables, 
except marital status, agegroups, imd_tertiles and LengthofSpell2, which have 
more than two levels.


```{r full_model, results = "hide", message = FALSE, warning = FALSE}
fit_full_model <- 
        lda(as.factor(Antidepressant_numeric) ~ as.numeric(marital_status) + # 1 31
                                                as.numeric(age) + # 2 27
                                                as.numeric(gender_new) +               # 3 32
                                                as.numeric(imd_tertiles) + # 29
                                                as.numeric(ethnicity) +                # 5 30
                                                as.numeric(BeenInpatientin12months) +  # 33
                                                as.numeric(DepSeverity) +              #7 34
                                                as.numeric(PTBrcidPast) + # 37
                                                as.numeric(IAPTBrcid) +                #9 38
                                                as.numeric(AntiPsychoticFlagPast) + # 44
                                                as.numeric(BenzoPastBrcid) +           #11 45
                                                as.numeric(PastMoodSBrcId) + # 47
                                                as.numeric(SixmonthsPastHallucinations) + #13 48
                                                as.numeric(DelusionPast) + # 49
                                                as.numeric(ConcentrationPast) + #15 50
                                                as.numeric(AgitationPast) + #54
                                                as.numeric(IrritablePast) + #17 56
                                                as.numeric(PoorMotivationPast) +  # 57
                                                as.numeric(FlatAffectPast) + #19 58
                                                as.numeric(AnhedoniaPast) + # 59
                                                as.numeric(HopelessnessPast) + #21 60
                                                as.numeric(WorthlessnessPast) + # 61
                                                as.numeric(AnergiaPast) + #23
                                                as.numeric(ApathyPast) + 
                                                as.numeric(InsomniaPast) + #25
                                                as.numeric(AggressionPast) + 
                                                as.numeric(EnergyPast) + #27
                                                as.numeric(AppetitePast) + 
                                                as.numeric(HelplessPast) + #29
                                                as.numeric(LowMoodPast) + #69
                                                as.numeric(SuicideAttemptPast) + #31 86
                                                as.numeric(SuicideIdeationPast) + #90
                                                as.numeric(LengthofSpell2),  #33 103
           data=ad_new_features_single_test, 
   na.action="na.omit")
```


--------------------------------------------------------------------------------

#### Output from LDA analysis

The below is what the output typically looks like from LDA analysis. Below are the
"coefficients of linear discriminants" are Fisher's discriminant function scores which are 
proportional to coefficients from a multiple regression with group membership as
dependent variable, so bigger scores (far from zero) are better predictors. 


```{r}
(fit_full_model)
```

--------------------------------------------------------------------------------

#### Histogram output from LDA model. 

```{r plot_full_model}
#par(mar = rep(2, 4))
plot(fit_full_model)
```

We can see from the histogram that antidepressants Fluoxetine and Mirtazapine 
are not well separated by the first discriminant function, since the values 
for Fluoxetine are between -3 and 3, while the values for Mirtazapine are 
between -2 and 4, and so there is major overlap in values.

--------------------------------------------------------------------------------

#### Scatterplot output from LDA model. 

```{r, warning = FALSE, message=FALSE, warning =FALSE, echo = FALSE, results = "hide"}
# setting up data for scatterplot

fit_full_model$scaling[,1]
fit_full_model.values <- predict(fit_full_model, 
                        ad_new_features_common_single_classes[c(31, 27, 32, 29, 30, 33, 34, 37, 38, 44, 46, 47:50, 54, 56:69, 86, 90, 103)])
```


```{r plotting scatterplot}
par(mar = rep(2, 4))
plot(fit_full_model.values$x[,1]) # make a scatterplot
text(fit_full_model.values$x[,1], ad_new_features_single_test$Antidepressant_numeric,cex=0.45,pos=4,col="red", srt=360)

```


From the scatterplot of the discriminant function, we can see that both the 
antidepressants are not well separated. 


--------------------------------------------------------------------------------

I conducted the analysis splitting the variables (Demographics,
Clinical characteristics, Psychotherapy, past medication use, clinical symptoms and 
Suicidality) to ascertain if the antidepressants could be classified by similar variables. 

--------------------------------------------------------------------------------

#### Discriminant Analysis with just the Demographic Variables

```{r lda_demog, results = "hide"}
fit_full_demog <- lda(as.factor(Antidepressant_numeric) ~ as.numeric(marital_status) + 
                                                as.numeric(age) + 
                                                as.numeric(gender_new) + 
                                                as.numeric(imd_tertiles) + 
                                                as.numeric(ethnicity),
           data=ad_new_features_single_test, 
   na.action="na.omit")

summary(fit_full_demog)
```


```{r demog_plot}
#par(mar = rep(2, 4))
plot(fit_full_demog)
```

We can see from the histogram that the antidepressants Fluoxetine and Mirtazapine are not well separated by the discriminant function. The values for Fluoxetine are between -3 and 2, while the values for Mirtazapine are between -2 and 4, which shows a major overlap in values. 


--------------------------------------------------------------------------------

```{r scatterplot_demog_set, echo = FALSE, results = "hide", warning = FALSE, message = FALSE}
fit_full_demog$scaling[,1]
fit_full_demog.values <- predict(fit_full_demog, 
                        ad_new_features_single_test[c(31, 27, 32, 29, 30)])
```


```{r scatterplot_demog_plot}
par(mar = rep(2, 4))
plot(fit_full_demog.values$x[,1]) # make a scatterplot
text(fit_full_demog.values$x[,1], ad_new_features_single_test$Antidepressant_numeric,cex=0.7,pos=4,col="red")
```

From the scatterplot of the discriminant function, we can see that the 
antidepressants are not well separated. The first discriminant coefficients does 
not separate the antidepressants very well.

--------------------------------------------------------------------------------
