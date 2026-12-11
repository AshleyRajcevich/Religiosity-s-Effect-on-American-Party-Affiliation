# How-Does-Religiosity-Affect-Party-Affiliation-
DS4P Code (Pasted in here) 
---
title: "DS4P_Final"
author: "Ashley Rajcevich"
date: "2026-11-12"
output: html_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

```{r}
rm(list=ls())
```

```{r}
CCES2022 <- read.csv("CCES22_Common_OUTPUT_vv_topost.csv")
```


**Filtering through the CCES data set to include variables we deem important:**
```{r}
library(tidyverse)
Cond_CCES2022 <- CCES2022 %>% 
  filter(!is.na(pid7)) %>%
  select(X,caseid,vvweight,vvweight_post,presvote16post,presvote20post,CC22_411,TS_state,TS_partyreg,tookpost,gender4,educ,race,votereg,pid7,region,CC22_303,immstat,CC22_330c,CC22_331a,CC22_332a,CC22_332f,CC22_333c,CC22_334a,CC22_340e,CC22_340f,CC22_360,urbancity,ideo5,pew_bornagain,pew_religimp,pew_churatd,pew_prayer,religpew,religpew_protestant,faminc_new,CC22_423)
```

```{r}
Final_Cond_CCES2022 <- Cond_CCES2022 %>% #filtering through our data to drop any NA variables 
  drop_na(X,caseid,vvweight,vvweight_post,presvote16post,presvote20post,CC22_411,TS_state,TS_partyreg,tookpost,gender4,educ,race,votereg,pid7,region,CC22_303,immstat,CC22_330c,CC22_331a,CC22_332a,CC22_332f,CC22_333c,CC22_334a,CC22_340e,CC22_340f,CC22_360,urbancity,ideo5,pew_bornagain,pew_religimp,pew_churatd,pew_prayer,religpew,religpew_protestant,faminc_new,CC22_423) 
```

```{r}
library(tidyverse)
CCES2022_clean <- Final_Cond_CCES2022 %>% #selecting the variables we deem important for our research as a whole 
  select(X,caseid,vvweight,vvweight_post,presvote16post,presvote20post,pid7, pew_religimp, pew_churatd, educ, faminc_new, race, gender4, pew_prayer,religpew) 
```


```{r}
CCES2022_clean <- CCES2022 |> 
  select(pid7, pew_religimp, pew_churatd, educ, faminc_new, pew_prayer, race, birthyr) |> #selecting the specific variables we want and adding them to a new set
  filter( #filtering data to only include specific things in our variables
    pid7 %in% 1:7, #only including options 1-7
    pew_religimp %in% 1:4, #only including options 1-4
    pew_churatd %in% 1:6, #only including options 1-6
    pew_prayer %in% 1:6, #only including options 1-6
    faminc_new %in% 1:16 #excluding 97 so it does not distort our model
  ) |>
  tidyr::drop_na() |> 
  mutate(democrat = as.integer(pid7 %in% 1:3)) #including this binary variable for when people only identify as Democratic 


model_dem_control <- lm( 
  democrat ~ pew_religimp + pew_churatd + educ + faminc_new + pew_prayer + race + birthyr, data = CCES2022_clean #linear regression model of all of our 
)

summary(model_dem_control, vcov = "robust") #gives us results with robust standard errors 
```

**Professional way to let us see results**:
```{r}
library(modelsummary)
modelsummary(list(model_dem_control), #table of printing results we learned in lab
             gof_map = c("nobs"), # nobs = number of observations
             coef_rename = c( #renaming our variables to make them easier to read/interpret for outsider look
               "pew_religimp" = "Religious Importance", 
               "pew_churatd"  = "Church Attendance",
               "pew_prayer"   = "Prayer Frequency",
               "educ"         = "Education",
               "faminc_new"   = "Family Income",
               "race"         = "Race",
               "birthyr"      = "Birth Year"
             ))
```


**Two separate models: one for non-white, one for white:**
```{r}
CCES2022_clean <- CCES2022 |>
  select(pid7, pew_religimp, pew_churatd, educ, faminc_new, pew_prayer, birthyr, race) |>
  filter(
    pid7 %in% 1:7, #including same responses as last model
    pew_religimp %in% 1:4,
    pew_churatd %in% 1:6,
    pew_prayer %in% 1:6,
    faminc_new %in% 1:16, #excludes 97 
    birthyr %in% 1900:2004 #includes valid birth years 
  ) |>
  tidyr::drop_na() |>
  mutate(democrat = as.integer(pid7 %in% 1:3)) #again, creating another binary variable of Democrat 

CCES2022_group1 <- CCES2022_clean |> filter(race == 1) #splitting into White subset
CCES2022_group2 <- CCES2022_clean |> filter(race != 1) #splitting into Non-White subset


model_group1 <- lm( #regression model 1
  democrat ~ pew_religimp + pew_churatd + educ + faminc_new + pew_prayer + birthyr,
  data = CCES2022_group1
)

model_group2 <- lm( #regression model 2
  democrat ~ pew_religimp + pew_churatd + educ + faminc_new + pew_prayer + birthyr,
  data = CCES2022_group2
)


summary(model_group1, vcov = "robust") 
summary(model_group2, vcov = "robust")
```

**Professional way to let us see results**:
```{r}
modelsummary(list(model_group1, model_group2), #displays table of results we learned from lab
             gof_map = c("nobs"), # nobs = number of observations
             coef_rename = c( #renames to make it more professional/easier to watch
               "pew_religimp" = "Religious Importance", 
               "pew_churatd"  = "Church Attendance",
               "pew_prayer"   = "Prayer Frequency",
               "educ"         = "Education",
               "faminc_new"   = "Family Income",
               "race"         = "Race",
               "birthyr"      = "Birth Year"
             ))
```


**Dot-And-Whisker Plot to Show Results:**
```{r}
#installs packages to make the dot-and-whisker plot
library(dotwhisker) #loads package to make dot and whisker plot
dwplot(list("White" = model_group1, "Non-White" = model_group2), #creates a side-by-side dw plot comparing the White and Non-White subgroup models
       vline = geom_vline(xintercept = 0, color = "grey50", linetype = "dashed")) + #creates a vertical dashed line at 0 showing no statistical effect
  labs( #creates titles for everything on the plot
    title = str_wrap("Figure 1: Effect of Religion on Democratic Support by Racial Group"),
    x = "Impact on Democratic Support",
    y = "Factors Measured",
    caption = str_wrap("Figure 1: Comparison of regression coefficients showing the effect of religious factors on Democratic support, broken down by White and Non-White demographics.") #caption specifics with wrapping it to make it on different lines 
  ) +
  theme_minimal() + #applies a clean, minimalist background theme to make it more visually pleasing
  theme(
    plot.title = element_text(size = 13, hjust = 0.3)
  ) + 
  scale_color_manual(name = "Demographic Group", values = c("#0072B2", "#D55E00")) #legend title and sets colors for each subgroup
```




**Stacked Bar Chart now for White and Non-White respondents**:
```{r}
library(socsci) #package loaded from Professor Dr. Burge
library(tidyverse) #package for plot
library(scales) #package loaded from Professor Dr. Burge for formatting proportions as percentages for our plot

gg1 <- CCES2022 |> #graph for party affiliation across racial groups and levels of religious importance 
  mutate( #recoding survey codes into clean factor labels 
    race_group = frcode(
      race == 1 ~ "White",
      race != 1 ~ "Non-White"
    ),
    imp = frcode( #ordering religious importance from lowest to highest
      pew_religimp == 4 ~ "Not at all", 
      pew_religimp == 3 ~ "Not too", 
      pew_religimp == 2 ~ "Somewhat", 
      pew_religimp == 1 ~ "Very Important"
    ),
    pid7 = frcode( #labeling all 7 points of party identification from Strong Democrat to Strong Republican
      pid7 == 1 ~ "Strong Dem.",  
      pid7 == 2 ~ "Dem.", 
      pid7 == 3 ~ "Lean Dem.", 
      pid7 == 4 ~ "Independent", 
      pid7 == 5 ~ "Lean Rep.", 
      pid7 == 6 ~ "Rep.", 
      pid7 == 7 ~ "Strong Rep."
    )
  ) |> 
  group_by(race_group, imp) |> #groups by racial group and religious importance to calculate specific group percentages
  ct(pid7, show_na = FALSE) |> #computes percentage proportions for party affiliation excluding NA 
  filter(!is.na(imp), !is.na(race_group)) #removes any rows were religious importance or race was missing
```

```{r}
library(scales) #to again help build stacked bar chart 
gg1 |> #reverses pid7 factor order in fill so Strong Democrat plots on far left after coord_flip()
  ggplot(aes(x = 1, y = pct, fill = fct_rev(pid7))) + #draws stacked bars with thin black outlines
  geom_col(color = "black", width = 0.85) + 
  coord_flip() +
  facet_grid(imp ~ race_group, switch = "y") + #creates a grid with religious importance as rows 
  scale_y_continuous(labels = percent, expand = c(0, 0)) + #formatting the x-axis as percentages and removes the padding so bars span the full panel width
  guides(fill = guide_legend(reverse = TRUE, nrow = 1)) + #reverses the legend order so it reads left-to-right from Strong Democrat to Strong Republican
  scale_fill_manual(
    name = NULL,
    values = c(
      "Strong Dem." = "#2166AC",
      "Dem."        = "#67A9CF",
      "Lean Dem."   = "#D1E5F0",
      "Independent" = "#E5E5E5",
      "Lean Rep."   = "#FDDBC7",
      "Rep."        = "#EF8A62",
      "Strong Rep." = "#B2182B"
    )
  ) +
  geom_text(
    aes(
      group = fct_rev(pid7),
      label = if_else(pct >= 0.05, percent(pct, accuracy = 1), ""), #adds centered percentage labels inside bar segements that are at least 5% wide 
      color = if_else(pid7 %in% c("Strong Dem.", "Strong Rep."), "white", "black")
    ),#uses white text on dark blue and dark red bars and black text on lighter bars 
    position = position_stack(vjust = 0.5),
    size = 2.8
  ) +
  scale_color_identity() + #uses color values that were stored to apply them directly to the text
  theme_minimal() + #clean minimal theme 
  theme(
    plot.title.position = "plot", #aligns the main title relative to entire plot to make it more visually pleasing
    plot.caption.position = "plot", #aligns the bottom caption relative to the entire plot
    plot.title = element_text(size = 14, hjust = 0.5, face = "bold"), #changes the title size, centers it, and makes it bold
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey30", margin = margin(b = 10)), #changes the subtitle size, centers it , makes it gray, and puts 10pt of space beneath it
    plot.caption = element_text(size = 9.5, hjust = 0.5, color = "grey40", margin = margin(t = 10)),
    #changes the caption to make it 9.5 font size, centered, a different gray, and adds 10 pts of space beneath it
    plot.margin = margin(t = 10, r = 15, b = 10, l = 5),
    panel.spacing.x = unit(0.8, "cm"),
    #pushes the y-axis labels further left and right-align them cleanly against the edge
    strip.text.y.left = element_text(angle = 0, hjust = 0, size = 10.5, margin = margin(r = 12, l = 2)),
    strip.text.x = element_text(size = 12, face = "bold"),
    #single-row compact legend to make it easier on the reader
    legend.position = "bottom", #moves the legend from the default right side down below the plot
    legend.justification = "center", #centers the legend box horizontally 
    legend.text = element_text(size = 8.5, margin = margin(r = 4)), #makes the text 8.5 size and adds a small right-side margin of 4pt to separate the items
    legend.key.size = unit(0.4, "cm"), #sets physical height and width of legend boxes
    legend.spacing.x = unit(0.15, "cm"), #spaces the legend boxes
    axis.title.y = element_blank(),#removes the label title for y-axis 
    axis.text.y = element_blank(), #hides tick labels along y-axis
    axis.ticks.y = element_blank(),#removes tick marks on y-axis
    panel.grid.minor.y = element_blank(), #removes minor horizontal background grid lines for better aesthetics 
    panel.grid.major.y = element_blank() #removes major horizonatal background grid lines for better aesthetics 
  ) +
  labs(
    x = "", #clears any text for label of x-axis
    y = "", #clears any text for label of y-axis
    title = "Figure 2: Partisan Composition by Religious Importance and Race", #title text
    caption = str_wrap("Figure 2: Distribution of 7-point party identification across levels of religious importance, comparing White and Non-White respondents. Labels show percentages of 5% or greater.") #wrapped text of caption to make it easier to read and specific 
  )
```



**Graph about how Black Protestants and Hispanic Catholics prove us wrong:**
```{r}
library(dplyr)
library(ggplot2)
library(scales)

gg2_summary <- CCES2022 %>% 
  filter(
    pid7 %in% 1:7,
    pew_religimp %in% 1:4
  ) %>%
  mutate(
    relig_race_group = case_when( #categorizes respondents into specific groups using race and religious importance
      race == 1 & religpew == 1 ~ "White Protestant",
      race == 2 & religpew == 1 ~ "Black Protestant",
      race == 3 & religpew == 2 ~ "Hispanic Catholic"
    ),
    #makes sure White Protestant appears on the left for better visualization, then Black Protestant,then Hispanic Catholic
    relig_race_group = factor(
      relig_race_group,
      levels = c("White Protestant", "Black Protestant", "Hispanic Catholic")
    ),
    republican = as.integer(pid7 %in% 5:7)
  ) %>% #creating binary dependent variable for Republican of selecting 5-7
  filter(!is.na(relig_race_group)) %>% #dropping respondents who did not fit into the three groups
  group_by(pew_religimp, relig_race_group) %>% #grouping data by religious importance level and race
  summarize(pct_rep = mean(republican, na.rm = TRUE), .groups = "drop") #calculates the average proportion identifying as Republican for each categorized group
```

```{r}
ggplot(gg2_summary, aes(x = factor(pew_religimp), y = pct_rep, fill = relig_race_group)) + #creating a grouped bar chart comparing Republican identification across groups and religious importance
  geom_col(position = position_dodge(width = 0.8), width = 0.72, color = "black") + #makes side-byside bars with black borders
  geom_text(
    aes(label = percent(pct_rep, accuracy = 1)), #adds a percentage text that is directly above each bar
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5,
    fontface = "bold"
  ) +
  scale_x_discrete(labels = c( #renaming numeric x-axis codes into descriptive labels with the \n meaning to start a new line to make sure the label fits
    "1" = "Very\nImportant",
    "2" = "Somewhat\nImportant",
    "3" = "Not Too\nImportant",
    "4" = "Not At All\nImportant"
  )) +
  scale_y_continuous(
    labels = percent,
    limits = c(0, 0.85), #format y-axis as percentages with headroom of 0-85% so the text labels do not get clipped
    breaks = seq(0, 0.8, by = 0.2),
    expand = c(0, 0)
  ) +
  scale_fill_manual( #overrides default colors so we can manually assign specific colors 
    name = NULL,  #hides legend title 
    values = c( #colors for each category
      "White Protestant"  = "#0072B2",
      "Black Protestant"  = "#E69F00",
      "Hispanic Catholic" = "#009E73"
    )
  ) +
  labs(
    title = "Figure 3: Republican Identification by Religious Importance and Group", #title
    subtitle = "Percentage identifying as or leaning Republican (including Lean Rep., Rep., and Strong Rep.)", #subtitle name 
    x = "Religious Importance", #x-axis title 
    y = "Percentage Republican", #y-axis title
    caption = str_wrap("Figure 3:Share of respondents identifying with or leaning toward the Republican party across levels of religious importance, comparing White Protestants, Black Protestants, and Hispanic Catholics.") #capton title wrapped so it's easier to read
  ) +
  theme_minimal() + #minimal theme for aesthetics
  theme(
    plot.title.position = "plot", #aligns main title with entire plot
    plot.caption.position = "plot", #aligns caption with entire plot
    plot.title = element_text(size = 14, hjust = 0.5, face = "bold"), #makes title 14pt, horizontal, and bold
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey30", margin = margin(b = 12)), #makes subtitle 10pt, horizontal, and gray
    plot.caption = element_text(size = 9.5, hjust = 0.5, color = "grey40", margin = margin(t = 10)), #makes 9.5pt caption size, horizontal, and different gray color than subtitle
    legend.position = "bottom", #positions the legend at the bottom
    legend.text = element_text(size = 10.5),
    # creates clean horizontal gridlines only 
    panel.grid.major.x = element_blank(),#removes major vertical gridlines behind bars
    panel.grid.minor = element_blank(), #removes minor horizontal and vertical gridlines
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.5), #keeps thin gray lines so readers can trace bar heights easily with the y-axis percentages
    axis.line.x = element_line(color = "black", linewidth = 0.5) #creates a solid black baseline along the bottom of the bars at 0% for better visualization
  )
```
