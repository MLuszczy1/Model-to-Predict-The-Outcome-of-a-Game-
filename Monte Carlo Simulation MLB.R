rm(list = ls())
library(readxl)
library(tidyverse)
library(dplyr)
library(cluster)
library(dplyr)
library(tidyr)
library(ggplot2)
## Read in data from 2022
data2022 <- read_excel("C:/Users/owner/2022 data.xlsx")
## read data from 2021
data2021 <- read_excel("C:/Users/owner/2021 data.xlsx")
spread2021 <- read_excel("C:/Users/owner/2021 spread.xlsx")

team_spread <- read_excel("C:/Users/owner/team spread.xlsx")
## Merging the run line data to the team statistics
joined2022<-merge(data2022, team_spread, by="Team")
joined2021<-merge(data2021, spread2021, by= "Team")

joined2022 <- joined2022[,-16] 
joined2021 <- joined2021[,-16] 
total<-merge(joined2022, joined2021, by= "Team")

##### 2022 Data
##Zscore
sdata2022 <- scale(joined2022[, 3:17])
sdata2022<- as.data.frame(sdata2022)

## its better to have less losses, ERA and FIP so need to use -1
sdata2022$L<- sdata2022$L*-1
sdata2022$ERA<- sdata2022$ERA*-1
sdata2022$FIP<- sdata2022$FIP*-1
sdata2022$`Run Line Loss`<- sdata2022$`Run Line Loss`*-1
##similarity measures
data3 <- dist(sdata2022, method = "euclidean")

##'diss' (e.g. dissimilarity) set to TRUE facilitates distance matrix
##rather than the original variables
aResult2022 <- agnes(data3, diss = TRUE, method = "ward")
## run aResult2022 to see the coefficent
aResult2022
##coefficent is .84 <- not the best but can still proceed because its over .75

plot(aResult2022)
## cut the tree to increase groups or clusters
## Try different K=... I tried 3,4 and 5 and 4 seemed to work the best for the data
aClusters2022 <- cutree(aResult2022, k = 4)
myData2022<- data.frame(joined2022, aClusters2022)

## get summary stats for each of the four clusters
summary(subset(myData2022, aClusters2022 == 1))
summary(subset(myData2022, aClusters2022 == 2))
summary(subset(myData2022, aClusters2022 == 3))
summary(subset(myData2022, aClusters2022 == 4))
summary(as.factor(aClusters2022))
## cluster 1 had 7 teams
## cluster 2 has 9
## cluster 3 had 10
## cluster 4 has 4


######## 2021 Data

##Zscore
zdata2021 <- scale(joined2021[, 3:17])
zdata2021<- as.data.frame(zdata2021)
zdata2021$L<- zdata2021$L*-1
zdata2021$ERA<- zdata2021$ERA*-1
zdata2021$FIP<- zdata2021$FIP*-1
zdata2021$`Run Line L`<- zdata2021$`Run Line L`*-1
##similarity measures
sdata2021 <- dist(zdata2021, method = "euclidean")


aResult2021 <- agnes(sdata2021, diss = TRUE, method = "ward")
### run aResult2021 to see if the coefficent is over.75
aResult2021
##coefficent is .83 <- not the best but can still proceed because its over .75

plot(aResult2021)
## cut the tree to increase groups or clusters
aClusters2021 <- cutree(aResult2021, k = 4)
## I wanted to keep k=4 because I wanted to see similar trends with 2022 and 2021
myData2021<- data.frame(joined2021, aClusters2021)


## get summary stats for each of the four clusters
summary(subset(myData2021, aClusters2021 == 1))
summary(subset(myData2021, aClusters2021 == 2))
summary(subset(myData2021, aClusters2021 == 3))
summary(subset(myData2021, aClusters2021 == 4))

summary(as.factor(aClusters2021))
## cluster 1 had 4 teams
## cluster 2 has 12
## cluster 3 had 9
## cluster 4 has 5

##Cluster with names
cluster2022 <- scale(joined2022[, 3:17])
cluster2022<- as.data.frame(cluster2022)
## same thing as earlier need to use -1 to see stats where the lower number is better
cluster2022$L<- cluster2022$L*-1
cluster2022$ERA<- cluster2022$ERA*-1
cluster2022$FIP<- cluster2022$FIP*-1
cluster2022$`Run Line Loss`<- cluster2022$`Run Line Loss`*-1
##'pam' runs k-means clustering
##set k equal to 4 as a pre-selection criterion
set.seed(1)
kResult2022 <- pam(cluster2022, k = 4)

##view results
summary(kResult2022)
##the initial values displayed ("medoids") are z-scores

##view plots
plot(kResult2022)
## I kept this notes below so I did not forget
##note that the cluster plot incorporates PCA to summarize
##info from the four variables
##this is because we cannot plot in four dimensions
##PCA 1 is the x-axis and PCA 2 is the y-axis
##which explain most of the variation in the data set

##silhouette plots show the relative proximity of each observation 
##to one another using a variation of the waterfall plot (the range is -1 to +1)
##note, that if there are many negative values, then this suggests poor clustering

## I added team abbreviations so the cluster showed team names and not numbers
ABV <- c("ARI", "ATL", "BAL","BOS", "CHC", "CWS",
         "CIN", "CLE", "COL", "DET", "HOU",
         "KC", "LAA", "LAD", "MIA", "MIL",
         "MIN", "NYM", "NYY", "OAK", "PHI",
         "PIT", "SD", "SF", "SEA", "STL",
         "TB", "TEX", "TOR", "WAS")
rownames(cluster2022)<-ABV
clusplot(cluster2022, kResult2022$cluster, color = TRUE,
         shade = TRUE,
         labels= 2,
         lines=0)

##Cluster with names
cluster2021 <- scale(joined2021[, 3:17])
cluster2021<-as.data.frame(cluster2021)
cluster2021$L<-cluster2021$L*-1
cluster2021$ERA<- cluster2021$ERA*-1
cluster2021$FIP<- cluster2021$FIP*-1
cluster2021$`Run Line L`<- cluster2021$`Run Line L`*-1
##'pam' runs k-means clustering

set.seed(1)
## setting k=3 gave no overlap in the data
kResult2021 <- pam(cluster2021, k = 3)

##view results
summary(kResult2021)

##view plots
plot(kResult2021)





head(cluster2021)


ABB <- c("ARI", "ATL", "BAL","BOS", "CHC", "CWS",
            "CIN", "CLE", "COL", "DET", "HOU",
            "KC", "LAA", "LAD", "MIA", "MIL",
            "MIN", "NYM", "NYY", "OAK", "PHI",
            "PIT", "SD", "SF", "SEA", "STL",
            "TB", "TEX", "TOR", "WAS")
rownames(cluster2021)<-ABB


clusplot(cluster2021, kResult2021$cluster, color = TRUE,
         shade = TRUE,
         labels= 2,
         lines=0)


## Dodgers were in the highest win cluster for two years
## Pirates were in the worst team cluster for two years
## looking at how the teams were clustered even though the pirates did not win games they still would be better to bet on in vegas because they just have to lose by 1

## linear regression
## what stats are leading to Dodgers wins vs Pirates based only on this year so far

MLB2023 <- read_excel("C:/Users/owner/mlb 2023 data with run line.xlsx")
Dodgers<- filter(MLB2023, MLB2023$Team == "Los Angeles Dodgers")
Pirates<- filter(MLB2023, MLB2023$Team == "Pittsburgh Pirates")
## This linear regression is the best one overall
MLB<- lm(MLB2023$W ~ MLB2023$`R/G` + MLB2023$R + MLB2023$HR + MLB2023$SB + MLB2023$OPS + MLB2023$`OPS+`+ MLB2023$`RA/G` + MLB2023$ERA + MLB2023$FIP + MLB2023$`Run Line W` + MLB2023$`Run Differential`, data = MLB2023)
summary(MLB)
## hitting did not show significant changes in Wins
Hitting<- lm(MLB2023$W ~ MLB2023$BatAge + MLB2023$`R/G` + MLB2023$R + MLB2023$HR + MLB2023$SB + MLB2023$OPS + MLB2023$`OPS+`)
summary(Hitting)
## Pitching was more important then hitting based on R squared and the multiple r squared
Pitching<- lm(MLB2023$W~ MLB2023$PAge + MLB2023$`RA/G` + MLB2023$ERA + MLB2023$FIP + MLB2023$`Run Differential`)
 summary(Pitching)
 ## Run Line showed similiar results in the linear regression
Runline<- lm(MLB2023$`Run Line W` ~ MLB2023$`R/G` + MLB2023$R + MLB2023$HR + MLB2023$SB + MLB2023$OPS + MLB2023$`OPS+`+ MLB2023$`RA/G` + MLB2023$ERA + MLB2023$FIP +  MLB2023$`Run Differential`) 
summary(Runline)
RunlineH<- lm(MLB2023$`Run Line W` ~ MLB2023$BatAge + MLB2023$`R/G` + MLB2023$R + MLB2023$HR + MLB2023$SB + MLB2023$OPS + MLB2023$`OPS+`)
summary(RunlineH)
RunlineP<- lm(MLB2023$`Run Line W`~ MLB2023$PAge + MLB2023$`RA/G` + MLB2023$ERA + MLB2023$FIP + MLB2023$`Run Differential`)
summary(RunlineP)

## Correlation tests
## I felt like running the cluster on the whole dataset was a better idea then comparing each variable individually to wins
## get rid of anything not numerical
cortest <- MLB2023 %>%
  select(-Year, -Team)

round(cor(cortest),
      digits = 2) 
### most important factors are runs scored per game and run differntial...


 ## Monte Carlo Simulation
## Using it to predict who will win the Pirates vs Dodgers game on April 27th
library(tibble)
library(MonteCarlo)
library(tidyverse)


## use the list for team 1 and team two to easily change which teams will play
## home field advantage is only ..03 so it gives a slight edge to the home team
simulate_game <- function(team1, team2, n_sims=10000, home_advantage=0.03) {
  
  # Get winning percentage of both teams
  team1_win_pct <- team1$W / (team1$W + team1$L)
  team2_win_pct <- team2$W / (team2$W + team2$L)
  
  # Calculate Runs per game, OPS, ERA, and  Run Diff for both teams
  team1_rpg <- team1$R / team1$G 
  team2_rpg <- team2$R / team2$G 
  team1_ops <- team1$OPS 
  team2_ops <- team2$OPS
  team1_era <- team1$ERA 
  team2_era <- team2$ERA 

  # Apply home field advantage
  team1_win_pct <- team1_win_pct - home_advantage
  team2_win_pct <- team2_win_pct + home_advantage
  
  # Simulate games
  team1_wins <- rpois(n_sims, lambda = team1_win_pct * (team1_rpg + team1_ops + team1_era))
  team2_wins <- rpois(n_sims, lambda = team2_win_pct * (team2_rpg + team2_ops + team2_era))
  
  # Calculate win probabilities
  team1_prob <- mean(team1_wins > team2_wins)
  team2_prob <- 1 - team1_prob
  
  # Return results
  results <- tibble(
    Team = c(team1$name, team2$name),
    Probability = c(team1_prob, team2_prob)
  )
  return(results)
}

# Define teams
## game from April 27
team1 <- list(
  name = "Dodgers",
  W = 13,
  L = 11,
  R = 129,
  G = 24,
  OPS = 0.785,
  ERA = 4.48

)

team2 <- list(
  name = "Pirates",
  W = 16,
  L = 8,
  R = 118,
  G = 24,
  OPS = 0.766,
  ERA = 3.77

)

# Simulate game
simulate_game(team1, team2, home_advantage = -0.03)
## without run diff the Pirates have a .54% chance to win 

## since Run differential played a huge part in which teams were considered elite
##### With Run Differential
## since we are using a list team 1 and team 2 can change 
## sim will be ran 10,000 times
simulate_game <- function(team1, team2, n_sims=10000, home_advantage=0.03) {
  
  # Get winning percentage of both teams
  team1_win_pct <- team1$W / (team1$W + team1$L)
  team2_win_pct <- team2$W / (team2$W + team2$L)
  
  # Calculate Runs per game, OPS, ERA, and  Run Diff for both teams
  team1_rpg <- team1$R / team1$G 
  team2_rpg <- team2$R / team2$G 
  team1_ops <- team1$OPS 
  team2_ops <- team2$OPS
  team1_era <- team1$ERA 
  team2_era <- team2$ERA 
  team1_rd <- team1$RD *.5
  team2_rd <- team2$RD *.5
  # Apply home field advantage
  team1_win_pct <- team1_win_pct - home_advantage
  team2_win_pct <- team2_win_pct + home_advantage
  
  # Simulate games
  team1_wins <- rpois(n_sims, lambda = team1_win_pct * (team1_rpg + team1_ops + team1_era + team1_rd))
  team2_wins <- rpois(n_sims, lambda = team2_win_pct * (team2_rpg + team2_ops + team2_era + team2_rd))
  
  # Calculate win probabilities
  team1_prob <- mean(team1_wins > team2_wins)
  team2_prob <- 1 - team1_prob
  
  # Return results
  results <- tibble(
    Team = c(team1$name, team2$name),
    Probability = c(team1_prob, team2_prob)
  )
  return(results)
}

# Define teams
team1 <- list(
  name = "Dodgers",
  W = 13,
  L = 11,
  R = 129,
  G = 24,
  OPS = 0.785,
  ERA = 4.48,
  RD = 13
)

team2 <- list(
  name = "Pirates",
  W = 16,
  L = 8,
  R = 118,
  G = 24,
  OPS = 0.766,
  ERA = 3.77,
  RD = 31
)

# Simulate game
simulate_game(team1, team2, home_advantage = -0.03)


### Fake game with Braves and Brewers
simulate_game <- function(team1, team2, n_sims=10000, home_advantage=0.03) {
  
  # Get winning percentage of both teams
  team1_win_pct <- team1$W / (team1$W + team1$L)
  team2_win_pct <- team2$W / (team2$W + team2$L)
  
  # Calculate Runs per game, OPS, ERA, and  Run Diff for both teams
  team1_rpg <- team1$R / team1$G 
  team2_rpg <- team2$R / team2$G 
  team1_ops <- team1$OPS 
  team2_ops <- team2$OPS
  team1_era <- team1$ERA 
  team2_era <- team2$ERA 
  team1_rd <- team1$RD *.5
  team2_rd <- team2$RD *.5
  # Apply home field advantage
  team1_win_pct <- team1_win_pct - home_advantage
  team2_win_pct <- team2_win_pct + home_advantage
  
  # Simulate games
  team1_wins <- rpois(n_sims, lambda = team1_win_pct * (team1_rpg + team1_ops + team1_era + team1_rd))
  team2_wins <- rpois(n_sims, lambda = team2_win_pct * (team2_rpg + team2_ops + team2_era + team2_rd))
  
  # Calculate win probabilities
  team1_prob <- mean(team1_wins > team2_wins)
  team2_prob <- 1 - team1_prob
  
  # Return results
  results <- tibble(
    Team = c(team1$name, team2$name),
    Probability = c(team1_prob, team2_prob)
  )
  return(results)
}

# Define teams
team1 <- list(
  name = "Braves",
  W = 14,
  L = 5,
  R = 97,
  G = 19,
  OPS = 0.788,
  ERA = 3.28,
  RD = 40
)

team2 <- list(
  name = "Brewers",
  W = 14,
  L = 5,
  R = 95,
  G = 19,
  OPS = 0.740,
  ERA = 2.96,
  RD = 45
)

# Simulate game
simulate_game(team1, team2, home_advantage = -0.03)



