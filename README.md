# Model to Predict the Outcome of a Game (Monte Carlo Simulation)

## Description
This Model will be using MLB data from the 2021-2023 season to predict who will win a game using a variety of metrics. 
While using the Monte Carlo Simulation for risk management this model was designed to help users make informed decisions when rooting for a team to win that day.

## Features
This Model combines important metrics over three seasons.
Clusters teams into multiple groups based on performance how how much the team wins or loses by.
Allows user funcionality to change how much home field advantage a team gains while allowing the user to pick which metrics are the most important to them.
## Project Structure
The project starts coming all the data from 2021-2023 while adding the run line value and then using z-score (-1) to make sure losses, ERA and FIP had results that the lower the number the better.
The teams were then clustered into four groups based on performance. 
Teams are then changed to the abbrivations to make the cluster easier to read.
"The goal is to find a team that loses so they would be the underdog but play close games to give them better odds."
## How to Run the Model?
The user must download/load the excel files that are linked in the program.
After loading the files the user will also need all the packages listed below or else it will not work.
Once the model works all you have to do is select which two teams you want on the bottom and then it would give you what the updated odds would be.
## Required Inputs
Use the following to load packages into R:
library(tibble)
library(MonteCarlo)
library(tidyverse)
library(readxl)
library(tidyverse)
library(dplyr)
library(cluster)
library(dplyr)
library(tidyr)
library(ggplot2)

## How the Scoring Model Works
The user would input wins, losses and other metrics into the model for whatever the current stats are. The model alreadyhas home field advantage weighted and other metrics ready for simulation.
The model will then simulate the games and calculate the win probability for each team. If the worse team has increased odds to win the game and are the underdog betting wise then they would be a good pick for the model.


## Future Improvements
Future improvements would be to continue to update the model that could gather the data from a package in R so the user did not have to.
Once the user uploads the data we would just have to change the weight of metrics for whatever is the most important.
Comparing the results of the model year over year would even allow for a more accurate model in the future.
## Author
Mark Luszczynski
