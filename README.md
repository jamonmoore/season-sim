# Soccer Season Simulator

An R Shiny app that simulates thousands of seasons from a team's and an opponent's shot volume and shot quality, to show how much of a league table is skill and how much is luck.

## How it works
For each game, goals for each side are drawn as a binomial: number of shots x average xG per shot. Home and away games are set separately. The app repeats this over many seasons and plots:
- the distribution of season results (points and goal difference)
- trends across the simulated seasons
- where a given season falls within that distribution

## Inputs
Number of seasons (up to 10,000), games per side, and shots and xG per shot for the team and its opponent, home and away.

## Run it
```r
install.packages(c("shiny", "ggplot2", "tidyverse", "ggpubr", "scales"))
shiny::runApp()
```

## Notes
No data is needed. Defaults are illustrative, not from any specific team.

## How AI was used
Built iteratively with Claude: I described what I wanted, reviewed the results, and refined it over many rounds. I write R myself, so I also edited and extended the code by hand along the way.
