library(shiny)
library(ggplot2)
library(tidyverse)
library(ggpubr)
library(scales)

ui <- fluidPage(
    titlePanel("Soccer Season Simulator"),
    sidebarLayout(
        sidebarPanel(
            numericInput("num_seasons", "Number of Seasons (1-10000):", min = 1, max = 10000, value = 100),
            div(style = "padding:10px; background-color: #EAECEE;",
                h4("Home Games", style = "font-weight: 600"),
                numericInput("home_num_games", "Number of Games (1-20):", min = 1, max = 20, value = 17),
                numericInput("home_team1_shots", "Team Shots:", min = 0, max = 100, value = 12),
                numericInput("home_team1_xg", "Team xG per Shot:", min = 0, max = 1, value = 0.11),
                numericInput("home_team2_shots", "Opponent Shots:", min = 0, max = 100, value = 12),
                numericInput("home_team2_xg", "Opponent xG per Shot:", min = 0, max = 1, value = 0.11),
            ),
            div(style = "padding:10px; background-color: #EAECEE;",
                h4("Away Games", style = "font-weight: 600"),
                numericInput("away_num_games", "Number of Games (1-20):", min = 1, max = 20, value = 17),
                numericInput("away_team1_shots", "Team Shots:", min = 0, max = 100, value = 12),
                numericInput("away_team1_xg", "Team xG per Shot:", min = 0, max = 1, value = 0.11),
                numericInput("away_team2_shots", "Opponent Shots:", min = 0, max = 100, value = 12),
                numericInput("away_team2_xg", "Opponent xG per Shot:", min = 0, max = 1, value = 0.11),
            ),
            actionButton("simulate", "Simulate Games")
        ),
        mainPanel(
            plotOutput("results_plot", height = "600px"),
            htmlOutput("total_points_text"),
            plotOutput("trend_plot", height = "600px"),
            plotOutput("season_plot", height = "600px")
        )
    )
)

server <- function(input, output, session) {
    results <- eventReactive(input$simulate, {
        simulate_games(input$num_seasons, input$home_num_games, input$home_team1_shots, input$home_team1_xg, input$home_team2_shots, input$home_team2_xg,
                       input$away_num_games, input$away_team1_shots, input$away_team1_xg, input$away_team2_shots, input$away_team2_xg)
    })

    output$results_plot <- renderPlot({

        #df <- results() %>%
        #    mutate(Outcome = ifelse(Wins == 1, "Win", ifelse(Draws == 1, "Draw", "Loss")),
        #           Count = 1)

        #df %>%
        #    group_by(Outcome) %>%
        #    summarise(Count = n(),
        #              Points = sum(Points)) %>%
        #ggplot(aes(y = Outcome, x = Count)) +
        #    geom_bar(stat = "identity") +
        #    geom_text(
        #        aes(label = Count), hjust = -1
        #    ) +
        #    geom_text(aes(label = Points), color = "white",
        #        hjust = 2
        #    ) +
        #    labs(title = "Season Results", x = "Count", y = "Outcome")

        df <- results() %>%
            group_by(Season) %>%
            summarise(Points = sum(Points))

        ggplot(df, aes(x = Points)) +
            geom_histogram(binwidth = 1, color = "black", fill = "lightblue") +
            scale_y_continuous(breaks= pretty_breaks()) +
            #labs(x = "Points", y = "Seasons") +
            labs(title = paste0(input$num_seasons, " Season Simulations Points"), x = "Points", y = "Seasons") +
            theme(plot.title = element_text(size=24),
                  axis.text = element_text(size=16),
                  axis.title=element_text(size=20))

    })

    output$trend_plot <- renderPlot({

        df <- results() %>%
            arrange(Season, Game) %>%
            group_by(Season) %>%
            summarise(Points = sum(Points),
                      PPG = mean(Points),
                      Goals_For = sum(Goals_For),
                      Goals_Against = sum(Goals_Against),
                      Wins = sum(Wins),
                      Draws = sum(Draws),
                      Losses = sum(Losses)) %>%
            ungroup() %>%
            mutate(Points_Mean = cummean(Points),
                   PPG_Mean = cummean(Points),
                   Goals_For_Mean = cummean(Goals_For),
                   Goals_Against_Mean = cummean(Goals_Against),
                   Wins_Mean = cummean(Wins),
                   Draws_Mean = cummean(Draws),
                   Losses_Mean = cummean(Losses))

        ggplot(df, aes(x = Season)) +
            geom_line(aes(y = Wins_Mean), size = 2, color = "green") +
            geom_line(aes(y = Draws_Mean), size = 2, color = "blue") +
            geom_line(aes(y = Losses_Mean), size = 2, color = "red") +
            #ylim(30, 60) +
            labs(x = "Seasons", y = "Cumulative Wins/Draws/Losses Mean") +
            theme(axis.text = element_text(size=16),
                  axis.title=element_text(size=20))

    })

    output$season_plot <- renderPlot({

        df <- results() %>%
            arrange(Season, Game) %>%
            group_by(Season) %>%
            summarise(Points = sum(Points),
                      PPG = mean(Points),
                      Goals_For = sum(Goals_For),
                      Goals_Against = sum(Goals_Against),
                      Wins = sum(Wins),
                      Draws = sum(Draws),
                      Losses = sum(Losses)) %>%
            ungroup() %>%
            mutate(Goal_Diff = Goals_For - Goals_Against)

        #ggplot(df, aes(x = Goal_Diff, y = Points)) +
        #    #geom_point() +
        #    geom_count() +
        #    geom_smooth(method=lm , color="blue", fill="#69b3a2", se=TRUE) +
        #    stat_cor(method = "pearson", aes(label = paste(after_stat(r.label), ..rr.label.., ..p.label.., sep = "~`,`~")), label.x = -5, label.y = 70) +
        #    #xlim(10, 80) +
        #    labs(x = "Goal Differential", y = "Points") +
        #    theme(axis.text = element_text(size=16),
        #          axis.title=element_text(size=20))

        ggplot(df, aes(x = Goal_Diff)) +
            geom_histogram(binwidth = 1, color = "black", fill = "pink") +
            scale_y_continuous(breaks= pretty_breaks()) +
            labs(title = paste0(input$num_seasons, " Season Simulations Goal Differential"), x = "Goal Differential", y = "Seasons") +
            theme(plot.title = element_text(size=24),
                  axis.text = element_text(size=16),
                  axis.title=element_text(size=20))

    })

    output$total_points_text <- renderText({
        total_points <- sum(results()$Points) / input$num_seasons
        points_per_game <- sum(results()$Points) / input$num_seasons / (input$home_num_games + input$away_num_games)
        goals_for_per_season <- sum(results()$Goals_For) / input$num_seasons
        goals_against_per_season <- sum(results()$Goals_Against) / input$num_seasons
        wins_per_season <- sum(results()$Wins) / input$num_seasons
        draws_per_season <- sum(results()$Draws) / input$num_seasons
        losses_per_season <- sum(results()$Losses) / input$num_seasons

        paste("<table>
                <tr>
                    <td><h3>Average Points:</h3></td><td>&nbsp;&nbsp;&nbsp;</td>
                    <td><h3><b>", round(total_points, 1), "</b></h3></td>
                    <td>&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;</td>
                    <td><h3>Average Wins:</h3></td><td>&nbsp;&nbsp;&nbsp;</td>
                    <td><h3><b>", round(wins_per_season, 1), "</b></h3></td>
                </tr>
                <tr>
                    <td><h3>Points per Game:</h3></td><td>&nbsp;&nbsp;&nbsp;</td>
                    <td><h3><b>", round(points_per_game, 2), "</b></h3></td>
                    <td>&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;</td>
                    <td><h3>Average Draws:</h3></td><td>&nbsp;&nbsp;&nbsp;</td>
                    <td><h3><b>", round(draws_per_season, 1), "</b></h3></td>
                </tr>
                <tr>
                    <td><h3>Average Goals For:</h3></td><td>&nbsp;&nbsp;&nbsp;</td>
                    <td><h3><b>", round(goals_for_per_season, 1), "</b></h3></td>
                    <td>&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;</td>
                    <td><h3>Average Losses:</h3></td><td>&nbsp;&nbsp;&nbsp;</td>
                    <td><h3><b>", round(losses_per_season, 1), "</b></h3></td>
                </tr>
                <tr>
                    <td><h3>Average Goals Against:</h3></td><td>&nbsp;&nbsp;&nbsp;</td>
                    <td><h3><b>", round(goals_against_per_season, 1), "</b></h3></td>
                </tr>
              </table>")
    })

}

# Function to simulate a game
simulate_game <- function(team1_shots, team1_xg, team2_shots, team2_xg) {
    team1_goals <- rbinom(1, team1_shots, team1_xg)
    team2_goals <- rbinom(1, team2_shots, team2_xg)

    if (team1_goals > team2_goals) {
        return(c(GF = team1_goals, GA = team2_goals, Wins = 1, Draws = 0, Losses = 0, Points = 3))
    } else if (team1_goals < team2_goals) {
        return(c(GF = team1_goals, GA = team2_goals, Wins = 0, Draws = 0, Losses = 1, Points = 0))
    } else {
        return(c(GF = team1_goals, GA = team2_goals, Wins = 0, Draws = 1, Losses = 0, Points = 1))
    }
}

# Function to simulate a season of games
simulate_games <- function(num_seasons, home_num_games, home_team1_shots, home_team1_xg, home_team2_shots, home_team2_xg, away_num_games, away_team1_shots, away_team1_xg, away_team2_shots, away_team2_xg) {
    #results <- data.frame(Season = 1:num_seasons, Game = 1:num_games, Wins = 0, Draws = 0, Losses = 0, Points = 0)

    for (i in 1:num_seasons) {
        home_results <- NULL
        away_results <- NULL

        #browser()

        if (home_num_games > 0) {
            for (j in 1:home_num_games) {
                game_results <- simulate_game(home_team1_shots, home_team1_xg, home_team2_shots, home_team2_xg)

                if (i == 1 & j == 1) {
                    home_results <- data.frame(Season = i, Game = j, Location = "Home", Goals_For = game_results["GF"], Goals_Against = game_results["GA"], Wins = game_results["Wins"], Draws = game_results["Draws"], Losses = game_results["Losses"], Points = game_results["Points"])
                } else {
                    temp_results <- data.frame(Season = i, Game = j, Location = "Home", Goals_For = game_results["GF"], Goals_Against = game_results["GA"], Wins = game_results["Wins"], Draws = game_results["Draws"], Losses = game_results["Losses"], Points = game_results["Points"])

                    home_results <- rbind2(home_results, temp_results)
                }
            }
        }

        if (away_num_games > 0) {
            for (j in 1:away_num_games) {
                game_results <- simulate_game(away_team1_shots, away_team1_xg, away_team2_shots, away_team2_xg)

                if (i == 1 & j == 1) {
                    away_results <- data.frame(Season = i, Game = j, Location = "Away", Goals_For = game_results["GF"], Goals_Against = game_results["GA"], Wins = game_results["Wins"], Draws = game_results["Draws"], Losses = game_results["Losses"], Points = game_results["Points"])
                } else {
                    temp_results <- data.frame(Season = i, Game = j, Location = "Away", Goals_For = game_results["GF"], Goals_Against = game_results["GA"], Wins = game_results["Wins"], Draws = game_results["Draws"], Losses = game_results["Losses"], Points = game_results["Points"])

                    away_results <- rbind2(away_results, temp_results)
                }
            }
        }

        if (i == 1) {
            results <- rbind2(home_results, away_results)
        } else {
            results <- rbind2(results, home_results)
            results <- rbind2(results, away_results)
        }

        if (i %% 100 == 0) {
            print (i)
        }
    }

    rownames(results) <- NULL

    return(results)
}

shinyApp(ui, server)