
library(shiny)
library(tidyverse)
library(ggplot2)


load("data/spp_lease_results_list.Rdata")

area <- levels(as.factor(spp_results_list[[1]]$lease))
spp <- names(spp_results_list)
ui <- fluidPage(
  h1("Welcome to Oil Sands Risk Assessments for Migratory Birds: First Generation App"), 
  h2("This app creates plots and table showing risks to bird populations under different scenarios of oil sands development and climate change"), 
  
  h3("Please give it a minute while the data loads and creates the content"), 
  
  selectInput("area", "What assessment area are you interested in?", choices = area), 
  radioButtons("spp", "Select a species", 
               choiceNames = list(
                 "Ovenbird", 
                 "Swainson's Thrush", 
                 "Ruby-crowned Kinglet", 
                 "Alder Flycatcher"
               ),
               choiceValues = list(
                 "oven", 
                 "swth", 
                 "rcki", 
                 "alfl"
               )), 
  tableOutput("tabular"), 
  plotOutput("dens_plot") , 
  plotOutput("decline_plot"), 
  tableOutput("decline_table")
)

server <- function(input, output, session){
  # Bring in the necessary data and functions
  scenario_names <- c("baseline", "baseline_OS", "climate", "climate_OS")
  cbbPalette <- c("#56B4E9", "#009E73", "#F0E442", "#D55E00", "#0072B2", "#CC79A7", "#000000", "#E69F00")
  decline_list <- seq(0.02, 0.5, 0.01)
  
  probLoss_fxn_sim <- function(spp, baseline_scenario, comp_scenario){
    baseline <- spp %>% filter(scenario == baseline_scenario) 
    comp <- spp %>% filter(scenario == comp_scenario) 
    
    risk <- mean(sapply(1:10000, function(x){
      b <- sample(baseline$pop_size, 1)
      c <- sample(comp$pop_size, 1)
      ifelse(c < b, 1, 0)
    }))
    
    gain <- mean(sapply(1:10000, function(x){
      b <- sample(baseline$pop_size, 1)
      c <- sample(comp$pop_size, 1)
      ifelse(c > b, 1, 0)
    }))
    
    return(t(data.frame(risk, gain)))
  }
  
  pctDecline_fxn_sim <- function(spp, baseline_scenario, comp_scenario, prop_decline, num.sim){
    baseline <- spp %>% filter(scenario == baseline_scenario) 
    comp <- spp %>% filter(scenario == comp_scenario) 
    
    risk <- mean(sapply(1:num.sim, function(x){
      b <- sample(baseline$pop_size, 1)
      c <- sample(comp$pop_size, 1)
      ifelse(c/b < (1 - prop_decline), 1, 0)
    }))
    
    return(risk)
  }
  
  data_list <- spp_results_list
  
  tab <- reactive({
    selected_spp <- which(names(data_list) == input$spp)
    selected_area <- input$area
    data_spp <- data_list[[selected_spp]] %>% filter(lease == selected_area)
  })
  
  dectab <- reactive({
    do.call(cbind, lapply(2:length(scenario_names), function(i){
      sapply(1:length(decline_list), function(j){
        pctDecline_fxn_sim(spp = tab(), baseline_scenario = scenario_names[1], comp_scenario = scenario_names[i], prop_decline = decline_list[j], num.sim = 10000)
      })
    }))
  })
  
  output$tabular <- renderTable({
    table <- data.frame(
      outcome = c("Risk of loss", "Probability of gain"), 
      do.call(cbind, lapply(2:length(scenario_names), function(x){
        probLoss_fxn_sim(spp = tab(), baseline_scenario = "baseline", comp_scenario = scenario_names[x])
      })))
    colnames(table) <- c("Outcome", scenario_names[2:4])
    table
  }, caption = "Risk of population loss or probability of gain, relative to baseline scenario with no oil sands development")
  
  output$dens_plot <- renderPlot({
    ggplot(data = tab()) + geom_density(aes(x = pop_size, fill = scenario), alpha = 0.4) + 
      theme_classic() + 
      scale_fill_manual(values = cbbPalette[1:4], name = "Scenario", labels = c("Baseline, non-OS", "Baseline, OS", "Climate change, non-OS", "Climate change, OS")) + 
      xlab("\nPopulation size") + ylab("Probability density\n") + theme(axis.title.x = element_text(size = 15), axis.title.y = element_text(size = 15), 
                                                                        axis.text = element_text(size = 10), legend.text = element_text(size = 10), 
                                                                        legend.title = element_text(size = 15)) + 
      ggtitle("Density distributions of future population size estimates under uncertainty.")
  })
  
  output$decline_plot <- renderPlot({
    d <- dectab()
    colnames(d) <- scenario_names[2:4] 
    
    decline <- data.frame(decline = decline_list*100, d)
    spp_decline <- decline %>% 
      gather(scenario, response, baseline_OS:climate_OS, factor_key = TRUE)
    
    ggplot(data = spp_decline, aes(x = decline, y = response, group = scenario)) + 
      geom_line(aes(colour = scenario), linewidth = 1) + 
      scale_colour_manual(values = cbbPalette[2:4], name = "Comparison \nscenario", labels = c("Baseline, OS", "Climate change", "Climate change, OS")) + 
      theme_classic() + xlab("% Population loss relative to baseline \nwith no Oil Sands development") + ylab("Probability\n") + 
      theme(axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            axis.text = element_text(size = 10), legend.text = element_text(size = 10), 
            legend.title = element_text(size = 12)) + ylim(c(0, 1))
  }) 
  
  output$decline_table <- renderTable({
    decline <- data.frame(decline_pct = decline_list*100, dectab())
    colnames(decline) <- c("Percent decline", "Baseline OS", "Climate", "Climate OS")
    return(decline)
  })
}

shinyApp(ui, server)







