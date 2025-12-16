require(ggplot2)
require(tidyverse)
require(mrremind)
require(magclass)
require(waterfalls)

library(dplyr)
library(gridExtra)
library(grid)
library(purrr)
library(waterfalls)
library(ggpubr)


require("quitte")
library("quitte")


calc_em <- function(df) {
  df %>%
    filter(grepl("Emi|CO2|Energy|Demand|Industry|Steel|+",
                # "Emi|CO2|Energy|Demand|Industry|Steel", # if we want the breakdown of what kind of liquids etc
                 variable,
                 ignore.case = TRUE, 
                 fixed = TRUE)) %>%
    filter(between(period, 2025, 2070), region == "IND") %>%
    select(-model) %>%
    #add up the different components: solid, liquids ..
    group_by(period, scenario, region) %>%
    summarise(total_CO2_yearly = sum(value, na.rm = TRUE))
}

calc_prod <- function(df) {
  df %>%
    filter(grepl("Production|Industry|Steel|+",
                 variable,
                 ignore.case = TRUE, 
                 fixed = TRUE)) %>%
    filter(between(period, 2025, 2070), region == "IND") %>%
    select(-model) %>%
    #add up the different production routes
    group_by(period, scenario, region) %>%
    summarise(total_prod_yearly = sum(value, na.rm = TRUE))
}

calc_elec <- function(df) {
  df %>%
    filter(grepl("FE|Industry|Steel|Secondary|Electricity",
                 variable,
                 ignore.case = TRUE, 
                 fixed = TRUE)) %>%
    filter(between(period, 2025, 2070), region == "IND") %>%
    select(-model) %>%
    rename(electricity_steel_yearly = value)
}

# to get scope 2 emissions, need electricity emissions
#REMIND;SSP2IndiaHigh-NPi2025;IND;Emi|CO2|Energy|Supply|+|Electricity w/ couple prod;Mt CO2/yr;587.0806628;789.2697774;1008.3290034;1223.333568;1435.29001;1711.6185614;1599.0953399;1593.3938761;1371.4996223;1116.6763718;903.9315631;534.2849432;219.7171536;180.1980154;199.1405358;220.6890231;273.4781189;267.1280625;183.8460658;


calc_steel_prod_intensity <- function(df) {
    df_em <- calc_em(df)
    df_prod <- calc_prod(df)

    print(df_prod)

    df_intensity <- df_em %>%
      left_join(df_prod, by = c("period", "scenario", "region"), suffix = c("_em", "_prod")) %>%
      mutate(intensity = total_CO2_yearly / total_prod_yearly) %>%
      select(period, scenario, region, intensity)
}

combine_em_intensity <- function(scenarios) {
  # scenarios: list of scenario objects, each with $df and $name
  dfs <- lapply(scenarios, function(scen) {
    calc_steel_prod_intensity(read.quitte(scen$mif)) %>% mutate(scenario = scen$name)
  })
  df <- bind_rows(dfs)
  return(df)
}


plot_emission_intensity <- function(df_intensity) {

  figure_grey <- "#616161"
  annotation_data <- df_intensity %>%
    filter(period %in% c(2035,2050))

  p <- ggplot(df_intensity, aes(x=period, y=intensity, color=scenario)) +
    geom_line(size=0.8) +
    geom_vline(xintercept = c(2035, 2050), color="grey") +
    geom_point(data=annotation_data, size=1.5) +
    geom_text(data=annotation_data,
              aes(x = period, y = intensity, label = round(intensity, 2)),
              color = figure_grey,
              vjust=0,
              hjust = -0.2,
              size=3) +
    labs(x="", y="Emission intensity (tCO2/tsteel)", color="Scenario") +
    scale_color_manual(values = c("Curr_Pol" = "#a50606", "NZ2070" = "#0004ff")) +
    theme_minimal(base_size = 13) +
    scale_x_continuous(breaks = seq(2025, 2070, 5)) +
    theme(legend.position = "top",
          legend.title = element_blank(),
            axis.text = element_text(color = figure_grey),
            axis.title = element_text(color = figure_grey),
            panel.grid.minor = element_blank(),
            panel.grid.major.x = element_blank(),
            # panel.grid.major.y = element_line(color = figure_grey, size = 0.2),
            plot.title = element_text(color = figure_grey),
            plot.subtitle = element_text(color = figure_grey),
            plot.caption = element_text(color = figure_grey),
            legend.text = element_text(color = figure_grey)
          )

  show(p)

  ggsave(
    "./figs/em_intensity.png",
    plot = p,
    width = 180, height = 90, units = "mm", dpi = 300)
  ggsave(
    "./figs/em_intensity.svg",
    plot = p,
    width = 180, height = 90, unit = "mm")
}