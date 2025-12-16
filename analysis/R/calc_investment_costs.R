library(ggplot2)
library(gdx)
require(dplyr)
options(dplyr.summarise.inform = FALSE)
library(tidyr)
library(quitte)
library(lusweave)
library(ggsci)
library(pals)
library(stringr)
library(ggpubr)
library(zoo)

component_order <- c(
    "BF-BOF",
    "DRI CC retrofit",
    "DRI-EAF",
    "EAF (secondary)",
    "BF CC retrofit"
    )

component_colors <- c(
  "EAF (secondary)" = "#44bb99",
  "DRI-EAF" = "#99ddff",
  "DRI CC retrofit" = "#77aadd",
  "BF-BOF" = "#323232",
  "BF CC retrofit" = "#747373"
)
#### HELPER FUNCTIONS

# Use the reference REMIND delta cap df and compare the total capacity additions
# (per tech) to the df calculated in the code
test_deltacap_calculation <- function(df_ref, df_calculated){

  df_ref_sum <- df_ref %>%
    group_by(region, period, all_te) %>%
    summarise(deltacap = sum(deltacap)) %>%
    ungroup()

  df_calculated_sum <- df_calculated %>%
    group_by(region, period, all_te) %>%
    summarise(deltacap = sum(deltacap)) %>%
    ungroup()

  df_compare <- df_ref_sum %>%
    left_join(df_calculated_sum, by = c("region", "period", "all_te"), suffix = c("_ref", "_calc")) %>%
    mutate(diff = deltacap_ref - deltacap_calc) %>%
    filter(period <= 2055, period >= 2025)

  df_diff <- df_compare %>% filter(abs(diff) > 1e-5)

  if (nrow(df_diff) > 0) {
    message("The following values show a substantial difference:")
    print(df_diff)
  }
}


calculate_final_cap_additions_steel <- function(df.deltacap_steel, df.deltacap_eaf) {
  # need to substract the eaf primary additions from the total eaf additions (to derive the secondary eaf investments)
  df.deltacap_all <- df.deltacap_steel %>%
    bind_rows(df.deltacap_eaf)

  df.deltacap_eaf <- df.deltacap_all %>%
    filter(all_te == "eaf") %>%
    mutate(opmoPrc = ifelse(is.na(opmoPrc), "sec", "PRI")) %>%
    pivot_wider(names_from = opmoPrc, values_from = deltacap, values_fill = 0.) %>%
    # sec eaf additions = substract pri eaf additions from total eaf additions
    mutate(sec = sec - PRI) %>%
    pivot_longer(cols = c("PRI", "sec"), names_to = "opmoPrc", values_to = "deltacap")

  #test: if any negative values for sec eaf additions, raise error
  if (any(df.deltacap_eaf$deltacap < -1e-6)) {
    print(df.deltacap_eaf %>% filter(deltacap < -1e-6))
    stop("Error: negative secondary eaf capacity additions calculated")
  }

  df.deltacap_all <- df.deltacap_all %>%
    filter(all_te != "eaf") %>%
    bind_rows(df.deltacap_eaf) 
  
  return(df.deltacap_all)
}

calc_total_investments <- function(gdx) {

  # initialize useful sets
  tePrc <- readGDX(gdx,"tePrc")
  tePrcAll <- tePrc

  tePrc2opmoPrc <- as.data.frame(readGDX(gdx,"tePrc2opmoPrc")) %>% 
    rename(all_te = tePrc)

  entyFE <- as.vector(readGDX(gdx, name="entyFE"))

  t <- readGDX(gdx,"ttot")
  t <- as.numeric(t[t >= 2010 & t <= 2100])

  region_to_filter <- "IND"

  #amount of DRI iron per ton of DRI steel
  relative_outflow_dri <- 1.06

  # get YEARLY capacity additions (Mt/yr).
  # we use this for all steel technologies, except for primary eafs, which need to be deduced from the steel production of this route.
  # delta cap(2030) corresponds to the yearly capacity additions between 2026 and 2030. No re-indexing of values needed:
  # this is consistent with the different definition of outflowPrc (which is over 2027.5 to 2032.5), as long as we consider
  # all capacity additions to come online in the middle of the time step.
  df.deltacap_steel <- as.quitte(readGDX(gdx, "vm_deltaCap", field = "l", restore_zeros = F)[,t,])  %>%
    filter(all_te %in% tePrcAll, region == region_to_filter) %>%
    select(region, period, all_te, value) %>%
    rename(deltacap = value) %>%
    group_by(region, all_te) %>%
    arrange(period) %>%
    ungroup()
  

  # in USD/t capacity
  df.CAPEX_steel <- as.quitte(readGDX(gdx, "vm_costTeCapital", field = "l", restore_zeros = F)[,t,tePrcAll]) %>%
      select(region, period, all_te, value) %>%
      filter(all_te %in% c("idr", "eaf", "bf", "bof", "bfcc", "idrcc")) %>%
      rename(capex = value)

  ## CALC STEEL CAPEX

  # we assume that DRI capacity additions always require the corresponding "primary" EAF capacity additions
  # these are calculated using the relative outflow of DRI to steel (1.06)
  df.deltacap_eaf <- df.deltacap_steel %>%
    filter(all_te == "idr") %>%
    mutate(deltacap = deltacap / relative_outflow_dri) %>%
    select(region, period, deltacap) %>%
    mutate(all_te = "eaf", opmoPrc = "PRI")


  # need to substract the eaf primary additions from the total eaf additions (to derive the secondary eaf investments)
  df.deltacap_all <- calculate_final_cap_additions_steel(df.deltacap_steel, df.deltacap_eaf)

  df.Inv_steel_all <- df.deltacap_all %>%
    mutate(component = case_when(
      all_te == "eaf" & opmoPrc == "sec" ~ "EAF (secondary)",
      all_te == "eaf" & opmoPrc == "PRI" ~ "DRI-EAF",
      all_te == "idr" ~ "DRI-EAF",
      all_te == "bfcc" ~ "BF CC retrofit",
      all_te == "idrcc" ~ "DRI CC retrofit",
      all_te == "bf" | all_te == "bof" ~ "BF-BOF",
      TRUE ~ NA_character_
    )) %>%
    left_join(df.CAPEX_steel, by = c("region","period", "all_te")) %>%
    mutate(value = deltacap * capex) %>%
    select(region, period, value, all_te, component) %>%
    group_by(region, period, component) %>%
    summarise(value = sum(value)) %>% 
    ungroup()

  #check that the calculated capacity additions match the REMIND values
  test_deltacap_calculation(df.deltacap_steel, df.deltacap_all)

  ### BRING EVERYTHING TOGETHER
  # values are given on a per year basis for the time step
  df.total_Inv <- df.Inv_steel_all %>%
    filter(period <= 2070, period >= 2025) %>%
    group_by(region, component) %>%
    #fill missing years
    complete(period = seq(2025, 2070, by=1)) %>%#, fill = list(value = 0)) %>%
    arrange(period) %>%
    # fill with correct value: value in 2030 covers 2026-2030
    fill(value, .direction = "up") %>%
    ungroup() %>%
    mutate(timespan = case_when(
      period == 2025 ~ "2025",
      period >= 2026 & period <= 2035 ~ "2026-2035",
      period >= 2036 & period <= 2040 ~ "2036-2040",
      period >= 2041 & period <= 2050 ~ "2041-2050",
      period >= 2051 & period <= 2070 ~ "2051-2070"
    ))

  df.Inv_overtimepans <- df.total_Inv %>%
    group_by(region, component, timespan) %>%
    # take mean and convert to billion USD/yr in 2024 (from 2017)
    summarise(value = mean(value) * 1000 * 1.2523) %>%
    ungroup() %>%
    mutate(period = timespan) %>%
    select(-timespan)


  return(df.Inv_overtimepans)
}

combine_investment_costs <- function(scenarios) {
  # scenarios: list of scenario objects, each with $gdx and $name
  # calc_fun: function to calculate investments, e.g. calc_total_investments
  dfs <- lapply(scenarios, function(scen) {
    calc_total_investments(scen$gdx) %>% mutate(scenario = scen$name)
  })
  # exclude a component if all values are zero
  df <- bind_rows(dfs)

  return(bind_rows(dfs))

}

plot_investment_costs <- function(df.inv_costs) {
  df.inv_costs$component <- factor(df.inv_costs$component, levels = component_order)
  df.inv_costs$scenario <- factor(df.inv_costs$scenario)


  figure_grey <- "#616161"
  # create custom x spacing
  df.inv_costs <- df.inv_costs %>%
    arrange(period, scenario) %>%
    mutate(x = (as.numeric(factor(period))-1) * (length(unique(scenario)) + 0) + as.numeric(factor(scenario)))  %>%
    ungroup()

  #remove components with all zero values
  df.inv_costs <- df.inv_costs %>%
    group_by(component) %>%
    filter(any(value != 0)) %>%
    ungroup()
  print(df.inv_costs, n=Inf)
  
  p <- ggplot(df.inv_costs, aes(x=x, y=value, fill=component)) +
    geom_bar(
      stat="identity",
      position="stack",
      width = 0.7,
      ) +
    geom_vline(xintercept = c(2.5, 4.5, 6.5, 8.5), color = figure_grey) +
    scale_fill_manual(values = component_colors) +
    labs(x="", y="Investments (billion USD/yr)", fill="Component") +
    theme_minimal(base_size = 13) +
    theme(
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      # axis.line = element_line(colour = "#6d6b6b"),
      legend.position = "top",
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
    )+
    coord_cartesian(clip = "off")

  unique_periods <- unique(df.inv_costs$period)
  for (i in seq_along(unique_periods)) {
    p <- p + annotate(
      "text",
      x = (i-1)*2 + 0.75 * (length(levels(df.inv_costs$scenario))),
      y = -3.8,
      label = unique_periods[i],
      size = 3.7,
      hjust = 0.5,
      color = figure_grey
    )
  }
  unique_scenarios <- unique(df.inv_costs$scenario)
  for (i in seq_along(unique_periods)) {
    for (j in seq_along(unique_scenarios)) {
      p <- p + annotate(
        "text",
        x = (i - 1)*1 * length(unique_scenarios) + j, # Position based on interaction order
        y = -1.5,
        label = unique_scenarios[j],
        size = 3.3,
        hjust = 0.5,
        color = figure_grey
      )
    }
  }

  show(p)
  ggsave(
    "./figs/investment_costs.png",
    plot = p,
    width = 180, height = 90, units = "mm", dpi = 300)
  ggsave(
    "./figs/investment_costs.svg",
    plot = p,
    width = 180, height = 90, unit = "mm")
  # return(p)
}