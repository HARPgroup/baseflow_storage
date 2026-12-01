####plotting Ce against groundwater outflow
#plot 1
source("https://raw.githubusercontent.com/HARPgroup/baseflow_storage/refs/heads/will_baseflow/TwoCompartmentModel.R")
ce_agwo_plot <- baseline_run %>%
  filter(
    is.finite(ce),
    is.finite(agwo),
    agwo > 0
  ) %>%
  mutate(
    period = ifelse(
      timestep <= warmup_days,
      "Recharge / warmup",
      "Recession"
    )
  )

ggplot(
  ce_agwo_plot,
  aes(
    x = agwo,
    y = ce,
    color = period
  )
) +
  geom_point() +
  geom_path() +
  labs(
    title = "Effective Recession Coefficient vs Groundwater Outflow",
    subtitle = "Ce = AGWO(t) / AGWO(t-1)",
    x = "Total groundwater outflow (in/day)",
    y = "Effective recession coefficient (Ce)",
    color = "Model period"
  ) +
  theme_minimal()

#plot 2
recession_ce_agwo <- baseline_run %>%
  filter(
    timestep > warmup_days,
    is.finite(ce),
    is.finite(agwo),
    agwo > 0
  )

ggplot(
  recession_ce_agwo,
  aes(
    x = agwo,
    y = ce
  )
) +
  geom_point() +
  geom_path() +
  labs(
    title = "Ce vs Groundwater Outflow During Recession",
    subtitle = "Following the end of external recharge",
    x = "Total groundwater outflow (in/day)",
    y = "Effective recession coefficient (Ce)"
  ) +
  theme_minimal()

###RECESSION DIAGNOSTICS BASED ON PLOTS
recession_diagnostics <- baseline_run %>%
  filter(timestep > warmup_days) %>%
  mutate(
    frac_upper = agwo1 / agwo,
    frac_lower = agwo2 / agwo,
    delta_ce = ce - lag(ce)
  ) %>%
  select(
    timestep,
    agws1,
    agws2,
    agwin2,
    agwo1,
    agwo2,
    agwo,
    frac_upper,
    frac_lower,
    ce,
    delta_ce
  )
#find biggest changes in Ce
recession_diagnostics %>%
  arrange(desc(abs(delta_ce))) %>%
  head(10)

###DIAGNOSTIC PLOT
#plot compartment contributions against total outflow
flow_contribution_plot <- recession_diagnostics %>%
  select(
    agwo,
    frac_upper,
    frac_lower
  ) %>%
  pivot_longer(
    cols = c(frac_upper, frac_lower),
    names_to = "compartment",
    values_to = "fraction"
  ) %>%
  mutate(
    compartment = recode(
      compartment,
      frac_upper = "Upper compartment",
      frac_lower = "Lower compartment"
    )
  )

ggplot(
  flow_contribution_plot,
  aes(
    x = agwo,
    y = fraction,
    color = compartment
  )
) +
  geom_line(linewidth = 1) +
  labs(
    title = "Compartment Contribution vs Groundwater Outflow",
    x = "Total groundwater outflow (in/day)",
    y = "Fraction of total groundwater outflow",
    color = "Compartment"
  ) +
  theme_minimal()



###DIAGNOSING STRANGE "TRANSITION BEHAVIOR###
############################################
## Ce vs Time During Recession
############################################

ce_time_plot <- baseline_run %>%
  filter(
    timestep > warmup_days,
    is.finite(ce)
  )

ggplot(
  ce_time_plot,
  aes(
    x = timestep,
    y = ce
  )
) +
  geom_line(linewidth = 0.8, color = "black") +
  geom_point(size = 1.5, color = "black") +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Effective Recession Coefficient vs Time",
    subtitle = "Following the end of external recharge",
    x = "Timestep (day)",
    y = "Effective recession coefficient (Ce)"
  ) +
  theme_minimal()


############################################
## Ce and AGWO vs Time
############################################

library(patchwork)

p1 <- ggplot(
  ce_time_plot,
  aes(x = timestep, y = ce)
) +
  geom_line(color = "black") +
  geom_point(size = 1) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Effective Recession Coefficient",
    x = NULL,
    y = "Ce"
  ) +
  theme_minimal()

p2 <- ggplot(
  ce_time_plot,
  aes(x = timestep, y = agwo)
) +
  geom_line(color = "steelblue") +
  geom_point(size = 1) +
  labs(
    title = "Total Groundwater Outflow",
    x = "Timestep (day)",
    y = "AGWO (in/day)"
  ) +
  theme_minimal()

p1 / p2



baseline_run %>%
  filter(
    timestep > warmup_days,
    agwo >= 0.012,
    agwo <= 0.015
  ) %>%
  select(
    timestep,
    agws1,
    agws2,
    agwin2,
    agwo1,
    agwo2,
    agwo,
    ce
  ) %>%
  print(n = Inf)


############################################
## Compartment Outflows and Transfer
############################################

library(dplyr)
library(tidyr)
library(ggplot2)

transition_plot <- baseline_run %>%
  filter(
    timestep >= 45,
    timestep <= 75
  ) %>%
  select(
    timestep,
    agwo1,
    agwo2,
    agwin2
  ) %>%
  pivot_longer(
    cols = c(agwo1, agwo2, agwin2),
    names_to = "component",
    values_to = "flow"
  ) %>%
  mutate(
    component = recode(
      component,
      agwo1 = "Upper compartment outflow",
      agwo2 = "Lower compartment outflow",
      agwin2 = "Transfer to lower compartment"
    )
  )

ggplot(
  transition_plot,
  aes(
    x = timestep,
    y = flow,
    color = component
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  geom_vline(
    xintercept = 58,
    linetype = "dashed"
  ) +
  labs(
    title = "Transition in Groundwater Outflow",
    subtitle = "Upper-compartment outflow reaches zero at day 58",
    x = "Timestep (day)",
    y = "Flow (in/day)",
    color = "Model component"
  ) +
  theme_minimal()

