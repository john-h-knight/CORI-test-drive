# setup -------------------------------------------------------------------

# load libraries
library(tidyverse)
library(cori.charts)
library(here)
library(rsvg)
library(tidycensus)

# install.packages("devtools")
# commenting out because cori.charts was previously installed
# devtools::install_github("ruralinnovation/cori.charts")

# load Lato and Bitter fonts
cori.charts::load_fonts()

# load data included in cori.charts
data(cori_poverty)

# horizontal bar chart ----------------------------------------------------

# plot population living below the poverty level
fig <- cori_poverty %>%
  ggplot2::ggplot(
    aes(
      estimate_below_poverty_level_2019,
      # Make RIN communities appear in descending order
      # based upon their population below the poverty level
      reorder(rin_community, estimate_below_poverty_level_2019)
    )
  ) +
  # Set the bar color the the CORI "Emerald" color
  ggplot2::geom_col(fill = cori_colors["Emerald"]) +
  # Add data labels to the bars
  geom_text(
    aes(
      # You can adjust the scales function depending on the desired
      # number format (e.g., percent, dollar, etc.)
      label = scales::number(
        estimate_below_poverty_level_2019,
        # accuracy determines what number to round to 
        # (e.g., accuracy = 0.01 will show 2 decimal places)
        accuracy = 1,
        # big.mark determines the character used between 
        # every 3 digits to separate thousands
        big.mark = ","
      )
    ),
    fontface = "bold",
    # Provide spacing between the data label and the bar position
    hjust = -.2,
    # Data labels need to have their font family explicitly set to "Lato"
    family = "Lato"
  ) +
  ggplot2::scale_x_continuous(
    # labels determines whether tick labels are shown
    labels = NULL,
    # You can provide an expansion multiplier to the axis to ensure that
    # data labels will have enough space
    expand = expansion(mult = c(0, .25))
  ) +
  # Call the horizontal bar theme to pull in default CORI theming
  theme_cori_horizontal_bars() +
  # Provide Title, subtitle, etc.
  ggplot2::labs(
    title = "Population living below the poverty level",
    subtitle = "For select RIN communities (2019)",
    y = NULL,
    x = NULL,
    caption = "Source: ACS 5-year estimates (2019)"
  )

# view plot
fig

# Always design a viz off a saved export
# Fixed dimensions are so important when designing!
cori.charts::save_plot(
  fig,
  here("images/pop_below_pov_level.png")
)

# pull ACS data for WI -------------------------------------------------------

# population estimate, total, income in the past 12 months below poverty level
wi_poverty <- get_acs(geography = "county",
                      variables = "B17001_002E",
                      year = 2023,
                      state = "wisconsin")

# population estimate, total
wi_total <- get_acs(geography = "county",
                    variables = "B01001_001",
                    year = 2023,
                    state = "wisconsin")

# wrangle WI ACS data --------------------------------------------------------

# join the poverty and total population estimates
wi <- wi_total %>%
  # join using county name
  left_join(wi_poverty, by = "NAME") %>%
  # rename columns after joining added suffix
  rename(pop_total = "estimate.x",
         pop_poverty = "estimate.y") %>%
  # keep only the relevant columns
  select(NAME,
         pop_total,
         pop_poverty) %>%
  # calculate percent of population below poverty level
  mutate(percent_poverty = round((pop_poverty/pop_total)*100, 1)) %>%
  # filter for counties with a similar total population to Door County
  filter(pop_total > 25000,
         pop_total < 35000) %>%
  # extract the county name
  mutate(county = sub(" County.*", "", NAME)) %>%
  # keep all columns except NAME
  select(!NAME) %>%
  # move county column to the left
  relocate(county, .before = pop_total)
  

# plot WI ACS data --------------------------------------------------------

# plot population living below the poverty level in WI, by select county
fig2 <- wi %>%
  # add column for color highlighting
  mutate(color = if_else(county == "Door", "#00825B", "#E0E2E3")) %>%
  # use color column for fill
  ggplot(
    aes(percent_poverty,
        reorder(county, percent_poverty),
        fill = color
        )
  ) +
  geom_col() +
  # fill the bars using hex values in color column
  scale_fill_identity() +
  # Add data labels to the bars
  geom_text(
    aes(
      # You can adjust the scales function depending on the desired
      # number format (e.g., percent, dollar, etc.)
      label = scales::number(
        percent_poverty,
        # accuracy determines what number to round to 
        # (e.g., accuracy = 0.01 will show 2 decimal places)
        accuracy = 0.1
        )
    ),
    fontface = "bold",
    # Provide spacing between the data label and the bar position
    hjust = -.2,
    # Data labels need to have their font family explicitly set to "Lato"
    family = "Lato"
  ) +
  scale_x_continuous(
    # labels determines whether tick labels are shown
    labels = NULL,
    # You can provide an expansion multiplier to the axis to ensure that
    # data labels will have enough space
    expand = expansion(mult = c(0, .25))
  ) +
  # Call the horizontal bar theme to pull in default CORI theming
  theme_cori_horizontal_bars() +
  # Provide Title, subtitle, etc.
  labs(
    title = "Door County has fewer people living in poverty compared to
    other similarly sized counties in Wisconsin",
    subtitle = "Percent of population living below the poverty level in
    counties with 25,000 to 35,000 people",
    y = NULL,
    x = NULL,
    caption = "Source: ACS 5-year estimates (2023)"
  )

# view plot
fig2

# Always design a viz off a saved export
# Fixed dimensions are so important when designing!
cori.charts::save_plot(
  fig2,
  here("images/pop_below_pov_level_wi.png")
  )