#
#
#
#
#
#
#
#
#
#
#
#| context: setup
#| include: false

# Render in UTF-8 so symbols such as the degree sign survive on any machine,
# and parse English month names whatever the system language is.
for (loc in c("en_US.UTF-8", "C.UTF-8")) {
  if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break
}
invisible(Sys.setlocale("LC_TIME", "C"))

packages <- c("dplyr", "tidyr", "readr", "ggplot2", "plotly", "echarts4r", "htmltools")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}
invisible(lapply(packages, library, character.only = TRUE))

# Donut showing a score out of 10. The card heading supplies the title.
score_donut <- function(score) {
  data.frame(name = c("Score", "Remaining"), value = c(score, 10 - score)) |>
    e_charts(name) |>
    e_pie(
      value,
      radius = c("60%", "85%"),
      label = list(
        show = TRUE, position = "center", formatter = format(score, nsmall = 1),
        fontSize = 28, fontWeight = "bold", color = "#1e3435"
      ),
      labelLine = list(show = FALSE),
      itemStyle = list(borderRadius = 6, borderColor = "#fff", borderWidth = 2)
    ) |>
    e_color(c("#2d5e5b", "#e0e0e0")) |>
    e_legend(show = FALSE)
}
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| content: valuebox
#| title: "Sunshine per year"
#| icon: sun
#| color: light
list(value = "3,436 hrs")
#
#
#
#| content: valuebox
#| title: "Average daytime high"
#| icon: thermometer-half
#| color: light
# Mean of the monthly maximums across all districts and months
avg_daytime_high <- read_csv("./data/high_temps.csv", show_col_types = FALSE) |>
  select(-Districts) |>
  as.matrix() |>
  mean() |>
  round(1)
list(value = paste0(avg_daytime_high, "°C"))
#
#
#
#| content: valuebox
#| title: "Average annual rainfall"
#| icon: cloud-rain
#| color: light
# Mean of the yearly totals, 2003-2023
avg_annual_rain <- read_csv("./data/bw_rainfall.csv", show_col_types = FALSE) |>
  group_by(year) |>
  summarise(total = sum(precipitation)) |>
  pull(total) |>
  mean() |>
  round()
list(value = paste(avg_annual_rain, "mm"))
#
#
#
#| title: Natural Hazard Occurrence (%)
data.frame(
  Hazard = c("Storm", "Epidemic", "Drought", "Flood"),
  Percentage = c(5.6, 16.7, 22.2, 55.6)
) |>
  e_charts(Hazard) |>
  e_bar(Percentage, name = "Share", label = list(show = TRUE, position = "right")) |>
  e_flip_coords() |>
  e_color("#2d5e5b") |>
  e_x_axis(show = FALSE, max = 75) |>
  e_y_axis(axisTick = list(show = FALSE), axisLine = list(show = FALSE)) |>
  e_grid(top = 5, bottom = 5, left = 5, right = 35, containLabel = TRUE) |>
  e_tooltip() |>
  e_legend(show = FALSE)
#
#
#
#
#| title: Average Monthly Maximum Temperature by District (°C)
teals <- c("#1e3435", "#2d5e5b","#418186", "#77aeb2","#abcbcf")
temp <- read_csv("./data/high_temps.csv")
temp_long <- temp |>
  pivot_longer(cols = -Districts, names_to = "Month", values_to = "Temperature")

# Create an ordered factor for months
month_order <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
temp_long$Month <- factor(temp_long$Month, levels = month_order, ordered = TRUE)
p <- ggplot(temp_long, aes(x = Month, y = Districts, fill = Temperature, text = 
    paste("Temp:", Temperature, "°C", "<br>District: ", Districts, "<br>Month: ", Month))) +
  geom_tile() +
  scale_fill_gradient2(low = "#abcbcf", mid = "#418186", high = "#1e3435", midpoint = mean(temp_long$Temperature)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
  axis.title = element_text(family = "Helvetica", face = "bold", size = 10),
  axis.text = element_text(family = "Helvetica", size = 10)) +
  labs(x = NULL, y = NULL, fill = "°C")

ggplotly(p, tooltip = "text")
#
#
#
#| title: Rainfall every 5 days, 2003–2023

# Load rainfall data
df <- read_csv("./data/bw_rainfall.csv")

# Convert month + year to Date
df <- df %>%
  mutate(date = as.Date(paste(year, month, "01", sep = "-"), format = "%Y-%b-%d"))

# Plot rainfall
p <- ggplot(df, aes(x = date, y = precipitation, group = year)) +
  geom_line(alpha = 0.7, aes(text = paste0("Date: ", date, "<br>Rain: ", precipitation, " mm"))) +
  theme_minimal() +
  labs(
    x = NULL, y = "Precipitation (mm)"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title.x = element_text(size = 10, face = "bold"),
    axis.title.y = element_text(size = 10, face = "bold"),
    legend.position = "none"
  )

# Interactive
ggplotly(p, tooltip = "text")


#
#
#
#
#
#| title: Absolute Humidity by Month (g/m³)
# Load Data
data <- read_csv("./data/humidity_BW.csv")

# Create an ordered factor for months
month_order <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
data$Month <- factor(data$Month, levels = month_order, ordered = TRUE)

teals <- rev(c("#1e3435", "#2d5e5b", "#418186", "#77aeb2", "#abcbcf"))

data <- data |> 
  mutate(Fill_Color = cut(Measurement, breaks = 5, labels = teals, include.lowest = TRUE))

# Calculate the maximum measurement for the background bars
max_measurement <- max(data$Measurement)

# Create ggplot
p <- ggplot(data, aes(x = Month, y = Measurement, fill = Fill_Color, text = 
paste("Month: ", Month, "<br>Humidity: ", Measurement, "g/m³"))) +
  geom_col(aes(y = max_measurement), fill = "gray90", width = 0.8) + 
  geom_col(aes(fill = Fill_Color), width = 0.6) +
  scale_fill_identity() +  
  theme_classic() +
  labs(
    x = NULL,
    y = NULL
  ) +
  theme(
    plot.title = element_text(family = "Helvetica", face = "bold", size = 14, hjust = 0.5, color = "#1e3435"),
    axis.title = element_text(face = "bold.italic", size = 9),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none", 
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white")
  )

# Convert ggplot to plotly for interactivity
ggplotly(p, tooltip = "text")
#
#
#
#
#| title: GHG Emissions by Sector, 2021 (Mt CO₂e)

# Define data
sectors <- c("Land use", "Agriculture", "Energy", "Waste", "Industrial Processes")
amounts <- c(41.1, 14.2, 6.5, 0.2694, 0.2247)  # million tonnes CO2e, 2021
colors <- c("#1e3435", "#2d5e5b", "#418186", "#77aeb2", "#abcbcf")

# Calculate percentages
total <- sum(amounts)
percentages <- (amounts / total) * 100
labels <- paste0(sectors, "<br>", amounts, " Mt (", sprintf("%.1f%%", percentages), ")")

# Create interactive Plotly Donut Chart
donut_plotly <- plot_ly(
  labels = sectors, 
  values = amounts, 
  textinfo = "percent",
  textposition = "inside",
  text = labels, 
  hoverinfo = "text",
  marker = list(colors = colors),
  hole = 0.5,  # Creates the donut effect
  type = "pie"
) |>
  layout(
    margin = list(t = 20, b = 20, l = 20, r = 20),
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.05),
    uniformtext = list(minsize = 10, mode = "hide"),
    annotations = list(
      list(
        x = 0.5, y = 0.5,  
        text = "CO<sub>2</sub>e", 
        showarrow = FALSE,
        font = list(family = "Helvetica", face = "bold", size = 14, hjust = 0.5, color = "#1e3435")  
      )
    )
  )

# Show the interactive chart
donut_plotly
#
#
#
#
#
#
#| title: Vulnerability (/10)
score_donut(3.6)
#
#
#
#
#| content: valuebox
#| title: "Share of global GHG emissions, 2021"
#| icon: globe
#| color: light
list(value = "0.05%")
#
#
#
#
#| title: Hazard & Exposure (/10)
score_donut(3.8)
#
#
#
#
#
#| title: Daytime Land Surface Temperature, 2004–2020 (°C)
read_csv("./data/temperature_series.csv", show_col_types = FALSE) |>
  mutate(Date = as.Date(Year, format = "%b %d, %Y")) |>
  e_charts(Date) |>
  e_area(LST_Day, name = "Daytime LST", symbol = "none") |>
  e_color("#2d5e5b") |>
  e_tooltip(trigger = "axis") |>
  e_legend(show = FALSE) |>
  e_grid(top = 20, bottom = 10, left = 10, right = 20, containLabel = TRUE)
#
#
#
#
#| title: GHG Emissions by Gas, 2000–2021 (Mt CO₂e, excluding land use)
# A stacked area keeps the y axis meaningful: its height is total emissions
read_csv("./data/bw_ghg.csv", show_col_types = FALSE) |>
  mutate(across(-Year, ~ round(.x / 1e6, 2)), Year = as.character(Year)) |>
  e_charts(Year) |>
  e_area(CO2, name = "CO₂", stack = "ghg", symbol = "none") |>
  e_area(N20, name = "N₂O", stack = "ghg", symbol = "none") |>
  e_area(CH4, name = "CH₄", stack = "ghg", symbol = "none") |>
  e_area(FGas, name = "F-gases", stack = "ghg", symbol = "none") |>
  e_color(c("#1e3435", "#418186", "#abcbcf", "#d9a441")) |>
  e_tooltip(trigger = "axis") |>
  e_legend(top = 0) |>
  e_grid(top = 40, bottom = 10, left = 10, right = 20, containLabel = TRUE)
#
#
#
#
#
#| title: Overall Climate Risk (/10)
score_donut(4)
```
#
#
#| content: valuebox
#| title: "GHG growth per year, 1990–2021"
#| icon: bar-chart
#| color: light
list(value = "1.5%")
#
#
#
#
#| title: Lack of Coping Capacity (/10)
score_donut(4.6)
#
#
#
#
