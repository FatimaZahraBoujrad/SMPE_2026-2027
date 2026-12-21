# Banana Exports by Country (1994–2005)

## Original Graph:

The original representation uses a 3D grouped bar chart to compare
banana exports across countries and years. However, the 3D perspective
makes comparing bar heights difficult, while the decorative background
and numerous colors create unnecessary visual complexity. The graph is
also difficult to read, particularly when comparing values across
different years.

**Checklist:** Check the checklist in the folder corresponding to this
graph.

## Improved Representation: Multi-series Line Chart

A 2D multi-series line chart provides a simpler representation. Each
country is represented by a line, with years on the horizontal axis and
export quantities on the vertical axis. This makes temporal trends and
differences between countries easier to identify, even if we trade
numerous curves ( more than 6) in one graph to make this.

### Synthetic Data

``` r
set.seed(42)

countries <- c(
  "Ecuador", "Philippines", "Costa Rica",
  "Colombia", "Guatemala", "Belgium",
  "Honduras", "USA", "UAE", "Panama", "Cameroon"
)

base <- c(
  5000000, 3800000, 4500000, 4200000,
  1500000, 700000, 2400000, 1300000,
  500000, 1000000, 300000
)

banana <- data.frame(
  Year = rep(1994:2005, times = length(countries)),
  Country = rep(countries, each = 12)
)

banana$Exports <- base[match(banana$Country, countries)] *
  (1 + 0.02 * (banana$Year - 1994)) *
  runif(nrow(banana), 0.92, 1.08)
```

### Improved Graph

``` r
ggplot(banana, aes(
  x = Year,
  y = Exports,
  color = Country,
  group = Country
)) +

  geom_line(linewidth = 0.9) +
  geom_point(size = 1.5) +

  scale_x_continuous(breaks = seq(1994, 2005, 2)) +

  scale_y_continuous(
    labels = function(x) format(x, big.mark = ",", scientific = FALSE)
  ) +

  labs(
    title = "Banana Exports by Country (1994–2005)",
    x = "Year",
    y = "Banana exports (tonnes)",
    color = "Country",

  ) +

  theme_minimal(base_size = 11) +

  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
```

![](figures/banana-plot-1.png)<!-- -->

# Total Brand Sales in Europe

## Original Graph: Criticism

The original graph uses a multi-series line chart to compare the annual
sales of three automotive brands. Although the chart type is
appropriate, the vertical axis starts at 400,000 instead of zero,
exaggerating the differences between brands. Furthermore, the axes lack
descriptive labels and units, and the title does not specify the period
covered.

**Checklist:** Check the checklist in the folder corresponding to this
graph.

## Improved Representation: Multi-series Line Chart

The line chart is retained because it is suitable for comparing temporal
trends. The improved version uses a vertical axis starting at zero,
explicit axis labels, distinct line styles and markers for annual
observations.

### Synthetic Data

``` r
sales <- data.frame(
  Year = rep(1997:2015, 3),
  Brand = rep(c("Audi", "BMW", "Mercedes-Benz"), each = 19),
  Sales = c(
    420,450,510,480,550,570,560,590,680,
    710,730,690,610,630,680,790,820,800,810,

    380,400,460,500,530,520,510,620,700,
    730,760,710,580,620,670,720,710,700,700,

    450,650,730,770,780,760,740,750,740,
    750,760,720,620,610,620,630,640,650,680
  )
)
```

### Improved Graph

``` r
ggplot(sales, aes(
  x = Year,
  y = Sales,
  color = Brand,
  linetype = Brand
)) +

  geom_line(linewidth = 1) +
  geom_point(size = 2) +

  scale_color_manual(values = c(
    "Audi" = "#D55E00",
    "BMW" = "#0072B2",
    "Mercedes-Benz" = "#333333"
  )) +

  scale_linetype_manual(values = c(
    "Audi" = "solid",
    "BMW" = "dashed",
    "Mercedes-Benz" = "dotdash"
  )) +

  scale_x_continuous(breaks = seq(1997, 2015, 2)) +

  scale_y_continuous(
    limits = c(0, 1000),
    breaks = seq(0, 1000, 200)
  ) +

  labs(
    title = "Annual Brand Sales in Europe (1997–2015)",
    x = "Year",
    y = "Total sales (thousands of vehicles)",
    color = "Brand",
    linetype = "Brand",

  ) +

  theme_minimal(base_size = 12) +

  theme(
    plot.title = element_text(face = "bold", size = 15),
    axis.title = element_text(face = "bold"),

  )
```

![](figures/sales-plot-1.png)<!-- -->

# Firearm-Related Murders in Florida

## Original Graph: Criticism

The original graph uses a line chart to show the evolution of
firearm-related murders in Florida. However, the vertical axis is
inverted, placing zero at the top and 1,000 at the bottom, which makes
the evolution difficult to interpret. The large red background also
distracts from the data, while the axis labels and units are
insufficiently explicit.

**Checklist:** Check the checklist in the folder corresponding to this
graph.

## Improved Representation: Line Chart with Event Annotation

A conventional 2D line chart is used, with the vertical axis restored to
its normal orientation. The decorative background is removed, and a
dashed vertical line highlights the enactment of the Stand Your Ground
law in 2005 without dominating the visualization.

### Synthetic Data

``` r
years <- 1990:2014

murders <- c(
  873, 800, 790, 800, 780,
  720, 680, 650, 620, 550,
  500, 510, 550, 570, 520,
  800, 830, 780, 720, 680,
  660, 680, 700, 710, 721
)

florida <- data.frame(
  Year = years,
  Murders = murders
)
```

### Improved Graph

``` r
ggplot(florida, aes(x = Year, y = Murders)) +

  geom_vline(
    xintercept = 2005,
    linetype = "dashed",
    color = "grey40",
    linewidth = 0.8
  ) +

  geom_line(
    color = "#2878A5",
    linewidth = 1.2
  ) +

  geom_point(
    color = "#2878A5",
    size = 2
  ) +

  annotate(
    "label",
    x = 2006,
    y = 950,
    label = "2005: Stand Your Ground law enacted",
    hjust = 0,
    size = 3,
    fill = "white"
  ) +

  scale_y_continuous(
    limits = c(0, 1000),
    breaks = seq(0, 1000, 200)
  ) +

  scale_x_continuous(
    breaks = seq(1990, 2015, 5)
  ) +

  labs(
    title = "Firearm-Related Murders in Florida (1990–2014)",
    x = "Year",
    y = "Number of firearm-related murders",
 
  ) +

  theme_minimal(base_size = 12) +

  theme(
    plot.title = element_text(face = "bold", size = 15),
    axis.title = element_text(face = "bold"),

  )
```

![](figures/florida-plot-1.png)<!-- -->

------------------------------------------------------------------------

*Note: All datasets used in the improved representations are synthetic
and generated and intended solely to illustrate the proposed
visualizations. They do not reproduce the original graphs’ actual
observations.*
