# Contributing to a Basic R Shiny App


NOTE: This was created by AI as something we can either follow or not, but I thought it did a decent job of setting up a model.


Thank you for contributing! This guide describes a simple, reusable way to organize an R Shiny application with maps, charts, data loading, and feature engineering. It is intended for beginner-friendly projects while leaving room for the app to grow.

## Recommended project structure

```text
my-shiny-app/
├── app.R
├── R/
│   ├── load_data.R
│   ├── feature_engineering.R
│   ├── plotting_functions.R
│   └── map_functions.R
├── data/
│   ├── raw_data.csv
│   └── boundaries.geojson
├── scripts/                  # Optional offline preprocessing scripts
│   └── prepare_data.R
├── www/
│   ├── styles.css
│   └── logo.png
├── tests/                    # Optional automated tests
│   └── testthat/
├── renv.lock                 # Optional dependency lockfile
└── README.md
```

The project may begin with only `app.R`, `R/`, `data/`, and `www/`. Add the optional folders when the app needs them.

## What belongs where

### `app.R`: assemble and run the app

Use `app.R` as the entry point. It should:

- load required packages;
- source helper files from `R/`;
- load and prepare data that is shared by all users;
- define the user interface (`ui`);
- define the server function (`server`); and
- call `shinyApp(ui, server)`.

Keep long data transformations, plotting logic, and map-building logic out of `app.R`. Moving those details into small functions makes the app easier to read, test, and maintain.

```r
library(shiny)
library(dplyr)
library(ggplot2)
library(leaflet)

source("R/load_data.R")
source("R/feature_engineering.R")
source("R/plotting_functions.R")
source("R/map_functions.R")

# Runs once when the R process starts and is shared by all sessions.
raw_data <- load_data()
app_data <- engineer_features(raw_data)

ui <- fluidPage(
  titlePanel("My Mapping Dashboard"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "region",
        "Select a region:",
        choices = sort(unique(app_data$region))
      )
    ),
    mainPanel(
      leafletOutput("map"),
      plotOutput("graph")
    )
  )
)

server <- function(input, output, session) {
  filtered_data <- reactive({
    req(input$region)
    app_data |>
      filter(region == input$region)
  })

  output$map <- renderLeaflet({
    create_map(filtered_data())
  })

  output$graph <- renderPlot({
    create_plot(filtered_data())
  })
}

shinyApp(ui, server)
```

For a larger app, `ui` and `server` may be split into separate files or organized into Shiny modules. Keep `app.R` as the place where those pieces are assembled.

### `R/load_data.R`: read source data

Put functions that read files, databases, or APIs here. A loading function should return data in a predictable format and give a useful error when required input is unavailable.

```r
load_data <- function(path = "data/raw_data.csv") {
  if (!file.exists(path)) {
    stop("Required data file was not found: ", path)
  }

  read.csv(path, stringsAsFactors = FALSE)
}
```

Avoid scattering file-reading calls throughout the server. Centralized loading makes data sources easier to replace and problems easier to diagnose.

Do not commit passwords, access tokens, or other secrets. Read them from environment variables or another secure configuration method.

### `R/feature_engineering.R`: prepare analysis-ready data

Put reusable cleaning and transformation functions here. Examples include:

- renaming or selecting columns;
- parsing dates;
- handling missing values;
- creating categories or calculated fields;
- joining lookup tables; and
- converting coordinates or spatial objects.

Prefer functions that accept a data object and return a new data object. This makes them easier to test and reuse.

```r
engineer_features <- function(data) {
  data |>
    mutate(
      event_date = as.Date(event_date),
      rate = if_else(population > 0, count / population, NA_real_)
    )
}
```

Feature engineering that is the same for every user should normally happen once when the app starts or in an offline preprocessing script. Transformations that depend on user input belong in reactive server code.

### `R/plotting_functions.R` and `R/map_functions.R`: build outputs

Put reusable visualization functions in these files. These functions should receive prepared data and return a plot, map, or other output object.

```r
create_plot <- function(data) {
  ggplot(data, aes(x = event_date, y = rate)) +
    geom_line() +
    labs(x = NULL, y = "Rate") +
    theme_minimal()
}
```

Keep Shiny-specific rendering calls such as `renderPlot()` and `renderLeaflet()` in the server. Keep the code that constructs the plot or map in helper functions.

### `www/`: browser assets

Store files served directly to the browser in `www/`, including CSS, logos, icons, and other static assets. Refer to them by filename in the UI, for example `tags$link(rel = "stylesheet", href = "styles.css")`.

## UI responsibilities

The UI defines what the user sees and which inputs and outputs are available. UI code should contain:

- page layout and navigation;
- input controls such as selectors, sliders, and buttons;
- output placeholders such as `plotOutput()` and `leafletOutput()`;
- labels, help text, and accessibility-friendly descriptions; and
- links to styles and other static assets.

Every input and output ID must be unique and should clearly describe its purpose. The UI should not perform data loading, feature engineering, or other business logic.

## Server responsibilities

The server connects user input to app behavior. Server code should contain:

- reactive filtering or calculations based on user input;
- input validation with tools such as `req()` and `validate()`;
- output rendering with functions such as `renderPlot()` and `renderLeaflet()`;
- session-specific state; and
- calls to reusable data, plotting, and mapping functions.

Keep reactive expressions small and give them descriptive names. If the same reactive result is used by several outputs, calculate it once in a shared reactive expression rather than repeating the work.

## Static or reactive? A practical rule

Ask one question: **Does this result change when the user changes an input?**

| Situation | Where it belongs | Typical examples |
| --- | --- | --- |
| Same for every user and every interaction | Outside `server`, or in an offline pipeline | Reading a shared file, fixed joins, standard cleaning, spatial conversion |
| Depends on a Shiny input | Inside `server` in `reactive()`, `eventReactive()`, or a render function | Filtering by region, selecting a date range, changing a metric |
| Specific to one user's session | Inside `server` | Uploaded files, bookmarks, temporary selections |
| Expensive and rarely changes | Prefer offline preprocessing; otherwise load once and consider caching | Large joins, geospatial simplification, model fitting |

Code outside `server` runs once per R process and can be shared across user sessions. Code inside `server` runs separately for each session. Therefore:

- do not put user-specific or mutable data in shared global objects;
- do not repeat expensive fixed work inside reactive expressions;
- use `reactive()` for values that should update automatically;
- use `eventReactive()` or `observeEvent()` when work should occur only after a specific event, such as clicking a button; and
- use `reactiveVal()` or `reactiveValues()` only for state that needs to change over time.

## Optional preprocessing pipeline

If data preparation is slow, complex, or independent of user input, move it into `scripts/prepare_data.R`. Run the script before starting or deploying the app, and save a compact, analysis-ready result for the app to load.

```r
# scripts/prepare_data.R
source("R/load_data.R")
source("R/feature_engineering.R")

prepared_data <- load_data("data/raw_data.csv") |>
  engineer_features()

saveRDS(prepared_data, "data/app_data.rds")
```

The app can then load the prepared file once:

```r
app_data <- readRDS("data/app_data.rds")
```

Document how and when the prepared file must be regenerated. Commit it only if the data license, repository size, and team workflow allow that. For a more formal pipeline with tracked dependencies, consider a package such as `targets`.

## Coding conventions

- Follow a consistent R style, preferably the tidyverse style guide.
- Use `snake_case` for objects, functions, and Shiny IDs.
- Name functions with verbs that describe their action, such as `load_data()`, `engineer_features()`, and `create_map()`.
- Write small functions with one clear responsibility.
- Prefer explicit arguments over relying on global variables inside helper functions.
- Use relative project paths; do not add paths tied to one contributor's computer.
- Use `<-` for assignment and either the base R pipe (`|>`) or the magrittr pipe (`%>%`) consistently.
- Add short comments to explain *why* a decision was made, not to restate obvious code.
- Validate required inputs and fail with messages that help a contributor fix the problem.
- Keep secrets, private data, generated cache files, and local session files out of version control.
- Record package dependencies. For reproducible deployments, consider using `renv` and updating `renv.lock` when dependencies change.
- Format and lint code before submitting when the project uses tools such as `styler` or `lintr`.

## Testing changes

At minimum, run the app locally and check that:

- the app starts without warnings or errors;
- all inputs update the intended outputs;
- maps and charts handle empty or missing data gracefully;
- labels and legends are understandable;
- the layout remains usable at common window sizes; and
- the app does not expose secrets or private data.

When automated tests are present, add or update tests for changed helper functions. Pure functions in `R/` are usually the easiest place to begin testing with `testthat`. Interactive behavior can later be tested with tools such as `shinytest2`.

## Contribution workflow

1. Create a short-lived branch for the change.
2. Make one focused change and place code in the appropriate file.
3. Add or update documentation and tests when behavior changes.
4. Run the app locally and exercise the affected inputs, maps, and charts.
5. Review the changed files for secrets, private data, machine-specific paths, and accidental generated files.
6. Commit with a concise message that explains the change.
7. Open a pull request describing what changed, why it changed, how it was tested, and any data or deployment steps reviewers must run.

Small, focused contributions are easier to review. If a change introduces a new dependency, data source, or preprocessing step, explain that clearly in the pull request and update the project documentation.
