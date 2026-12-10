# This script will read in simulation parameter data from an external
# google sheet located here:
# https://docs.google.com/spreadsheets/d/18jeYYzzQxIGWYdt7H9VWyo1T1yrUQt_jlydeE2f2uCs/edit?gid=654203504#gid=654203504
# Each simulation is tracked on a different tab in the overall file. 
# The script will run each simulation and the diagnostic report and place the 
# output in the data_constructed and _products directory, respectively.

# only run this script when we are rendering the entire project
# comment out to source this script interactively
if (!nzchar(Sys.getenv("QUARTO_PROJECT_RENDER_ALL"))) {
  quit()
}


library(here)
source(here("utils", "check_packages.R"))
source(here("utils", "functions.R"))
source(here("simulation", "simulation_functions.R"))


# lets randomize the seed each time this is run to see how much results vary
seed <- 39
set.seed(seed)

# Create starter pop ------------------------------------------------------

uneven_shares <- list(group = c("A" = 0.85, "B" = 0.15))
even_shares <- list(group = c("A" = 0.5, "B" = 0.5))

# Run for 100 years to establish stable population characteristics with 
# no intermarriage allowed
model_base <- hammel_model() |>
  set_fertility(usa_2000_fertility) |>
  set_mortality(usa_2000_mortality) |>
  set_union_formation(
    "on_demand",
    matching = age_gap_matching_model(
        2, 5, group_exogamy = list(group = c("A:B" = NA)
      )
    )
  )

pop_uneven_start <- model_base |>
  set_population(generate_uniform_population(100000, groups = uneven_shares)) |>
  hammel::run_simulation(100, seed = 39)

summary(pop_uneven_start)

pop_even_start <- model_base |>
  set_population(generate_uniform_population(100000, groups = even_shares)) |>
  hammel::run_simulation(100, seed = 39)

summary(pop_even_start)

# Build simulation matching models --------------------------------------------

# For the plateau trend , we start at -5 and decline by 0.25 every 5 years 
# until we hit 50 years and then we are stationary.

m <- list()
lodds <- -5
for (i in 1:11) {
  m[[length(m) + 1L]] <- age_gap_matching_model(
    2, 5,
    group_exogamy = c("A:B" = lodds, "A:AB" = lodds / 2, "B:AB" = lodds / 2)
  )
  lodds <- lodds + 0.25
}

matching_models_plateau <- tibble(
  time_start = seq(100, 150, 5),
  time_end   = c(seq(105, 150, 5), 300),
  model      = m
)

# for the progress trend, we decline by 0,25 every 5 years until we get to 
# zero at 100 years and then we are stationary

m <- list()
lodds <- -5
for (i in 1:21) {
  m[[length(m) + 1L]] <- age_gap_matching_model(
    2, 5,
    group_exogamy = c("A:B" = lodds, "A:AB" = lodds / 2, "B:AB" = lodds / 2)
  )
  lodds <- lodds + 0.25
}

matching_models_progress <- tibble(
  time_start = seq(100, 200, 5),
  time_end   = c(seq(105, 200, 5), 300),
  model      = m
)

# Run the sims ------------------------------------------------------------

trends <- list(
  progress = matching_models_progress,
  plateau = matching_models_plateau
)

start_pops <- list(
  uneven = pop_uneven_start,
  even = pop_even_start
)

scenarios <- expand.grid(
  trend = names(trends),
  start_pop = names(start_pops),
  #ancestry = names(ancestry_rules),
  stringsAsFactors = FALSE
)
scenarios$id <- with(scenarios, paste(trend, start_pop, sep = "_"))
results <- setNames(vector("list", nrow(scenarios)), scenarios$id)

for(i in seq_len(nrow(scenarios))) {
  scenario <- scenarios[i,]
  matching <- trends[[scenario$trend]]
  pop_init <- start_pops[[scenario$start_pop]]

  results[[scenario$id]] <- hammel_model() |>
    set_fertility(usa_2000_fertility) |>
    set_mortality(usa_2000_mortality) |>
    set_union_formation("on_demand", matching = matching) |>
    set_population(pop_init) |>
    hammel::run_simulation(200, seed = 39)

}


  # # Prepare diagnostic report within a try/catch
  # tryCatch({
  #   # render report and then move it
  #   quarto_render(input = here("simulation", "check_simulation.qmd"), 
  #                 output_format = "html",
  #                 execute_params = list(sim = sim_name, sheet_id = sheet_id))
  #   file_move(here("simulation", "check_simulation.html"), 
  #             here(output_path,  paste0("diagnostics_", sim_name, ".html")))
  # }, error = function(e) {
  #   sim_path <- here(base_folder, sim_name)
  #   if (!dir_exists(sim_path)) {
  #     dir_create(sim_path)
  #   }
  #
  #   log_file <- file.path(sim_path, "error_render.log")
  #   cat("Render Error:\n", conditionMessage(e), "\n\n", file = log_file)
  #   tb <- capture.output(traceback())
  #   cat("Traceback:\n", paste(tb, collapse = "\n"), "\n\n", file = log_file, 
  #       append = TRUE)
  # })

