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
  ) |>
  set_groups(group = group(categories = c("A", "B", "AB"), ancestry = TRUE))

pop_uneven_start <- model_base |>
  set_population(generate_uniform_population(100000, groups = uneven_shares)) |>
  hammel::run_simulation(100, seed = 39)

summary(pop_uneven_start)

pop_even_start <- model_base |>
  set_population(generate_uniform_population(100000, groups = even_shares)) |>
  hammel::run_simulation(100, seed = 39)

summary(pop_even_start)

pop_shares <- list(
  uneven = pop_uneven_start,
  even = pop_even_start
)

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

mar_trends <- list(
  progress = matching_models_progress,
  plateau = matching_models_plateau
)

# Build the ancestry models -----------------------------------------------

# Build a function factory to create each function identically but with 
# different
make_group_inheritance <- function(coefficients) {
  force(coefficients)

  function(child_ancestry, mother_group, father_group, ...) {
    # if the mother and father group are the same, then return that group
    if (is.na(father_group) || mother_group == father_group) {
      return(mother_group)
    }
    
    # unknown ancestry *shouldn't* happen but just to be safe lets 
    # clean it out
    known <- 1 - child_ancestry[["unknown"]]
    if (known <= 0) {
      return(mother_group)
    }
    prop_A <- child_ancestry[["A"]] / known

    # Columns are the intercept, linear, quadratic, and cubic terms.
    terms <- c(1, prop_A, prop_A^2, prop_A^3)
    logits <- drop(coefficients %*% terms)
    weights <- exp(logits - max(logits))

    sample(rownames(coefficients), size = 1, prob = weights)
  }
}

coefficient_scenarios <- list(
  high_resilient = rbind(
    A  = c(-5.138, 11.880, -15.300,  9.553),
    B  = c( 0.949, -9.390,  11.935, -8.483),
    AB = c( 0,      0,      0,      0)
  ),
  high_decay = rbind(
    A  = c(-0.791, -11.419, 23.398, -8.354),
    B  = c( 2.740,  -9.331, -4.510, 10.600),
    AB = c( 0,      0,      0,      0)
  ),
  low_resilient = rbind(
    A  = c(-4.406, 14.628, -17.262,  8.615),
    B  = c( 1.560, -5.444,   6.969, -7.389),
    AB = c( 0,      0,      0,      0)
  ),
  low_decay = rbind(
    A  = c(-1.308, -0.830,  6.227, -0.784),
    B  = c( 3.153, -7.677, -0.257,  3.771),
    AB = c( 0,      0,      0,      0)
  ),
  total_rigid = rbind(
    A  = c(-8, 0, 0, 0),
    B  = c(-8, 0, 0, 0),
    AB = c( 0, 0, 0, 0)
  )
)

inheritance_rules <- map(coefficient_scenarios, make_group_inheritance)

# Run the sims ------------------------------------------------------------

# set up a custom function to run each scenario from a given mar_trend,
# pop-share, and inheritance name
run_scenario <- function(mar_trend, pop_share, inheritance) {
  hammel_model() |>
    set_fertility(usa_2000_fertility) |>
    set_mortality(usa_2000_mortality) |>
    set_union_formation("on_demand", matching = mar_trends[[mar_trend]]) |>
    set_groups(
      group = group(
        categories = c("A", "B", "AB"),
        ancestry = TRUE,
        inheritance = group_inheritance(
          "custom",
          fun = inheritance_rules[[inheritance]]
        )
      )
    ) |>
    set_population(pop_shares[[pop_share]]) |>
    hammel::run_simulation(200, seed = 39)
}

# now set up all possible scenarios in a grid
scenarios <- expand_grid(
  mar_trend = names(mar_trends),
  pop_share = names(pop_shares),
  inheritance = names(inheritance_rules)
)

# now run the scenarios
scenarios$simulation <- pmap(scenarios, run_scenario)

# we should be able to calculate within each simulation and then unnest results
# as an example: group shares by year
# scenarios |>
#   mutate(counts = map(simulation, \(sim) {
#     calculate_population_size(sim, 100:300, by = "group")
#   })
# ) |>
#   select(-simulation) |>
#   unnest(counts) |>
#   group_by(mar_trend, pop_share, inheritance, time) |>
#   mutate(share = population / sum(population)) |>
#   ungroup()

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

saveRDS(scenarios, file = here("data", "data_constructed", "simulations.rds"))
