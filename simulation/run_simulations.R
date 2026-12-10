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

start_pops <- list(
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

trends <- list(
  progress = matching_models_progress,
  plateau = matching_models_plateau
)

# Build the ancestry models -----------------------------------------------

# Build a function factory to create each function identically but with 
# different 
make_group_inheritance <- function(coefficients) {
  force(coefficients)

  function(child_ancestry, mother_group, father_group, ...) {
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
  )
  # Add other fitted coefficient matrices as named entries here.
)

inheritance_rules <- map(coefficient_scenarios, make_group_inheritance)

# Run the sims ------------------------------------------------------------

scenarios <- expand.grid(
  trend = names(trends),
  start_pop = names(start_pops),
  inheritance = names(inheritance_rules),
  stringsAsFactors = FALSE
)
scenarios$id <- with(scenarios, paste(trend, start_pop, sep = "_"))
results <- setNames(vector("list", nrow(scenarios)), scenarios$id)

for(i in seq_len(nrow(scenarios))) {
  scenario <- scenarios[i,]
  matching <- trends[[scenario$trend]]
  pop_init <- start_pops[[scenario$start_pop]]
  inheritance = inheritance_rules[[scenario$inheritance]]

  results[[scenario$id]] <- hammel_model() |>
    set_fertility(usa_2000_fertility) |>
    set_mortality(usa_2000_mortality) |>
    set_union_formation("on_demand", matching = matching) |>
    set_groups(
      group = group(
        categories = c("A", "B", "AB"), 
        ancestry = TRUE, 
        inheritance = group_inheritance("custom", fun = inheritance)
      )
    ) |>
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

