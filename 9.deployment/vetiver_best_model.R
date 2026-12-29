library(dplyr)
library(vetiver)
library(pins)
library(plumber)

# 1. Read trained model from output folder
outcome_vars <- readRDS("./Output/outcome_vars.rds")

study_id_vars <- readRDS("./Output/study_id_vars.rds")

vetiver_model_name <- readRDS("./Output/vetiver_model_name.rds")

best_model <- readRDS("./Output/best_model_caret.rds")

feature_data <- readRDS("./Output/sample_features.rds") %>%
  dplyr::select(-any_of(c(study_id_vars, outcome_vars))
                )

# 2. Create vetiver model object
v <- vetiver::vetiver_model(model = best_model
                            , model_name = vetiver_model_name
                            , save_prototype = feature_data
                            )

# 3. Test REST API 
#plumber::pr() %>%
#  vetiver::vetiver_api(v, type = c("raw")) %>%
#  plumber::pr_run(port = 8080)

# 4. Version model locally for deployment
board <- pins::board_folder("model_board"
                                  , versioned = FALSE
                                  )

vetiver::vetiver_pin_write(board, v)

# 5. Generate API + Docker assets
## # pin_read() in plumber file returns the latest version by default
## vetiver_prepare_docker requires internet connection as it queries Posit Package manager to resolve linux dependencies
## for the models R packages
vetiver::vetiver_prepare_docker(
  board,
  vetiver_model_name,
  path = ".",
  docker_args = list(rspm = FALSE)
  
)

#6. Generated docker file does not copy boards folder which is needed for the API
#function to modify the Dockerfile
addDockerInstruction <- function(
    dockerfile = "Dockerfile",
    instruction = "COPY model_board /opt/ml/model_board",
    insert_before = "COPY plumber.R"
) {
  
  # Check that Dockerfile exists
  if (!file.exists(dockerfile)) {
    stop("Dockerfile not found: ", dockerfile)
  }
  
  # Read Dockerfile contents
  docker_lines <- readLines(dockerfile)
  
  # Check whether the instruction already exists
  if (any(trimws(docker_lines) == instruction)) {
    message("Docker instruction already exists. Skipping.")
    return(invisible(dockerfile))
  }
  
  # Find the line before which to insert the instruction
  insert_position <- grep(
    paste0("^", insert_before),
    docker_lines
  )
  
  if (length(insert_position) == 0) {
    stop("Could not find insertion point: ", insert_before)
  }
  
  # Insert instruction
  docker_lines <- append(
    docker_lines,
    instruction,
    after = insert_position[1] - 1
  )
  
  # Write modified Dockerfile
  writeLines(docker_lines, dockerfile)
  
  message("Dockerfile successfully updated.")
  
  invisible(dockerfile)
}


# Add custom Docker instruction
addDockerInstruction(
  dockerfile = "./Dockerfile",
  instruction = "COPY model_board /opt/ml/model_board",
  insert_before = "COPY plumber.R"
)
