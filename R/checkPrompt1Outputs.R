# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.

#' Check for previously generated LLM responses to first prompts
#'
#' @description
#' Checks whether prompts generated for clinical trials have previously
#' been processed by a language model (LLM).
#'
#' For each trial, the function searches a local SQLite database for
#' a previously stored prompt matching both the trial identifier
#' and the current prompt text.
#'
#' Where a match is found, the previously generated LLM response is
#' retrieved and reused, reducing unnecessary API calls in subsequent
#' pipeline steps.
#'
#' @param latest_prompts A data frame containing trial information,
#' including `nct_id` (clinical trial identifier) and `prompt_1`
#' (the first prompt generated for the LLM).
#' @param db_path Path to a SQLite database containing previously
#' processed trial information. The database should contain an
#' `eligibility` table with `nct_id`, `prompt_1` and
#' `prompt_1_output` columns.
#'
#' @returns The input data frame with an additional column:
#' - `prompt_1_output`: Previously generated LLM responses where
#'   matching prompts are found in the database, or `NA` otherwise.
#'
#' @details
#' The function connects to the SQLite database specified by `db_path`
#' and searches the `eligibility` table for previously processed prompts.
#'
#' If the database file or `eligibility` table does not exist,
#' the input data frame is returned with `prompt_1_output` set to `NA`.
#'
#' Prompts are matched using both the clinical trial identifier
#' (`nct_id`) and the exact prompt text (`prompt_1`).
#'
#' The function does not call the LLM or modify the database.
#'
#' @export
checkPrompt1Outputs <- function(latest_prompts, db_path) {
  ## add a column that will store outputs from LLM
  latest_prompts$prompt_1_output <- NA

  if(!(file.exists(db_path))) {
    return(latest_prompts)
  }

  sqlite_con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(sqlite_con), add = TRUE)

  ## if eligibility table does not exist in DB, just return the table
  table_names = DBI::dbListTables(sqlite_con)
  if(!('eligibility' %in% table_names)) {
    return(latest_prompts)
  }

  for (i in seq_len(nrow(latest_prompts))) {
    study_id <- latest_prompts$nct_id[i]
    latest_prompt_1 = latest_prompts$prompt_1[i]

    stored_prompt_1 <- DBI::dbGetQuery(sqlite_con,
      "SELECT DISTINCT prompt_1 FROM eligibility WHERE nct_id = ?",
      params = list(study_id)) |>
      dplyr::pull(prompt_1)

    if(length(stored_prompt_1) == 0) next

    if(stored_prompt_1 == latest_prompt_1) {
      stored_prompt_1_output <- DBI::dbGetQuery(sqlite_con,
                                                'SELECT DISTINCT prompt_1_output FROM eligibility e WHERE nct_id = ?',
                                                params = list(study_id)
                                                ) |>
        dplyr::pull(prompt_1_output)

      if(length(stored_prompt_1_output) == 0) next

      latest_prompts$prompt_1_output[i] <- stored_prompt_1_output      ## use the stored output from last time this prompt was called
    }
  }
  return(latest_prompts)
}
