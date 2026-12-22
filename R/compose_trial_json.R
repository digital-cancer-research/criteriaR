# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.

#' Convert clinical trial information to JSON format
#'
#' @description
#' Combines clinical trial eligibility criteria, condition names,
#' and treatment arm titles and descriptions into JSON-formatted
#' trial records.
#'
#' The function generates a JSON string for each row in the
#' eligibility data, incorporating the corresponding condition
#' and treatment arm information.
#'
#' @param trial_data A list containing three data frames:
#' - `eligibilities`: Trial eligibility information, including
#'   `nct_id` and `criteria` columns.
#' - `conditions`: Trial conditions, including `nct_id`
#'   and `name` columns.
#' - `design_groups`: Trial treatment arms, including `nct_id`,
#'   `title` and `description` columns.
#'
#' @returns A data frame containing the following columns:
#' - `nct_id`: Clinical trial identifier.
#' - `criteria`: Trial eligibility criteria.
#' - `conditions`: A list-column containing condition names.
#' - `design_groups`: A list-column containing treatment arm
#'   titles and descriptions.
#' - `json`: A character column containing JSON-formatted
#'   trial information.
#'
#' @details
#' Condition names and treatment arm information are grouped by
#' clinical trial identifier (`nct_id`) and joined to the
#' eligibility data.
#'
#' The combined information is converted to JSON using
#' `jsonlite::toJSON()` with `auto_unbox = TRUE`.
#'
#' The function preserves the rows in the eligibility data.
#' If multiple eligibility records exist for the same trial,
#' multiple JSON records will be generated.
#'
#' @export
compose_trial_json = function(trial_data) {
  eligibilities = trial_data$eligibilities
  conditions = trial_data$conditions
  design_groups = trial_data$design_groups

  # Summarize conditions: one row per nct_id with list of conditions
  conditions_summary <- conditions |>
    dplyr::group_by(nct_id) |>
    dplyr::summarise(conditions = list(name), .groups = 'drop')

  # Summarize design groups: one row per nct_id with list of design group objects
  design_groups_summary <- design_groups |>
    dplyr::select(nct_id, dg_title = title, dg_description = description) |>
    dplyr::group_by(nct_id) |>
    dplyr::summarise(
      design_groups = list(tibble::tibble(title = dg_title, description = dg_description)),
      .groups = 'drop'
    )

  # Combine everything with eligibilities
  merged_data <- eligibilities |>
    dplyr::select(nct_id, criteria) |>
    dplyr::left_join(conditions_summary, by = "nct_id") |>
    dplyr::left_join(design_groups_summary, by = "nct_id")

  # Convert to JSON
  json_data <- merged_data |>
    dplyr::mutate(
      json = purrr::pmap_chr(
        list(nct_id, conditions, criteria, design_groups),
        function(nct_id, conditions, criteria, design_groups) {
          jsonlite::toJSON(
            list(
              nct_id = nct_id,
              conditions = conditions,
              criteria = criteria,
              design_groups = design_groups
            ),
            auto_unbox = TRUE
          )
        }
      )
    )

  return(json_data)

}
