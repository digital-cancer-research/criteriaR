# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Evaluate Trial Eligibility Logic for a Patient
#'
#' Parses and evaluates a trial eligibility logic string in the context of a given patient's clinical data.
#'
#' @details
#' This function takes a `patient` object (typically a list or data frame row)
#' containing at least `condition` and `alteration` fields, and a string representing
#' trial eligibility logic.\cr
#' The function parses and evaluates the supplied eligibility logic using `eval()` and `parse()`.
#' The patient's `condition` and `alteration` values are made available to the expression.
#' **Security warning:** The function executes arbitrary R code.
#' Only use eligibility expressions that have been validated and originate from trusted sources. Unvalidated expressions may execute unintended or malicious operations.
#'
#' @param patient A list or single-row data frame containing patient information, including `condition` and `alteration` fields.
#' @param trial_logic_string A character string containing an R expression defining trial eligibility criteria using the patient's `condition` and `alteration` values. The expression should evaluate to TRUE or FALSE.
#'
#' @return The result of evaluating `trial_logic_string`, expected to be a single logical value (`TRUE` or `FALSE`) indicating whether the patient satisfies the trial eligibility criteria.
#'
#' @seealso [base::eval()], [base::parse()]
#'
#' @examples
#' # Example patient data
#' patient <- list(
#'   condition = "Lung Cancer",
#'   alteration = "EGFR Mutation"
#' )
#'
#' # Example trial logic string
#' trial_logic_string <- "condition == 'Lung Cancer' && alteration == 'EGFR Mutation'"
#'
#' # Evaluate trial eligibility
#' is_eligible <- evalTrialLogic(patient, trial_logic_string)
#'
#' print(is_eligible)
#' #> TRUE
#'
#' @export
evalTrialLogic <- function(patient, trial_logic_string) {
  condition = patient$condition
  alteration = patient$alteration

  result = eval(parse(text = trial_logic_string))

  return(result)

}
