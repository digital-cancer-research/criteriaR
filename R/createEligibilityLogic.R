# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.

#' Generate trial eligibility logic using a language model
#'
#' @description
#' Uses a language model (LLM) to generate R expressions defining
#' trial eligibility criteria. The expressions are intended to evaluate
#' a patient object and return TRUE (eligible) or FALSE (ineligible)
#' for each treatment arm.
#'
#' @param eligibility_data A data frame containing trial information,
#' including a `prompt_2` column containing prompts for the LLM and a
#' `prompt_2_output` column containing previously generated responses
#' or `NA` where a response is required.
#' @param llm_endpoint The API endpoint URL used to access the language model.
#' @param llm_api_key The API key used to authenticate requests to the
#' language model.
#'
#' @returns The input data frame with the `prompt_2_output` column
#' updated with LLM-generated eligibility logic.
#' Existing non-missing responses are preserved. Rows with missing
#' prompts are skipped.
#'
#' @details
#' The function calls `callLLM()` for rows where `prompt_2_output`
#' is missing and a valid `prompt_2` is available.
#'
#' Markdown code fences (` ```json ` and ` ``` `) are removed from
#' the LLM response before it is stored.
#'
#' If an LLM call returns `NA`, the function makes up to three
#' additional attempts, with a 20-second delay between attempts.
#' If all attempts fail, a warning is issued and the output remains `NA`.
#'
#' The function does not validate or execute the generated R expressions.
#' These should be validated before subsequent evaluation.
#'
#' @seealso [callLLM()]
#'
#' @export
createEligibilityLogic = function(eligibility_data, llm_endpoint,llm_api_key) {
  eligibility_criteria <- eligibility_data
  for (i in seq_len(nrow(eligibility_criteria))) {
    if(!is.na(eligibility_criteria$prompt_2_output[i])) {
      next
    }
    # cat(paste0('Second call to LLM, i = ', i, '\n\n'))
    prompt_2 = eligibility_criteria$prompt_2[i]
    if(is.na(prompt_2)) {
      next
    }

    logic_json = callLLM(prompt = prompt_2, endpoint = llm_endpoint, api_key = llm_api_key) |>
      gsub(pattern = '```json', replacement = '') |>
      gsub(pattern = '```', replacement = '')


    retries = 0
    max_retries = 3

    while (
      (is.na(logic_json) || !nzchar(trimws(logic_json)))
      &&
      retries < max_retries) {

      Sys.sleep(20)

      logic_json <- callLLM(prompt = prompt_2, endpoint = llm_endpoint, api_key = llm_api_key) |>
        gsub(pattern = '```json', replacement = '') |>
        gsub(pattern = '```', replacement = '')

      retries = retries + 1
    }

    if (is.na(logic_json) || !nzchar(trimws(logic_json))) {
      warning(
        "LLM failed to generate eligibility logic for row ", i,
        " after ", max_retries + 1, " attempts."
      )
      next
    }

    eligibility_criteria$prompt_2_output[i] <- logic_json
  }
  return(eligibility_criteria)
}
