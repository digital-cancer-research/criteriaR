# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Form first prompts to go to Language Model
#'
#' @description
#' Forms an initial prompt for each trial to identify cancer types and molecular alterations relevant to eligibility that may not have been identified through dictionary-based lookups. Each prompt combines instructions, examples and trial information for submission to a language model.
#' @param eligibility_data A dataframe containing trial information, including a `json` column with JSON-formatted trial data.
#' @param prompt_1_instructions Optional instructions to include at the beginning of each prompt. If NULL, the package default is used.
#' @param prompt_1_example_1 Optional first example containing input, reasoning and expected output. If NULL, the package default is used.
#' @param prompt_1_example_2 Optional second example containing input, reasoning and expected output. If NULL, the package default is used.
#' @param prompt_1_example_3 Optional third example containing input, reasoning and expected output. If NULL, the package default is used.
#' @returns The input dataframe with an additional column, `prompt_1`, which contains the fully formed prompts for the LLM.
#' @details
#' - Uses few-shot prompting with chain-of-thought reasoning.
#' - Prompts are formed by concatenating instructions, examples and trial data.
#' - Instructions and examples can be supplied as function arguments.
#' - If omitted, defaults are loaded from the following files included in the installed package:
#'   - `prompts/prompt_1_instructions.txt`
#'   - `prompts/prompt_1_example_1.txt`
#'   - `prompts/prompt_1_example_2.txt`
#'   - `prompts/prompt_1_example_3.txt`
#' @export
formPrompt1 = function(eligibility_data,
                       prompt_1_instructions = NULL,
                       prompt_1_example_1 = NULL,
                       prompt_1_example_2 = NULL,
                       prompt_1_example_3 = NULL) {
  eligibility_lookups = eligibility_data

  # If no custom prompts are provided, read defaults from package
  if (is.null(prompt_1_instructions)) {
    prompt_1_instructions <- readr::read_file(
      system.file("prompts", "prompt_1_instructions.txt", package = "criteriaR")
    )
  }

  if (is.null(prompt_1_example_1)) {
    prompt_1_example_1 <- readr::read_file(
      system.file("prompts", "prompt_1_example_1.txt", package = "criteriaR")
    )
  }

  if (is.null(prompt_1_example_2)) {
    prompt_1_example_2 <- readr::read_file(
      system.file("prompts", "prompt_1_example_2.txt", package = "criteriaR")
    )
  }

  if (is.null(prompt_1_example_3)) {
    prompt_1_example_3 <- readr::read_file(
      system.file("prompts", "prompt_1_example_3.txt", package = "criteriaR")
    )
  }

  # form first prompts to LLM
  eligibility_lookups$prompt_1 <- paste(
    prompt_1_instructions,
    prompt_1_example_1,
    prompt_1_example_2,
    prompt_1_example_3,
    'No more examples - the trial information to be analysed for this task is as follows....',
    eligibility_lookups$json,
    sep = '\n'
  )


  return(eligibility_lookups)
}
