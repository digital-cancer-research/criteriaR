# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Call Large Language Model
#' @description
#' Call a language model via API
#' @details
#' This function sends a prompt to a language model API (e.g., OpenAI-compatible endpoint) and returns the generated response.
#' By default, it reads the API endpoint and key from environment variables, but these can be overridden via function arguments.
#' Set these environment variables either in your R session using `Sys.setenv()`, or permanently in a `.Renviron` file.
#' The endpoint must support the expected chat-completions request and response structure. An error is raised if the API endpoint or API key is missing, or if the response does not contain valid generated text.
#' Prompts are transmitted to the specified API endpoint - users should ensure that appropriate data protection and governance arrangements are in place before transmitting sensitive information.
#' @param prompt The prompt to be passed to the language model
#' @param endpoint The API endpoint URL. Defaults to the value of `Sys.getenv("LLM_ENDPOINT")`.
#' @param api_key The API key used for authentication. Defaults to `Sys.getenv("LLM_API_KEY")`.
#' @param temperature Sampling temperature. Higher values (e.g., 0.7) produce more random output. Defaults to 0.
#' @param max_tokens The maximum number of tokens to generate in the response. Defaults to 1000
#' @return A character string containing the generated response, or `NA` if the API returns an HTTP status other than 200. Connection errors and unexpected response structures may result in an error.
#' @export
callLLM <- function(prompt,endpoint = Sys.getenv("LLM_ENDPOINT"),api_key = Sys.getenv("LLM_API_KEY"), temperature = 0,max_tokens = 1000) {
  # Validate API configuration
  if(
    !is.character(endpoint) ||
    length(endpoint) != 1 ||
    is.na(endpoint) ||
    !nzchar(trimws(endpoint))
    ) {
    stop("LLM endpoint is missing. Set LLM_ENDPOINT or provide an endpoint argument.")
    }

  if (
    !is.character(api_key) ||
    length(api_key) != 1 ||
    is.na(api_key) ||
    !nzchar(trimws(api_key))
    ) {
    stop("LLM API key is missing. Set LLM_API_KEY or provide an api_key argument.")
    }

  # JSON payload
  json_data <- list(
    messages = list(
      list(role = "user", content = prompt)  # Required structure for chat messages
    ),
    temperature = temperature,
    max_tokens = max_tokens
  )

  # Including the API key in HTTP headers
  headers <- httr::add_headers(
    'api-key' = api_key,
    'Content-Type' = 'application/json'
  )

  response <- httr::POST(url = endpoint,
                         body = json_data,
                         encode = "json",
                         config = headers)

  if (httr::status_code(response) == 200) {
    result <- httr::content(response, as = "parsed")
  } else return(NA)

  # Validate response structure
  message_content = tryCatch(
    result$choices[[1]]$message$content,
    error = function(e) NULL
  )

  if (
    !is.character(message_content) ||
    length(message_content) != 1 ||
    is.na(message_content) ||
    !nzchar(message_content)
    ) {
    stop("Unexpected LLM API response: missing or invalid message content.")
    }

  return(message_content)

}
