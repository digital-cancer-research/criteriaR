# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Identify cancer types and molecular alterations in trial data using dictionaries
#'
#' @description
#' Identifies cancer types and molecular alterations in trial data using dictionary-based lookups. The function searches JSON-formatted trial information for terms matching entries in the supplied dictionaries.
#'
#' @param json_data A data frame containing one row per trial, including
#' a character column `json` containing JSON-formatted trial information.
#' @param dictionaries A list containing `cancer_dict` and `alteration_dict`, both dictionaries compatible with `quanteda::tokens_lookup()`, used to identify cancer types and molecular alterations, respectively.
#'
#' @returns The input data frame augmented with two list-columns:
#' - `cancer_lookup`: Cancer type codes identified through dictionary lookups.
#' - `moldysf_lookup`: Molecular alteration codes identified through dictionary lookups.
#'
#' @details
#' The function tokenises the JSON-formatted trial information using `quanteda::tokens()` and identifies matching terms using `quanteda::tokens_lookup()`.
#' Cancer types and molecular alterations are identified separately using their respective dictionaries.
#'
#' @export
eligibilityLookup = function(json_data, dictionaries) {

  cancertype_dictionary <- dictionaries$cancer_dict
  moldysf_dictionary <- dictionaries$alteration_dict

  ## lookup cancertypes
  json_data <- json_data |>
    dplyr::mutate(cancer_lookup = json |>
                    quanteda::tokens() |>
                    quanteda::tokens_lookup(dictionary = cancertype_dictionary, nested_scope = 'dictionary') |>
                    as.list()
    )

  ## lookup alterations
  json_data <- json_data |>
    dplyr::mutate(moldysf_lookup = json |>
                    quanteda::tokens() |>
                    quanteda::tokens_lookup(dictionary = moldysf_dictionary, nested_scope = 'dictionary') |>
                    as.list()
    )

  return(json_data)

}
