# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/criteriaR
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.

#' Identify additional cancer types and molecular alterations using a language model
#'
#' @description
#' Uses a language model (LLM) to identify cancer types and molecular
#' alterations mentioned in clinical trial records that may not have
#' been identified through dictionary-based lookups.
#'
#' The function identifies mentions of these entities without determining
#' their relevance to trial eligibility.
#'
#' Previously generated LLM outputs are reused where available, avoiding
#' unnecessary API calls. The identified terms are subsequently mapped
#' to NCI Thesaurus codes using dictionary-based lookups.
#'
#' @param eligibility_data A data frame containing trial information,
#' including a `prompt_1` column containing prompts for the LLM and a
#' `prompt_1_output` column containing previously generated responses
#' or `NA` where a response is required.
#' @param dictionaries A list containing `cancer_dict` and
#' `alteration_dict`, both dictionaries compatible with
#' `quanteda::tokens_lookup()`, used to identify cancer types
#' and molecular alterations, respectively.
#' @param llm_endpoint The API endpoint URL used to access the language model.
#' @param llm_api_key The API key used to authenticate requests to the
#' language model.
#'
#' @returns The input data frame augmented with updated LLM outputs
#' and two additional list-columns:
#' - `cancer_lookup_llm`: Cancer type codes identified through dictionary
#'   lookups of the LLM-generated output.
#' - `moldysf_lookup_llm`: Molecular alteration codes identified through
#'   dictionary lookups of the LLM-generated output.
#'
#' @details
#' The function calls `callLLM()` for trials where `prompt_1_output`
#' is missing. Existing non-missing responses are retained without
#' making additional API calls.
#'
#' The LLM-generated text is tokenised using `quanteda::tokens()`
#' and matched against the supplied dictionaries using
#' `quanteda::tokens_lookup()`.
#'
#' Cancer types and molecular alterations are identified separately
#' using their respective dictionaries.
#'
#' If an LLM call returns `NA`, the function retries after a
#' 20-second delay.
#'
#' @seealso [callLLM()]
#'
#' @export
eligibility_LLM_lookup = function(eligibility_data, dictionaries, llm_endpoint,llm_api_key) {
  eligibility_lookups = eligibility_data

  cancertype_dictionary <- dictionaries$cancer_dict
  moldysf_dictionary <- dictionaries$alteration_dict

  for (i in seq_len(nrow(eligibility_lookups))) {

    if(!is.na(eligibility_lookups$prompt_1_output[i])) {
      next
    }

    # print(paste0('First call to LLM: ', i))
    prompt_1 = eligibility_lookups$prompt_1[i]

    terms = criteriaR::callLLM(prompt = prompt_1, endpoint = llm_endpoint, api_key = llm_api_key)

    ## NB THE CALL TO LLM MAY LEGITIMATELY RETURN NA IF NOT RELEVANT, SO NEED TO DISTINGUISH THIS FROM FAILURE TO RESPOND....
    ## e.g. instruct prompt to return 'not relevant' or something like that...
    ## OTHERWISE COULD GET STUCK IN A PERMANENT LOOP HERE....

    while(is.na(terms)) {
      # Introduce a delay to avoid hitting the rate limit (e.g., 1 second)
      Sys.sleep(20)  # Adjust the duration as needed based on the rate limit

      terms = criteriaR::callLLM(prompt = prompt_1,
                                 endpoint = llm_endpoint,
                                 api_key = llm_api_key)
    }

    eligibility_lookups$prompt_1_output[i] <- terms

  }

  # map prompt_1 outputs to cancer types in dictionary}
  ## this will constrain the logic to evaluate entities of the correct semantic type(s)
  ## will also disambiguate e.g. mismatched acronyms such as CRC which is a synonym of both Colorectal Carcinoma and Cytogenetic Complete Response in NCIt

  eligibility_lookups <- eligibility_lookups |>
    dplyr::mutate(cancer_lookup_llm = as.list(quanteda::tokens_lookup(x=quanteda::tokens(prompt_1_output), dictionary = cancertype_dictionary, nested_scope = 'dictionary'))) |>
    dplyr::mutate(moldysf_lookup_llm = as.list(quanteda::tokens_lookup(x=quanteda::tokens(prompt_1_output), dictionary = moldysf_dictionary, nested_scope = 'dictionary')))

  return(eligibility_lookups)

}
