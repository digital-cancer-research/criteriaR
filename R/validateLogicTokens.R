# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at [link to package location of the license]
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Validate tokens in an LLM-generated eligibility expression
#'
#' @description
#' Parses an R expression representing clinical trial eligibility logic and checks that it contains only permitted tokens, functions, symbols, operators and NCIt identifiers.
#'
#' @param logic_string A single character string containing the R expression to be evaluated.
#'
#' @details
#' The function parses the expression without evaluating it and checks that it contains exactly one syntactically valid R expression.
#'
#' The following elements are permitted:
#' - Functions: `any()`, `c()`.
#' - Operators: `%in%`, `!`, `&`, `|`.
#' - Symbols: `patient`, `condition`, `alteration`.
#' - String constants: NCIt identifiers matching `^C[0-9]+$`.
#' - Parentheses and commas.
#'
#' The function validates individual tokens but does not verify how they are combined. Passing validation does not guarantee that an expression is semantically valid or safe to execute.
#'
#' @return A single logical value: `TRUE` if all token checks pass, or `FALSE` otherwise.
#'
#' @examples
#' validateLogicTokens(
#'   'any(patient$condition %in% c("C153169"))'
#' )
#'
#' validateLogicTokens(
#'   'system("whoami")'
#' )
#'
#' @export
validateLogicTokens <- function(logic_string) {
  # 1. Check that the input is a single, non-missing character string
  if (
    !is.character(logic_string) ||
    length(logic_string) != 1L ||
    is.na(logic_string)
    ) {
    return(FALSE)
    }
  
  # 2. Parse the expression without executing it
  expr = tryCatch(
    parse(text = logic_string, keep.source = TRUE),
    error = function(e) NULL
    )
  
  # Reject invalid syntax or multiple expressions
  if (
    is.null(expr) || 
    length(expr) != 1L
    ) {
    return(FALSE)
    }
  
  # 3. Extract the terminal tokens from the parsed expression
  parse_data = getParseData(expr)
  tokens = parse_data[parse_data$terminal == TRUE, ]
  
  # 4. Check that all token types are permitted
  allowed_tokens = c(
    "SYMBOL_FUNCTION_CALL",
    "SYMBOL",
    "STR_CONST",
    "SPECIAL",
    "'$'",
    "AND",
    "OR",
    "'!'",
    "'('",
    "')'",
    "','"
  )
  
  if (
    !all(tokens$token %in% allowed_tokens)
    ) {
    return(FALSE)
    }
  
  # 5. Check that only permitted functions are used
  allowed_functions = c("any", "c")
  functions = tokens[tokens$token == "SYMBOL_FUNCTION_CALL", ]
  
  if (
    !all(functions$text %in% allowed_functions)
    ) {
    return(FALSE)
    }
  
  # 6. Check that only permitted symbols are used
  allowed_symbols = c("patient", "condition", "alteration")
  symbols = tokens[tokens$token == "SYMBOL", ]
  
  if (
    !all(symbols$text %in% allowed_symbols)
    ) {
    return(FALSE)
    }
  
  # 7. Check that only permitted special operators are used
  allowed_special_operators = c("%in%")
  special = tokens[tokens$token == "SPECIAL", ]
  
  if (
    !all(special$text %in% allowed_special_operators)
    ) {
    return(FALSE)
    }
  
  # 8. Extract and validate NCIt identifiers
  strings = tokens[tokens$token == "STR_CONST", ]
  # Parse each string literal to obtain its actual value,
  # correctly interpreting escaped characters
  strings_values = tryCatch(
      vapply(
        strings$text,
        function(x) parse(text = x)[[1L]],
        character(1)
      ),
      error = function(e) NULL
    )
    
  if(
    is.null(strings_values)
    ) {
      return(FALSE)
    }
    
  # Each identifier must start with C followed by one or more digits
  NCIt_code_pattern = "^C[0-9]+$"
  if(
    !all(grepl(pattern = NCIt_code_pattern, x=strings_values, ignore.case = FALSE))
    ) {
      return(FALSE)
    }
    
    # 9. When all token checks passed, return TRUE
    return(TRUE)
  }
  