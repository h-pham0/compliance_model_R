# test_excel_model.R
#
# Unit tests for the fill_sheet function from excel_model.R
# Tests the function's ability to correctly fill different sheet types
# with appropriate cell mappings and validation
#
# To run tests:
# 1. Install testthat if needed: install.packages("testthat")
# 2. Source this file: source("tests/test_excel_model.R") 
# 3. Or run individual tests by calling the test_that functions
#
# The tests cover:
# - Introduction sheet handling
# - Checklist District ID sheet with validation
# - Checklist Parameters sheet with multiple districts
# - District sheet handling
# - Error handling for invalid inputs
# - Data integrity across multiple calls

library(testthat)

# Source the required files
source("src/excel_model.R")
source("utils/compliance_utils.R")
source("parameters.R")

# Test suite for fill_sheet function
test_that("fill_sheet handles Introduction sheet correctly", {
    model <- create_compliance_model()

    intro_cell_map <- list("I3" = "Cambridge")
    model$fill_sheet("Introduction", intro_cell_map)
    
    expect_equal(model$big_dict[["Introduction"]][["I3"]], "Cambridge")
    intro_cell_map2 <- list("I3" = "Boston")
    model$fill_sheet("Introduction", intro_cell_map2)
    expect_equal(model$big_dict[["Introduction"]][["I3"]], "Boston")
    expect_no_error(model$fill_sheet("Introduction", list()))
})

test_that("fill_sheet handles Checklist District ID sheet correctly", {
    model <- create_compliance_model()
    
    # Test valid input with C43 = "Y"
    district_id_map <- list(
        "C43" = "Y",
        "B54" = 1,
        "C54" = 100.5,
        "D54" = 75.2,
        "E54" = 25.3,
        "B55" = 2,
        "C55" = 200.8,
        "D55" = 150.1,
        "E55" = 50.7
    )
    
    model$fill_sheet("Checklist District ID", district_id_map)
    
    # Verify C43 is set correctly
    expect_equal(model$big_dict[["Checklist District ID"]][["C43"]], "Y")
    
    expect_equal(model$big_dict[["Checklist District ID"]][["B54"]], 1)
    expect_equal(model$big_dict[["Checklist District ID"]][["C54"]], 100.5)
    expect_equal(model$big_dict[["Checklist District ID"]][["D54"]], 75.2)
    expect_equal(model$big_dict[["Checklist District ID"]][["E54"]], 25.3)
    
    # Test with C43 = "N"
    district_id_map_n <- list("C43" = "N", "B56" = 3)
    model$fill_sheet("Checklist District ID", district_id_map_n)
    expect_equal(model$big_dict[["Checklist District ID"]][["C43"]], "N")
})

test_that("fill_sheet validates C43 input for Checklist District ID", {
    model <- create_compliance_model()
    
    # Test invalid C43 value should throw error
    invalid_district_id_map <- list("C43" = "Invalid")
    expect_error(
        model$fill_sheet("Checklist District ID", invalid_district_id_map),
        "Expected C43 to be 'Y' or 'N'"
    )
    
    # Test missing C43 should throw error
    missing_c43_map <- list("B54" = 1)
    expect_error(
        model$fill_sheet("Checklist District ID", missing_c43_map),
        "Expected C43 to be 'Y' or 'N'"
    )
})

test_that("fill_sheet handles Checklist Parameters sheet correctly", {
    model <- create_compliance_model()
    
    # Create a comprehensive parameter map
    param_map <- list(
        # District 1 (E column) parameters
        "E16" = 100000,
        "E22" = 5000,
        "E24" = 2000,
        "E25" = 1000,
        "E35" = 4,
        "E43" = 0.8,
        "E58" = 0.3,
        "E60" = 0.2,
        "E86" = 1.5,
        "E101" = 2000,
        "E102" = 20,
        "E103" = 500,
        
        # District 2 (H column) parameters
        "H16" = 50000,
        "H22" = 4000,
        "H35" = 3,
        
        # District 3 (K column) parameters  
        "K43" = 0.6,
        "K58" = 0.4
    )
    
    model$fill_sheet("Checklist Parameters", param_map)
    
    # Verify E column parameters are set
    expect_equal(model$big_dict[["Checklist Parameters"]][["E16"]], 100000)
    expect_equal(model$big_dict[["Checklist Parameters"]][["E22"]], 5000)
    expect_equal(model$big_dict[["Checklist Parameters"]][["E43"]], 0.8)
    expect_equal(model$big_dict[["Checklist Parameters"]][["E103"]], 500)
    
    # Verify H column parameters are set
    expect_equal(model$big_dict[["Checklist Parameters"]][["H16"]], 50000)
    expect_equal(model$big_dict[["Checklist Parameters"]][["H22"]], 4000)
    expect_equal(model$big_dict[["Checklist Parameters"]][["H35"]], 3)
    
    # Verify K column parameters are set
    expect_equal(model$big_dict[["Checklist Parameters"]][["K43"]], 0.6)
    expect_equal(model$big_dict[["Checklist Parameters"]][["K58"]], 0.4)
    
    # Verify missing parameters default to 0 for non-E columns
    expect_equal(model$big_dict[["Checklist Parameters"]][["H24"]], 0)
    expect_equal(model$big_dict[["Checklist Parameters"]][["K16"]], 0)
    expect_equal(model$big_dict[["Checklist Parameters"]][["N22"]], 0)
    expect_equal(model$big_dict[["Checklist Parameters"]][["Q35"]], 0)
})

test_that("fill_sheet handles District sheets correctly", {
    model <- create_compliance_model()
    
    # Test District 1 sheet
    district_map <- list("test_cell" = "test_value")
    
    # Should not error when calling fill_sheet for District sheets
    expect_no_error(model$fill_sheet("District 1", district_map))
    expect_no_error(model$fill_sheet("District 2", district_map))
    expect_no_error(model$fill_sheet("District 3", district_map))
    expect_no_error(model$fill_sheet("District 4", district_map))
    expect_no_error(model$fill_sheet("District 5", district_map))
})

test_that("fill_sheet handles invalid sheet names", {
    model <- create_compliance_model()
    
    # Test invalid sheet name should throw error
    expect_error(
        model$fill_sheet("Invalid Sheet", list()),
        "Sheet Invalid Sheet not found"
    )
    
    expect_error(
        model$fill_sheet("NonExistent", list()),
        "Sheet NonExistent not found"
    )
})

test_that("fill_sheet handles empty and NULL cell maps", {
    model <- create_compliance_model()
    
    # Test empty cell maps don't crash
    expect_no_error(model$fill_sheet("Introduction", list()))
    expect_no_error(model$fill_sheet("Checklist Parameters", list()))
    
    # Test that parameters default to 0 when not provided
    model$fill_sheet("Checklist Parameters", list())
    expect_equal(model$big_dict[["Checklist Parameters"]][["H16"]], 0)
    expect_equal(model$big_dict[["Checklist Parameters"]][["K22"]], 0)
})

test_that("fill_sheet correctly processes all parameter rows and columns", {
    model <- create_compliance_model()
    
    # Test that all expected parameter rows are processed
    param_rows <- c(16, 22, 24, 25, 35, 43, 58, 60, 86, 101, 102, 103)
    param_cols <- c("E", "H", "K", "N", "Q")
    
    # Create a comprehensive parameter map
    full_param_map <- list()
    for (col in param_cols) {
        for (row in param_rows) {
            cell_name <- paste0(col, row)
            full_param_map[[cell_name]] <- row + 100  # Use row number + 100 as test value
        }
    }
    
    model$fill_sheet("Checklist Parameters", full_param_map)
    
    # Verify all cells were set correctly
    for (col in param_cols) {
        for (row in param_rows) {
            cell_name <- paste0(col, row)
            expected_value <- row + 100
            actual_value <- model$big_dict[["Checklist Parameters"]][[cell_name]]
            expect_equal(actual_value, expected_value, 
                        info = paste("Cell", cell_name, "should equal", expected_value))
        }
    }
})

# Run all tests when script is executed
if (!interactive()) {
    # Check if testthat is available
    if (!require("testthat", quietly = TRUE)) {
        stop("testthat package is required. Please install with: install.packages('testthat')")
    }
    
    cat("Running tests for fill_sheet function...\n")
    cat(paste(rep("=", 50), collapse = ""), "\n")
    
    # Run tests in this file
    test_results <- test_dir(".", filter = "test_excel_model")
    
    if (length(test_results) > 0) {
        cat("Tests completed successfully!\n")
    } else {
        cat("No test results found. Running tests individually...\n")
    }
}