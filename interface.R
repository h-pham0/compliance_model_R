# interface.R
#
# This file is supposed to do the final wiring from start to finish:
#   * calling R zoning script on a given community
#   * passing the zones into the R shp file dealer
#   * passing the result from there into the compliance model
#   * saving everything needed, including the final result

library(jsonlite)
library(utils)
library(zip)
library(readxl)
library(tidyverse)

source("src/excel_model.R")
source("src/model_wrappers.R")
source("utils/compliance_utils.R") 

INTRODUCTION <- "Introduction"
CHECKLIST_DISTRICT_ID <- "Checklist District ID"
CHECKLIST_PARAMETERS <- "Checklist Parameters"
DISTRICT_1 <- "District 1"
DISTRICT_2 <- "District 2"
DISTRICT_3 <- "District 3"
DISTRICT_4 <- "District 4"
DISTRICT_5 <- "District 5"
SUMMARY <- "Summary"

create_district_dataframe <- function(district_list) {

    if (is.null(district_list) || length(district_list) == 0) {
        return(data.frame())
    }
    # Parse cell references
    parse_cell <- function(cell_ref) {
        col_match <- regexpr("^[A-Z]+", cell_ref)
        col <- substr(cell_ref, 1, attr(col_match, "match.length"))
        row <- as.numeric(substr(cell_ref, attr(col_match, "match.length") + 1, nchar(cell_ref)))
        return(list(col = col, row = row))
    }
    
    # Get all cell info
    cell_refs <- names(district_list)
    parsed_cells <- lapply(cell_refs, parse_cell)
    rows <- sort(unique(sapply(parsed_cells, function(x) x$row)))
    
    cols <- c("G", "H", "I", "J", "K", "L", "M", "O")
    df <- data.frame(matrix(NA, nrow = length(rows), ncol = length(cols)))
    names(df) <- cols

    for (i in seq_along(cell_refs)) {
        cell_ref <- cell_refs[i]
        parsed <- parsed_cells[[i]]
        col_name <- parsed$col
        row_idx <- which(rows == parsed$row)
        df[row_idx, col_name] <- district_list[[cell_ref]]
    }
    return(df)
}


#' Process data from Excel file and fill the compliance model
#'
#' @param file_path Path to the Excel file
#' @return The filled compliance model
process_input_file <- function(file_path) {
    
    # Determine file type (must be Excel)
    file_ext <- tolower(tools::file_ext(file_path))
    
    if (!file_ext %in% c("xls", "xlsx")) {
        stop("Unsupported file format. Please provide an Excel file (.xls or .xlsx).")
    }
    
    # Initialize data structure to hold cell mappings
    all_data <- list()
    all_data[[INTRODUCTION]] <- list()
    all_data[[CHECKLIST_DISTRICT_ID]] <- list()
    all_data[[CHECKLIST_PARAMETERS]] <- list()
    all_data[[DISTRICT_1]] <- list()
    all_data[[DISTRICT_2]] <- list() 
    all_data[[DISTRICT_3]] <- list()
    all_data[[DISTRICT_4]] <- list()
    all_data[[DISTRICT_5]] <- list()
    all_data[[SUMMARY]] <- list()
        
    cat("Reading Excel file:", file_path, "\n")
    # Read sheet names from Excel
    sheet_names <- readxl::excel_sheets(file_path)
    valid_sheets <- c(
        INTRODUCTION, CHECKLIST_DISTRICT_ID, CHECKLIST_PARAMETERS,
        DISTRICT_1, DISTRICT_2, DISTRICT_3, DISTRICT_4, DISTRICT_5, SUMMARY
    )
    
    # Process each sheet
    for (sheet_name in sheet_names) {
        # Skip if not a recognized sheet
        if (!(sheet_name %in% valid_sheets)) {
            warning("Skipping unknown sheet: ", sheet_name)
            next
        }
        
        # Read the sheet
        cat("Reading sheet:", sheet_name, "\n")
        sheet_data <- readxl::read_excel(file_path, sheet = sheet_name, col_names = FALSE)

        cell_map <- list()

        if (sheet_name == INTRODUCTION) {
            names(sheet_data) <- c("G", "H", "I", "K", "J", "L")
            cell_map[["I3"]] <- sheet_data[[2, "I"]] # read_excel skips first empty columns & rows
        }

        if (sheet_name == CHECKLIST_DISTRICT_ID) {
            names(sheet_data) <- c("A", "B", "C", "D", "E", "F", "G")
            cell_map[["C43"]] <- sheet_data[[43, "C"]]
            
            # Process district info (rows 54-58)
            param_cols <- 2:5
            param_rows <- 54:58
            
            for (col in param_cols) {
                col_letter <- LETTERS[col]
                for (i in 1:5) {
                    row <- param_rows[i]
                    cell_value <- sheet_data[[row, col_letter]]
                    if (col != 2) { 
                        cell_map[[paste0(col_letter, row)]] <- as.numeric(cell_value)
                    } else { # Column B (2) is always text (district names)
                        cell_map[[paste0(col_letter, row)]] <- cell_value
                    } 
                }
            }
        }

        # Checklist parameters
        if (sheet_name == CHECKLIST_PARAMETERS) {
            names(sheet_data) <- c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K", "L", "M", "N", "O", "P", "Q", "R")
            param_cols <- c("E", "H", "K", "N", "Q")
            param_rows <- c(16, 22, 24, 25, 35, 43, 58, 60, 86, 101, 102, 103)
            
            for (col in 1:length(param_cols)) {
                col <- param_cols[col]
                for (row in 1:length(param_rows)) {
                    row <- param_rows[row]
                    cell_value <- sheet_data[[row, col]]
                    cell_map[[paste0(col, row)]] <- as.numeric(cell_value) # all of them are numbers
                }
            }
        }
        
        # District i processing
        if (startsWith(sheet_name, "District ")) {
            names(sheet_data) <- c(
                "A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K", "L", 
                "M", "N", "O", "P", "Q", "R", "S", "T", "U", "V", "W", "X", 
                "Y", "Z", "AA", "AB", "AC", "AD", "AE", "AF", "AG"
            )
            param_cols <- c("G", "H", "I", "J", "K", "L", "M", "O")
            param_rows <- 20:nrow(sheet_data)
            
            for (col in 1:length(param_cols)) {
                col <- param_cols[col]
                for (row in 1:length(param_rows)) {
                    row <- param_rows[row]
                    row_is_empty <- all(is.na(sheet_data[row, param_cols]) | sheet_data[row, param_cols] == "")
                    if (row_is_empty) {
                        next
                    }
                    cell_value <- sheet_data[[row, col]]
                    if (col == "G") {
                        cell_map[[paste0(col, row)]] <- as.character(cell_value)
                    } else {
                        cell_map[[paste0(col, row)]] <- as.numeric(cell_value)
                    }
                }
            }  
        }
        
        for (cell_idx in names(cell_map)) {
            all_data[[sheet_name]][[cell_idx]] <- cell_map[[cell_idx]]
        }
    }
    
    # Fill the compliance model with the processed data
    model <- new_compliance_model()
    
    # First fill sheets, then populate
    model <- fill_sheet(model, INTRODUCTION, all_data[[INTRODUCTION]])
    model <- populate_sheet(model, INTRODUCTION)
    model <- fill_sheet(model, CHECKLIST_DISTRICT_ID, all_data[[CHECKLIST_DISTRICT_ID]])
    model <- populate_sheet(model, CHECKLIST_DISTRICT_ID)
    model <- fill_sheet(model, CHECKLIST_PARAMETERS, all_data[[CHECKLIST_PARAMETERS]])
    model <- populate_sheet(model, CHECKLIST_PARAMETERS)

    for (i in 1:5) {
        district_name <- paste0("District ", i)
        district_df <- create_district_dataframe(all_data[[district_name]])
        model <- fill_sheet(model, district_name, district_df)
        model <- populate_sheet(model, district_name, df = district_df)
    }
    model <- populate_sheet(model, SUMMARY)
    
    city_name <- all_data[[INTRODUCTION]][["I3"]]
    output_json_path <- file.path("out", paste0(city_name, "_compliance_model.json"))
    
    # Create output directory if it doesn't exist
    out_dir <- dirname(output_json_path)
    if (!dir.exists(out_dir)) {
        dir.create(out_dir, recursive = TRUE)
    }

    # Save the processed data to JSON
    save_all_data(model, output_json_path)
    # Generate a summary report
    summary_path <- sub("\\.json$", "_summary.txt", output_json_path)
    save_zoning_stats(model, summary_path)
    
    cat("Data processed and saved to", output_json_path, "\n")
    cat("Summary saved to", summary_path, "\n")
    
    return(model)
}


# Example usage:
# model <- process_input_file("path/to/input.xlsx", "Cambridge", "out/cambridge_data.json")

main <- function() {
    excel_files <- list.files(
        path = "resources", 
        pattern = "\\.(xls|xlsx)$", 
        full.names = TRUE
    )

    # Track skipped sheets by file
    skipped_sheets <- list()
    
    for (file_path in excel_files) {
        file_name <- basename(file_path)
        cat("\n========================================\n")
        cat("Processing:", file_name, "\n")
        
        # Track skipped sheets for this file
        file_skipped_sheets <- character(0)
        
        # Capture warnings
        withCallingHandlers(
            {
                # Process the file and capture errors
                tryCatch({
                    model <- process_input_file(file_path)
                    cat("Successfully processed:", file_name, "\n")
                }, error = function(e) {
                    cat("ERROR processing", file_name, ":", e$message, "\n")
                })
            },
            warning = function(w) {
                # Simplify - just look for "Skipping unknown sheet" at the start
                if (startsWith(w$message, "Skipping unknown sheet:")) {
                    # Extract sheet name - everything after the colon and trim whitespace
                    sheet_name <- trimws(sub("Skipping unknown sheet:", "", w$message))
                    file_skipped_sheets <<- c(file_skipped_sheets, sheet_name)
                }
            }
        )
        
        # Save skipped sheets for this file if any were found
        if (length(file_skipped_sheets) > 0) {
            skipped_sheets[[file_name]] <- file_skipped_sheets
        }
    }
    
    # Print summary of skipped sheets
    cat("\n\n========================================\n")
    cat("SUMMARY OF SKIPPED SHEETS\n")
    cat("========================================\n\n")
    
    if (length(skipped_sheets) == 0) {
        cat("No sheets were skipped across all files.\n")
    } else {
        total_count <- 0
        
        for (file_name in names(skipped_sheets)) {
            sheet_count <- length(skipped_sheets[[file_name]])
            total_count <- total_count + sheet_count
            
            cat("File:", file_name, "-", sheet_count, "sheet(s) skipped\n")
            for (sheet in skipped_sheets[[file_name]]) {
                cat(" - ", sheet, "\n")
            }
            cat("\n")
        }
        
        cat("Total skipped sheets across all files:", total_count, "\n")
    }

    cat("========================================\n")
    cat("Processing complete.\n")
}


if (!interactive()) {

    # Example
    # process_input_file("resources/Bellingham-Compliance-Model.xlsx", "Bellingham", "out/bellingham_data.json")
    
    main()
}
