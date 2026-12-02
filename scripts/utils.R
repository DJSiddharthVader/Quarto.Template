############################################################
# Dependencies
############################################################
suppressPackageStartupMessages({
    library(magrittr)
    library(tictoc)
    library(glue)
    library(tidyverse)
    # library(forcats)
    # library(lubridate)
})

############################################################
# Chacing/Loading Results
############################################################
`%notin%` <- Negate(`%in%`)

check_cached_results <- function(
    results_file,
    force_redo=FALSE,
    return_data=TRUE,
    silence=FALSE,
    p=NULL,
    results_fnc,
    ...){
    # Now check if the results file exists and load it
    tic()
    if (is.null(results_file)) {
        if (silence) { 
            results <- invisible(results_fnc(...))
        } else {
            message("No results file, will just return data") 
            results <- results_fnc(...)
        }
        return_data <- TRUE
    } else {
        output.filetype <- results_file %>% str_extract('\\.[^\\.]*$') 
        if (!silence) { message(output.filetype) }
        if (output.filetype == '.rds') {
            load_fnc <- readRDS
            save_fnc <- saveRDS
        } else if (output.filetype %in% c('.tsv')) {
            load_fnc <- partial(read_tsv, show_col_types=FALSE)
            save_fnc <- write_tsv
        } else if (output.filetype %in% c('.csv')) {
            load_fnc <- partial(read_csv, show_col_types=FALSE)
            save_fnc <- write_csv
        } else {
            stop(glue('Invalid file extesion: {output.filetype}'))
        }
        # silence functions is specified
        if (silence) {
            load_fnc <- quietly(load_fnc)
            save_fnc <- quietly(save_fnc)
        }
        if (file.exists(results_file) & !force_redo) {
            if (!silence) { message(glue('{results_file} exists, not recomputing results')) }
            if (return_data) {
                if (!silence) { message('Loading cached results...') }
                results <- load_fnc(results_file)
            }
        # or force recompute+cache the data and return it
        } else {
            if (file.exists(results_file) & force_redo) {
                if (!silence) { message(glue('{results_file} exists, recomputing results anyways')) }
            } else {
                if (!silence) { message(glue('No cached results, generating: {results_file}')) }
            }
            dir.create(dirname(results_file), recursive=TRUE, showWarnings=FALSE)
            if (silence) { 
                # results <- invisible(results_fnc(...))
                results <- invisible(results_fnc(...)) %T>% save_fnc(results_file)
            } else {
                results <- results_fnc(...) %T>% save_fnc(results_file)
            }
            # If results dont exist or force_redo is TRUE compute + cache results
            # Assumes save_fnc is of fomr save_fnc(result_object, filename)
        }
    }
    if (!is.null(p)) { p() } # update progress bar if specified
    # Or dont save the results, just return the results
    if (!silence) { toc() }
    if (return_data) {
        return(results)
    } else { 
        return(invisible(NULL))
    }
}

parse_results_filelist <- function(
    input_dir,
    suffix,
    pattern=NA,
    param_delim='_',
    filename.column.name='filename',
    parse_filepath_to_columns=TRUE,
    ...){
    # !!NOTICE!!
    # This will break if any parameter_dir name has a param_delim character in the name or value, 
    # This shouldnt  break if the filename has a single param_delim character in it 
    # i.e. min_resolution-0.45 is fine when param_delim='-'
    #      min_resolution_0.45 is will break with any value for param_delim not '_'
    suffix_pattern <- glue('*{suffix}$')
    # List all results files that exist
    input_dir %>% 
    list.files(
        pattern=suffix_pattern,
        recursive=TRUE,
        full.names=FALSE
    ) %>% 
    tibble(fileinfo=.) %>%
    mutate(filepath=file.path(input_dir, fileinfo)) %>% 
    {
        if (is.na(pattern)) {
            .
        } else {
            filter(., grepl(pattern, filepath))
        }
    } %>% 
    # Extract param info from directory names into structured columns
    {
        if (parse_filepath_to_columns) {
            mutate(., !!filename.column.name := basename(str_remove(fileinfo, suffix))) %>% 
            mutate(fileinfo=dirname(fileinfo)) %>% 
            separate_longer_delim(
                .,
                fileinfo,
                delim='/'
            ) %>%
            separate_wider_delim(
                fileinfo,
                delim=param_delim,
                too_many="merge",  # in case filenames have delim inside
                too_few="align_start",
                names=
                    c(
                        'Parameter',
                        'Value'
                    )
            ) %>%
            pivot_wider(
                names_from=Parameter,
                values_from=Value
            )
        } else {
            .
        }
    } %>% 
    # Fix column types based on content
    readr::type_convert()
}

############################################################
# Data Handling
############################################################
set_col_levels <- function(df, col.name) {
    if (col.name  %in% colnames(df)) {
        col.levels <- ALL_VARIABLE_ORDERINGS[[col.name]]
        if (!is.null(col.levels)) {
            df %>% mutate(!!col.name := fct_drop(factor(!!sym(col.name), levels=col.levels)))
        } else {
            df %>% mutate(!!col.name := as.integer(!!sym(col.name)))
        }
    } else {
        df
    }
}

order_variable_for_plotting <- function(
    df,
    to.skip=NULL,
    to.keep=NULL,
    ...) {
    columns.to.transform <- 
        colnames(df) %>%
        intersect(names(ALL_VARIABLE_ORDERINGS)) %>% 
        {
            if (!is.null(to.skip)) {
                setdiff(., to.skip)
            } else {
                .
            }
        } %>% 
        {
            if (!is.null(to.keep)) {
                intersect(., to.skip)
            } else {
                .
            }
        }
    # print(columns.to.transform)
    for (col.name in columns.to.transform) {
        df <- df %>% set_col_levels(col.name=col.name)
    } 
    return(df)
}

############################################################
# Load Specific sets of data/results
############################################################
list_all_inputs_files <- function() {
    INPUT_FILES_DIR %>%
    parse_results_filelist(suffix='_results.tsv') %>% 
    dplyr::rename('inputs.filepath'=filepath)  %>% 
    select(-c(filename))
}

compute_results_from_input <- function(inputs.filepath, ...){
    inputs.filepath %>%
    read_tsv(show_col_types=FALSE) %>%
    group_by(group_var) %>% 
    summarize(x=var(x))
}

compute_all_results_from_inputs <- function(){
    list_all_inputs_files() %>% 
    mutate(
        results=
            future_pmap(
                .l = .
                .f = compute_results_from_input,
                .progres=TRUE
            )
    ) %>%
    unnest(results)
}

load_all_example_results <- function(force_redo=FALSE, ...){
    check_cached_results(
        ...,
        force_redo = force_redo,
        results_file = OUTPUT_RESULTS_FILEPATH,
        results_fnc = compute_all_results_from_inputs
    )
}
