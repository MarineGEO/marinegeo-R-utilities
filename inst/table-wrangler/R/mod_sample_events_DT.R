sample_event_UI <- function(id) {
  ns <- NS(id)
  tagList(
    
    uiOutput(ns("sample_event_summary"))
    
  )
}

sample_event_server <- function(id, input_list) {
  moduleServer(
    id,
    function(input, output, session) {
      
      output$sample_event_summary <- renderUI({

        if(input_list$output_table_id == "reef-life-survey-data-marinegeo-v1"){

          div(
            card("Check that all Method - Block combinations are represented. This table pulls in L2 data derived from other input files, if it exists. You can also review all metadata values for visibility, direction, time, and photoquadrat status across all files.",
                 DTOutput(session$ns("all_sample_events")),
                 full_screen = TRUE),
            
            card("Check that sample events (dives) in this file are defined in the roster. If one or more divers are listed in the Initials or Diver column (depending on project), then the dive in the data matches the roster",
                 DTOutput(session$ns("file_sample_events")),
                 full_screen = TRUE)
          )
        } else if(str_starts(input_list$output_table_id, "oyster-2025")){
          div(
            card("Check that sample events in this file are defined in the roster. If the partner code, site name and reef code match the roster, then values for the status columns will be present",
                 DTOutput(session$ns("oyster_2025_roster")),
                 full_screen = TRUE),
          )
        } else if(input_list$output_table_id %in%  c("seagrass-biomass-monitoring-v1",
                                                     "seagrass-cover-monitoring-v1",
                                                     "seagrass-macroinvertebrates-monitoring-v1",
                                                     "shoot-count-monitoring-v1",
                                                     # "seagrass-metadata-monitoring-v1",
                                                     "seagrass-macrophyte-monitoring-v1",
                                                     "seagrass-epifauna-monitoring-v1",
                                                     "seagrass-macroalgae-monitoring-v1",
                                                     "seagrass-leaf-monitoring-v1",
                                                     "sheath-and-epibiont-monitoring-v1")){

          navset_card_pill(
            
            nav_panel(
             title = "Unique Quadrats", 
             card("Verify the number of unique quadrats per transect matches the protocol. If the table contains scientific IDs, separate columns show the number of unique quadrat values per ID.",
                  DTOutput(session$ns("num_uniq_quadrats")),
                  full_screen = TRUE)
            ),
            nav_panel(
              title = "Transect - Quadrat Cross Table", 
              card("Verify that quadrat - transect relationships between tables match protocol expectations.",
                   DTOutput(session$ns("quadrat_relationships")),
                   full_screen = TRUE)
            ),
            nav_panel(
              title = "Functional Groups",
              card("Check functional group enrollment",
                   DTOutput(session$ns("sav_functional_groups")),
                   full_screen = TRUE)
            ),
            nav_panel(
              title = "Grouped Totals",
              card("Groups whose totals do not add up. Each row is one failing group: the observed aggregate against the total the group declares.",
                   DTOutput(session$ns("grouped_totals")),
                   full_screen = TRUE)
            )
          )
        } else if(input_list$output_table_id %in%  c("oyster-count-monitoring-v1",
                                                      "oyster-habitat-complexity-monitoring-v1",
                                                      "oyster-height-monitoring-v1",
                                                      #"oyster_biobox_monitoring_v1",
                                                      # "oyster-transect-metadata-monitoring-v1",
                                                      "oyster-substrate-composition-monitoring-v1")){
          
          navset_card_pill(
            
            nav_panel(
              title = "Unique Quadrats", 
              card("Verify the number of unique quadrats per transect matches the protocol. If the table contains scientific IDs, separate columns show the number of unique quadrat values per ID.",
                   DTOutput(session$ns("num_uniq_quadrats")),
                   full_screen = TRUE)
            ),
            nav_panel(
              title = "Transect - Quadrat Cross Table",
              card("Verify that quadrat - transect relationships between tables match protocol expectations. Note that if you are currently working on a composition tab, only the composition quadrats that you are currently processing will be visible.",
                   DTOutput(session$ns("quadrat_relationships")),
                   full_screen = TRUE)
            ),
            nav_panel(
              title = "Functional Groups",
              card("Check functional group enrollment",
                   DTOutput(session$ns("oyster_functional_groups")),
                   full_screen = TRUE)
            ),
            nav_panel(
              title = "Grouped Totals",
              card("Groups whose totals do not add up. Each row is one failing group: the observed aggregate against the total the group declares.",
                   DTOutput(session$ns("grouped_totals")),
                   full_screen = TRUE)
            )
          )
        
        } else if(str_starts(input_list$output_table_id, "fouling")){
          
          navset_card_pill(
            
            nav_panel(
              title = "Unique Panels", 
              card("Verify the number of unique panels per site.",
                   DTOutput(session$ns("num_uniq_panels")),
                   full_screen = TRUE)
            ),
            
            nav_panel(
              title = "Panel ID Relationships",
              card(DTOutput(session$ns("panel_relationships")),
                   full_screen = T)
            ),
            
            nav_panel(
              title = "Fouling Functional Groups",
              card(DTOutput(session$ns("fouling_functional_groups")),
                   full_screen = T)
            ),
            
            nav_panel(
              title = "Fouling Deployment Periods",
              card(DTOutput(session$ns("fouling_deployment_periods")),
                   full_screen = T)
            ),
            
            nav_panel(
              title = "Grouped Totals",
              card("Groups whose totals do not add up. Each row is one failing group: the observed aggregate against the total the group declares.",
                   DTOutput(session$ns("grouped_totals")),
                   full_screen = TRUE)
            )
            
          )
        }
        
      })
      
      ## Selections for annotations ####
      # Rows selected in a summary table that carries sample_event_id are
      # offered to the annotations module as sample-event keys.
      capture_selection <- function(output_name, df_reactive) {
        observeEvent(input[[paste0(output_name, "_rows_selected")]], {
          rows <- input[[paste0(output_name, "_rows_selected")]]
          df <- df_reactive()
          keys <- intersect(c("sample_event_id", "transect"), names(df))
          if (length(rows) == 0 || !"sample_event_id" %in% keys) {
            return()
          }
          input_list$sample_event_selection <- list(
            source = output_name,
            rows = dplyr::ungroup(df)[rows, keys, drop = FALSE]
          )
          input_list$last_selection_source <- "se"
        })
      }

      ## Cross-Habitats ####
      uniq_quadrats_df <- reactive({
        
        if(!("quadrat" %in% colnames(input_list$out_df))){
          df <- tibble(status = "Quadrat column not in table")
          
        } else {
          
          df <- input_list$out_df |>
            dplyr::group_by(sample_event_id, site_name, transect) |>
            dplyr::summarize(`unique quadrats` = dplyr::n_distinct(quadrat),
                             replicates = n()) 
          
          if("scientific_name" %in% colnames(input_list$out_df)){
            
            df <- input_list$out_df |>
              dplyr::group_by(sample_event_id, site_name, transect, scientific_name) |>
              dplyr::summarize(n = dplyr::n_distinct(quadrat)) |>
              dplyr::ungroup() |>
              tidyr::pivot_wider(names_from = scientific_name,
                                 values_from = n,
                                 values_fill = 0) |>
              dplyr::right_join(df) |>
              dplyr::relocate(`unique quadrats`, replicates, .after = "transect")
    
          }
        }
        
        df
      })

      output$num_uniq_quadrats <- renderDT({
        uniq_quadrats_df() %>%
          DT::datatable(
            style = "default"
          )
      })
      capture_selection("num_uniq_quadrats", uniq_quadrats_df)
      
      # Aggregation QC results: the grouped findings the sidebar alert counts.
      # Every aggregation registered for the loaded table is reported, so a
      # table that gains a second one needs no change here. The frames list
      # failing groups only -- that is the .qc_agg_* contract -- so an empty
      # frame is the pass state and gets a status row instead of a blank table.
      grouped_totals_df <- reactive({
        
        results <- input_list$agg_failures
        
        if (length(results) == 0) {
          df <- tibble(status = "No grouped total check applies to this table")
          
        } else {
          
          # The aggregate is named by the column it is reported in, so naming it
          # again in its own column only helps when two are stacked.
          name_aggregate <- length(results) > 1
          
          df <- purrr::imap(results, function(failures, label) {
            
            if (is.null(failures)) {
              out <- tibble(
                status = "Check did not run - the table is empty or a required column is missing"
              )
              
            } else if (nrow(failures) == 0) {
              out <- tibble(status = "All grouped totals add up")
              
            } else {
              out <- failures %>%
                rename(
                  !!label := observed,
                  !!attr(failures, "expected_column") := expected
                )
            }
            
            if (name_aggregate) {
              out <- out %>%
                mutate(aggregate = label) %>%
                relocate(aggregate)
            }
            
            out
            
          }) %>%
            bind_rows()
          
        }
        
        df
      })

      output$grouped_totals <- renderDT({
        grouped_totals_df() %>%
          DT::datatable(
            style = "default",
            options = list(pageLength = 50)
          )
      })
      capture_selection("grouped_totals", grouped_totals_df)
      
      output$quadrat_relationships <- renderDT({
        
        if(!("quadrat" %in% colnames(input_list$out_df))){
          df <- tibble(status = "Quadrat column not in table")
          
        } else if(!"sample_event_id" %in% colnames(input_list$out_df)){ 
          df <- tibble(status = "add sample event ID column!")
          
        } else {
          
          quadrat_tables <- c(
            "seagrass-cover-monitoring-v1",
            "shoot-count-monitoring-v1",
            "seagrass-macroinvertebrates-monitoring-v1",
            "seagrass-macrophyte-monitoring-v1",
            "seagrass-epifauna-monitoring-v1",
            "seagrass-leaf-monitoring-v1",
            "sheath-and-epibiont-monitoring-v1",
            "seagrass-biomass-monitoring-v1",
            "seagrass-macroalgae-monitoring-v1",
            "oyster-count-monitoring-v1",
            "oyster-habitat-complexity-monitoring-v1",
            "oyster-height-monitoring-v1",
            "oyster-substrate-composition-monitoring-v1"
          )
          
          sample_events <- unique(input_list$out_df$sample_event_id)
          
          df <- compact(
            lapply(quadrat_tables, function(x){
              
              tryCatch({
                # Don't load L2 table for the current target table, 
                # use the loaded table instead
                if(x == input_list$output_table_id){
                  input_list$out_df %>%
                    select(sample_event_id, site_name, transect, quadrat) %>%
                    distinct() %>%
                    mutate(table = x,
                           status = T)
                  
                } else {
                  marinegeo.utils::db_arrow_marinegeo(x) %>%
                    filter(sample_event_id %in% sample_events) %>%
                    select(sample_event_id, site_name, transect, quadrat) %>%
                    distinct() %>%
                    collect() %>%
                    mutate(table = x,
                           status = T)
                  
                }
              }, error = function(e){
                NULL
                
              })
            })
          ) %>%
            bind_rows() %>%
            pivot_wider(names_from = table, 
                        values_from = status) %>%
            arrange(site_name, transect, quadrat)
          
        }
        
        df %>%
          DT::datatable(
            style = "default",
            options = list(pageLength = 50)
          )
        
      })
      
      ## Reef Life Survey ####
      get_rls_project <- reactive({

        # L2 extracts span many files, so there is no single project roster
        if(is.null(input_list$project_directory)){
          proj_roster <- NULL
        } else if(str_starts(input_list$project_directory, "EPA-2024/")){
          proj_roster <- "EPA-2024"
        } else if(str_starts(input_list$project_directory, "PAFF-2025/")){
          proj_roster <- "PAFF-2025"
        } else if(str_starts(input_list$project_directory, "EPA-2025/")){
          proj_roster <- "EPA-2025"
        } else {
          proj_roster <- NULL
        }
        
        return(proj_roster)
      })
      
      load_rls_roster <- function(project){
        
        if(str_starts(project, "EPA")){
          
          if(project == "EPA-2024"){
            filepath <- paste0(Sys.getenv("repository_filepath"), "marinegeo-reef-life-survey/L1-data/dive-roster/EPA-2024/EPA_project_dive_roster.xlsx")
            roster_in <- readxl::read_excel(filepath)
            
          } else if(project == "EPA-2025"){
            filepath <- paste0(Sys.getenv("repository_filepath"), "marinegeo-reef-life-survey/L1-data/dive-roster/EPA-2025/Site Metadata and Checklist.xlsx")
            roster_in <- readxl::read_excel(filepath, sheet = "2025")
          }

          roster <- roster_in %>%
            filter(!is.na(`T1 Year`) | !is.na(`T2 Year`)) %>%
            select(`Site Code`, `Site Name`,
                   `T1 Initials`, `T1 Depth`, `T1 Year`, `T1 Month`, `T1 Day`,
                   `T2 Initials`, `T2 Depth`, `T2 Year`, `T2 Month`, `T2 Day`) %>%
            mutate(across(everything(), as.character)) %>% 
            pivot_longer(-all_of(c("Site Code", "Site Name")), names_to = "column_name", values_to = "value") %>%
            mutate(transect = substr(column_name, 1,2),
                   column_name = gsub("T1 ", "", 
                                      gsub("T2 ", "", column_name))) %>%
            pivot_wider(names_from = column_name, values_from = value) %>%
            mutate(Date = ymd(paste(Year, Month, Day, sep ="-")),
                   Depth = as.numeric(Depth)) %>%
            rename(site_code = `Site Code`,
                   site_name = `Site Name`,
                   depth = Depth,
                   date = Date,
                   initials = Initials) %>%
            dplyr::mutate(sample_event_id = paste(gsub(" ", "_", site_name), 
                                                  "RLS", date, depth, sep = "_")) %>%
            select(sample_event_id, site_name, initials)
          
        } else if(project == "PAFF-2025"){
          
          # PAFF 2025 rosters
          roster_dr <- paste0(Sys.getenv("repository_filepath"), "marinegeo-reef-life-survey/L1-data/dive-roster/PAFF-2025/DR 2025 Transect Metadata.xlsx")
          roster_usvi <- paste0(Sys.getenv("repository_filepath"), "marinegeo-reef-life-survey/L1-data/dive-roster/PAFF-2025/USVI Metadata.xlsx")
          roster_bra <- paste0(Sys.getenv("repository_filepath"), "marinegeo-reef-life-survey/L1-data/dive-roster/PAFF-2025/Metadata Table_Brazil.xlsx")
          
          roster <- readxl::read_excel(roster_bra) %>%
            mutate(Date = ymd(paste(Year, Month, Day, sep = "-"))) %>%
            bind_rows(
              readxl::read_excel(roster_dr),
              readxl::read_excel(roster_usvi)
            ) %>%
            rename(site_code = Code,
                   site_name = `SiteName`,
                   depth = Depth,
                   date = Date,
                   diver = Diver) %>%
            dplyr::mutate(sample_event_id = paste(gsub(" ", "_", site_name), 
                                                  "RLS", date, depth, sep = "_")) %>%
            select(sample_event_id, site_name, diver) %>%
            distinct() %>% 
            group_by(sample_event_id, site_name) %>% 
            summarize(diver = paste(diver, collapse=","))
          
        } else {
          roster <- NULL
        }
        
        return(roster)

      }
      
      load_rls_l2_data <- function(){
        
        req_cols <- c("sample_event_id", "site_name", "site_code", "date", "depth", "method", "block", "vis", "direction", "time", "photoquadrats","input_filename")
        
        rls_l2_data <- marinegeo.utils::db_arrow_marinegeo("reef-life-survey-data-marinegeo-v1") %>%
          select(all_of(req_cols)) %>%
          distinct()
        
        return(rls_l2_data)
      }
      
      # ... Roster table ####
      output$file_sample_events <- renderDT({
        
        req(input_list$selected_flag)
        
        req_cols <- c("sample_event_id", "site_name", "date", "depth", "method", "block", "input_filename")
        
        if(is.character(input_list$out_df$depth)){
          df <- tibble(status = "convert depth column to numeric!")
          
        } else if(!is.Date(input_list$out_df$date)){
          df <- tibble(status = "convert date column to a Date data type!")
          
        } else if(!"sample_event_id" %in% colnames(input_list$out_df)){ 
          df <- tibble(status = "add sample event ID column!")
          
        } else if(is.null(input_list$project_directory)){
          df <- tibble(status = "Roster check is only available for L1 files")

        } else if(is.null(get_rls_project())){
          df <- tibble()
          
        } else {
          
          rls_data <- input_list$out_df %>%
            select(any_of(req_cols)) %>%
            distinct()
          
          rls_sample_events <- marinegeo.utils::utl_rls_sample_event_summary(rls_data) %>%
            select(sample_event_id, site_name, date, depth)
          
          df <- left_join(rls_sample_events, load_rls_roster(get_rls_project()), 
                          by = c("sample_event_id", "site_name"))
          
        }
        
        df %>%
          select(-any_of("sample_event_id")) %>%
          DT::datatable(
            style = "default"
          )
        
      })
       
      #### ... RLS sample event summary ####
      output$all_sample_events <- renderDT({
        
        req(input_list$selected_flag)
        
        req_cols <- c("sample_event_id", "site_code", "site_name", "date", "depth", "method", "block", "vis", "direction", "time", "photoquadrats","input_filename")
        
        if(is.character(input_list$out_df$depth)){
          df <- tibble(status = "convert depth column to numeric!")
          
        } else if(!is.Date(input_list$out_df$date)){
          df <- tibble(status = "convert date column to a Date data type!")
          
        } else if(!"sample_event_id" %in% colnames(input_list$out_df)){ 
          df <- tibble(status = "add sample event ID column!")
        
        } else {
          
          site_names <- unique(input_list$out_df$site_name)
          
          # extract year of currently loaded survey
          survey_year <- first(year(input_list$out_df$date))
          
          df_in <- input_list$out_df
          
          if(is.numeric(df_in$vis)){
            df_in <- df_in %>%
              mutate(vis = as.character(vis))
          }
          
          if(is.numeric(df_in$direction)){
            df_in <- df_in %>%
              mutate(direction = as.character(direction))
          }
          
          if(!is.character(df_in$time)){
            df_in <- df_in %>%
              mutate(time = as.character(time))
          }
          
          # project_sample_events <- load_rls_roster(get_rls_project()) %>%
          #   count(sample_event_id) %>%
          #   pull(sample_event_id)
          
          rls_data <- bind_rows(
            df_in %>%
              select(any_of(req_cols)) %>%
              distinct(), 
            
            load_rls_l2_data() %>% 
              filter(!input_filename %in% input_list$loaded_input_filenames) %>%
              filter(site_name %in% site_names,
                     year(date) == survey_year) %>% 
              collect()
          )
          
          rls_sample_events <- marinegeo.utils::utl_rls_sample_event_summary(rls_data)
          
          rls_dive_metadata <- rls_data %>%
            group_by(sample_event_id, site_name) %>% 
            summarize(vis = paste(unique(vis), collapse = ","),
                      direction = paste(unique(direction), collapse = ","),
                      time = paste(unique(time), collapse = ","),
                      photoquadrats = paste(unique(photoquadrats), collapse = ",")
            )
          
          df <- left_join(rls_sample_events, rls_dive_metadata) %>%
            select(site_name, everything())
          
        }
        
        df %>%
          select(-any_of("sample_event_id")) %>%
          DT::datatable(
            style = "default"
          )
      })
      
      # ## Seagrass Monitoring ####
      
      output$sav_functional_groups <- renderDT({
        
        if(!"scientific_name" %in% colnames(input_list$out_df)){
          return(NULL)
        }
        
        input_list$out_df %>%
          count(scientific_name) %>%
          mutate(scientific_id = utl_mg_get_scientific_id(scientific_name)) %>%
          # mutate(
          #   functional_group = utl_mg_assign_functional_groups(
          #     fg_tree = "vegetation",
          #     fg_labels = c("Seagrass", "Algae"),
          #     scientific_name
          #   )
          # ) %>%
          mutate(
            functional_group = utl_mg_assign_ancestor_labels(
              fg_tree = "seagrass_cover",
              scientific_names = scientific_name,
              type = "primary"
            )
          ) %>%
          select(scientific_name, scientific_id, functional_group, n) %>%
          DT::datatable(
            style = "default",
            options = list(pageLength = 50)
          )
      })
      
      # ## Oyster Monitoring ####
      
      output$oyster_functional_groups <- renderDT({
        
        if(!"scientific_name" %in% colnames(input_list$out_df)){
          return(NULL)
        }else if("cover_type" %in% colnames(input_list$out_df)){
          
          df <- input_list$out_df %>%
            mutate(cover_type = case_when(
              cover_type == "other primary" | cover_type == "canopy taxa" ~ scientific_name,
              T~ cover_type
            ))%>%
            count(scientific_name, cover_type) %>%
            mutate(cover_scientific_id = utl_mg_get_scientific_id(cover_type)) %>%
            mutate(scientific_id = utl_mg_get_scientific_id(scientific_name)) %>%
            
            mutate(
              cover_type_functional_group = utl_mg_assign_ancestor_labels(
                fg_tree = "oyster_composition",
                scientific_names = cover_type,
                type = "primary"
              )
            ) %>%
            mutate(
              functional_group = utl_mg_assign_ancestor_labels(
                fg_tree = "oyster_density",
                scientific_names = scientific_name,
                type = "primary"
              )
            ) %>%
            
            select(scientific_name, scientific_id, functional_group, cover_type, cover_scientific_id, cover_type_functional_group)
          
        }else{
          
          df <- input_list$out_df %>%
            count(scientific_name) %>%
            mutate(scientific_id = utl_mg_get_scientific_id(scientific_name)) %>%
            mutate(
              functional_group = utl_mg_assign_ancestor_labels(
                fg_tree = "oyster_density",
                scientific_names = scientific_name,
                type = "primary"
              )
            ) %>%
            select(scientific_name, scientific_id, functional_group, n)
          
        }
        
        
        df %>%
          DT::datatable(
            style = "default",
            options = list(pageLength = 50)
          )
      })
      
      ## Fouling Monitoring ####
      output$num_uniq_panels <- renderDT({
        
        df <- input_list$out_df %>%
          # filter(deployment_period == "90 day") %>%
          group_by(site_name) %>%
          summarize(`Number of Panels` = n_distinct(panel_id),
                    `Earliest Deployment Date` = min(deployment_date),
                    `Latest Deployment Date` = max(deployment_date))
        
        if("retrieval_date" %in% colnames(input_list$out_df)){
          
          df <- df %>%
            left_join(
              input_list$out_df %>%
                group_by(site_name) %>%
                summarize(`Number of Panels` = n_distinct(panel_id),
                          `Earliest Retrieval Date` = min(retrieval_date),
                          `Latest Retrieval Date` = max(retrieval_date))
            )
          
        }
        
        df %>%
          DT::datatable(
            style = "default"
          )
        
      })
      
      output$panel_relationships <- renderDT({
        
        if(!("panel_id" %in% colnames(input_list$out_df))){
          df <- tibble(status = "Panel ID column not in table")
          
        } else if(!"sample_event_id" %in% colnames(input_list$out_df)){ 
          df <- tibble(status = "add sample event ID column!")
          
        } else {
          
          panel_tables <- c(
            "fouling-panel-metadata-v1",
            "fouling-sessile-v1",
            "fouling-cover-v1",
            "fouling-biomass-v1"
          )
          
          sample_events <- unique(input_list$out_df$sample_event_id)
          
          df <- compact(
            lapply(panel_tables, function(x){
              
              tryCatch({
                # Don't load L2 table for the current target table, 
                # use the loaded table instead
                if(x == input_list$output_table_id){
                  input_list$out_df %>%
                    select(sample_event_id, site_name, panel_id) %>%
                    distinct() %>%
                    mutate(table = x,
                           status = T)
                  
                } else {
                  marinegeo.utils::db_arrow_marinegeo(x) %>%
                    filter(sample_event_id %in% sample_events) %>%
                    select(sample_event_id, site_name, panel_id) %>%
                    distinct() %>%
                    collect() %>%
                    mutate(table = x,
                           status = T)
                  
                }
              }, error = function(e){
                NULL
                
              })
            })
          ) %>%
            bind_rows() %>%
            pivot_wider(names_from = table, 
                        values_from = status) %>%
            arrange(site_name, panel_id)
          
        }
        
        df %>%
          DT::datatable(
            style = "default",
            options = list(pageLength = 50)
          )
        
      })
      
      output$fouling_functional_groups <- renderDT({
        
        if(!"scientific_name" %in% colnames(input_list$out_df)){
          return(NULL)
        }
        
        input_list$out_df %>%
          count(scientific_name) %>%
          mutate(scientific_id = utl_mg_get_scientific_id(scientific_name)) %>%
          mutate(
            functional_group = utl_mg_assign_ancestor_labels(
              fg_tree = "fouling",
              scientific_names = scientific_name,
              type = "primary"
            )
          ) %>%
          select(scientific_name, scientific_id, functional_group, n) %>%
          DT::datatable(
            style = "default",
            options = list(pageLength = 50)
          )
      })
      
      output$fouling_deployment_periods <- renderDT({
        
        if(!"deployment_period" %in% colnames(input_list$out_df)){
          return(NULL)
        }
          
        input_list$out_df %>%
          count(sample_event_id, panel_id, deployment_period) %>%
          pivot_wider(names_from = deployment_period, values_from = n) %>%
          DT::datatable(
            style = "default",
            options = list(pageLength = 50)
          )
        
      })
      
      ## Oyster Network Project 2025 ####
      output$oyster_2025_roster <- renderDT({
        
        req(input_list$selected_flag)
        
        if(!"sample_event_id" %in% colnames(input_list$out_df)){ 
          df_out <- tibble(status = "add sample event ID column!")
          
        } else {
          
          roster_filepath <- paste0(Sys.getenv("repository_filepath"), "oyster-network-project-2025/L1-data/oyster-2025-roster/oyster_network_project_2025_roster.csv")
          
          roster <- readr::read_csv(roster_filepath)
          
          df <- input_list$out_df %>%
            select(partner_code, site_name, reef_code) %>%
            distinct()

          roster_columns <- roster %>%
            select(partner, partner_code, site_name, reef_code, deployment_status, retrieval_status, logger_status) %>%
            distinct()
          
          df_out <- left_join(
            df, roster_columns, by = c("partner_code", "site_name", "reef_code")
          )
          
        }
        
        df_out %>%
          DT::datatable(
            style = "default"
          )
        
      })
      
    }
  )
}