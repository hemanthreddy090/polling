
library(DBI)
library(shiny)
library(shinydashboard)
library(aws.s3)
library(glue)
library(RMariaDB)
library(tidyverse)
library(janitor)
library(lubridate)
library(data.table)
library(zoo)
library(plotly)
library(dichromat)
library(ggrepel)
library(RColorBrewer)
library(auth0)
library(revgeo)
library(feather)
library(magick)
library(add2ggplot)
library(dplyr)
library(shinyjs)
library(DT)
library(stringi)
library(shinyalert)
library(shinythemes)
library(shinycssloaders)
library(shinyWidgets)
library(RVerbalExpressions)
library(tidypredict)
library(dygraphs)
library(grid)
library(gt)
library(ggtext)
library(openxlsx)
library(formattable)
library(ggridges)
library(patchwork)
library(xts)
library(ggiraph)
library(jpeg)
library(forcats)
library(shinydisconnect)
library(cowplot)
library(gtable)
library(gridExtra)
library(santoku)
library(png)
library(ggplotify)
library(httr)
library(config)
library(tibble)
library(scales)
library(htmltools)
library(huxtable)
library(flextable)
library(knitr)
library(greekLetters)
library(officer)
library(ggforce)
library(stringr)
library(RPostgres)
library(dbplyr)
library(dplyr)
library(jsonlite)
library(arrow)


readRenviron(path = '.Renviron')
#Sys.setenv(TZ="Asia/Kolkata")
source("wind_functions.R", local = T)
source("non_ui_extrapolation_tab.R", local = T)
ui <- tagList( useShinydashboard(),
               shinyjs::useShinyjs(),
               useShinyalert(),
               disconnectMessage(
                 text = "Session ended. Please reload the application and if the issue persists, contact app admin.",
                 refresh = "Reload now",
                 background = "#361755",
                 colour = "white",
                 overlayColour = "grey",
                 overlayOpacity = 0.3,
               ),
               tags$script(src = "navAppend.js"),
               tags$head(tags$link(rel = "stylesheet", 
                                   type = "text/css", 
                                   href = "styles10.css"),
                         
                         tags$link(href="https://fonts.googleapis.com/css?family=Exo+2&display=swap", 
                                   rel="stylesheet"),
                         tags$script(HTML('document.title = "Wind Shear";')),
                        tags$script(JS("setTimeout(function(){history.pushState({}, 'Page Title', '/windvista_v3_dev_shear');},15000);"))
               ),
               
               tags$head(tags$style(HTML(".wind_comb { width: 500px;}"))),
               tags$head(
                 tags$style(HTML("
                 
/* Reduce vertical spacing between sidebar menu tabs */
.skin-blue .sidebar-menu > li > a {
  padding-top: 3px !important;    /* tighter vertical padding */
  padding-bottom: 3px !important;
  line-height: 16px !important;   /* keeps text readable */
}

/* Reduce spacing between input elements in sidebar */
.sidebar .form-group,
.sidebar .shiny-input-container {
  margin-bottom: 4px !important;  /* was ~15px, now tighter */
  margin-top: 0px !important;
}
/* Reduce gap between Shiny inputs in sidebar */
.sidebar .form-group,
.sidebar .shiny-input-container {
  margin-top: 2px !important;
  margin-bottom: 4px !important;
  padding-top: 0 !important;
  padding-bottom: 0 !important;
}

/* Hide sidebar scrollbar
.skin-blue .main-sidebar {
  overflow-y: hidden !important;   
} */


/* Reduce spacing between input elements */
.sidebar .form-group,
.sidebar .shiny-input-container {
  margin-bottom: 6px !important;  /* default ~15px */
  margin-top: 0px !important;
}


/* Home tab fits exactly in viewport */
/* Home tab fits exactly in viewport */
.tab-pane[data-value='home'] {
  background: none !important;
  height: calc(100vh - 90px);
  display: flex;
  flex-direction: column;
  padding: 0;
  margin: 0;
  overflow-y: auto;    /* allow scroll if needed */
  position: relative;
  padding-bottom: 300px; /* same as footer height */
}


/* System details card */
.home-box {
  margin: 10px 20px;
  background: rgba(255, 255, 255, 0.2); /* Lower opacity for better transparency */
  border-radius: 12px;
  z-index: 2;
  position: relative;
  color: #000; /* Ensure text remains readable */
}
/* Fixed footer background (outside the card) */
.home-footer {
  position: fixed;           /* stick to bottom of viewport */
  bottom: 0;
  left: 0;
  width: 100%;               /* full width */
  height: 400px;
  background: url('offshore.png') no-repeat center bottom; /* Original position */
background-position: calc(50% + 170px) calc(100% + 50px);
background-size: 100% auto;
  z-index: -1;                /* sits behind .home-box */
}
      
      .skin-blue .main-header .logo {
        background-color: #6680cf;
      }
      .skin-blue .main-header .navbar {
        background-color: #6680cf; 
      }
      .skin-blue .sidebar {
        background-color: #fcf1da;
        position:fixed;
        height: 90vh; overflow-y: auto;
      }
      #advanced_setting {
        width: 270px !important;
        background-color: #6b479c !important;
        border-radius: 12px;   /* rounded corners */
        padding: 12px;         /* optional, adds spacing inside */
        color: #fff;           /* makes text readable */
     }
      
      section.sidebar .shiny-bound-input.action-button{
        margin-left:15px;
      }
      #wp_logo{
        margin-top: -4px !important;
        padding-right: 10px !important;
        padding-bottom: 10px !important;
      }
      #logout{
        margin-right: 34px;
        margin-left: -37px;
        width: 103% !important;
      }

      #vista_update {
        width: 80%;
        margin-top: 14px;
      }
      .dataTables_wrapper .dataTables_scroll {
      clear: both;
      margin-left: 14px;
      margin-right: 14px;
      }
      
      @media(min-width: 768px){
      .col-sm-12{
        width: 100%;
        margin-top: 33px;
       }
      }

    .content {
        min-height: 635px;
      }
      
      .skin-blue .sidebar{
        height: 94vh;
      }
       /* Selected tab background color */
    .skin-blue .sidebar-menu > li.active > a {
      background-color: #f0a346 !important;
      color: white !important;  /* text color */
      font-weight: bold;
    }
    
    /* Hover color for tabs */
    .skin-blue .sidebar-menu > li > a:hover {
      background-color: #f0a346 !important;
      color: white !important;
    }
    body, label, input, button, select, 
    .tabbable > .nav > li > a, 
    .box-title, 
    .content-wrapper, 
    .main-header .logo,
    .main-header .navbar,
    .sidebar-menu li a,
    .nav-tabs-custom > .nav-tabs > li > a {
      color: black !important;   /* ✅ force black text */
    }
     .box.box-primary > .box-header {
      background-color: #6680cf !important;
      color: white !important;
      font-weight: bold;
      border-radius: 12px 12px 0 0;
    }
    .box.box-primary.collapsed-box > .box-header {
      background-color: #6680cf !important;
    }
    /* Force the title text in box headers to be white */
.box.box-primary > .box-header .box-title {
  color: white !important;
}
/* Make the collapse/expand icon white */
.box.box-primary > .box-header .box-tools .btn-box-tool {
  color: white !important;
}

/* Also on hover (so it doesn’t turn blue again) */
.box.box-primary > .box-header .box-tools .btn-box-tool:hover {
  color: #f0f0f0 !important;  /* slight grey on hover */
}

/* ✅ Selected rows (approaches) */
#allmethod.dataTable tbody tr.selected,
#allmethod.dataTable tbody tr.selected.odd,
#allmethod.dataTable tbody tr.selected.even {
  background-color: #b5e4de !important;   /* teal highlight */
  color: black !important;
}

/* ✅ Deselected (unselected) rows */
#allmethod.dataTable tbody tr,
#allmethod.dataTable tbody tr.odd,
#allmethod.dataTable tbody tr.even {
  background-color: #eaeaea !important;   /* light grey */
  color: black !important;
}

/* ✅ Hover on unselected rows */
#allmethod.dataTable tbody tr:hover,
#allmethod.dataTable tbody tr.odd:hover,
#allmethod.dataTable tbody tr.even:hover {
  background-color: #d6d6d6 !important;   /* slightly darker grey */
  color: black !important;
}

/* ✅ Hover on selected rows */
#allmethod.dataTable tbody tr.selected:hover,
#allmethod.dataTable tbody tr.selected.odd:hover,
#allmethod.dataTable tbody tr.selected.even:hover {
  background-color: #9fd5cc !important;   /* slightly darker teal */
  color: black !important;
}

/* Existing styles... */

      /* Step 3 (allmethod) - Higher specificity */
      #allmethod.dataTable tbody tr td {
        background-color: #eaeaea !important;
      }
      #allmethod.dataTable tbody tr.selected td,
      #allmethod.dataTable tbody tr.selected.odd td,
      #allmethod.dataTable tbody tr.selected.even td {
        background-color: #b5e4de !important;
      }

      /* Override skin-blue theme for selected rows */
      .skin-blue #allmethod.dataTable tbody tr.selected td,
      .skin-blue #allmethod.dataTable tbody tr.selected.odd td,
      .skin-blue #allmethod.dataTable tbody tr.selected.even td {
        background-color: #b5e4de !important;
      }

      /* Hover effects (unchanged) */
      #allmethod.dataTable tbody tr:hover,
      #allmethod.dataTable tbody tr.odd:hover,
      #allmethod.dataTable tbody tr.even:hover {
        background-color: #d6d6d6 !important;
      }
      #allmethod.dataTable tbody tr.selected:hover,
      #allmethod.dataTable tbody tr.selected.odd:hover,
      #allmethod.dataTable tbody tr.selected.even:hover {
        background-color: #9fd5cc !important;
      }

      /* Ensure frosted-glass doesn't interfere */
      .dataTables_wrapper #allmethod tr td {
        backdrop-filter: none !important;
        -webkit-backdrop-filter: none !important;
      }

      /* Match font sizes */
      table.dataTable thead th {
        font-size: 14px;
        font-weight: bold;
      }
      table.dataTable tbody td {
        font-size: 21px;
        font-weight: 600;
      }
    "))
               ),

               tags$style(HTML("
                    /* Custom sorting icon for not sorted columns */
                    table.dataTable thead .sorting {
                      background-image: url('sort_dt.png') !important;
                      background-repeat: no-repeat;
                      background-position: center right;
                    }
                  ")),
               dashboardPage(
                 dashboardHeader(
                   title = img(src = "wp_logo.png", id = "wp_logo", width = 200),
                   tags$li(
                     class = "dropdown",
                     tags$a(
                       href = "#",
                       style = "padding-top: 5px;"
                     ),
                     tags$li(
                       htmlOutput("System_name"),
                       style = "position: absolute;
      left: 50%;
      transform: translateX(-50%);
      padding: 15px;
      color: white;
      font-weight: bold;
      list-style: none;
      font-size: 20px;"
                     ),
                     tags$ul(
                       class = "dropdown-menu",
                       tags$li(
                         tags$a(href = "#", "Dropdown Item 1")
                       ),
                       tags$li(
                         tags$a(href = "#", "Dropdown Item 2")
                       )
                     )
                   ),
                   tags$li(
                     class = "dropdown",
                     textOutput('name')
                   ),
                   
                   tags$li(
                     class = "dropdown",
                     auth0::logoutButton(id = "logout")
                   )
                 ),
                 dashboardSidebar(
                   tags$head(
                     tags$style(HTML("
                      /*.selectize-dropdown-content .option {
                        white-space: normal !important;
                        word-wrap: break-word !important;
                      }*/
                      
                      .selectize-input {
                        white-space: normal !important;  /* Allow text wrapping */
                        overflow-wrap: break-word !important;
                        word-break: break-word !important;
                        height: auto !important; /* Adjust height dynamically */
                        min-height: 40px; /* Ensure proper spacing */
                      }
                      
                      .selectize-dropdown-content {
                        white-space: normal !important;
                        word-wrap: break-word !important;
                      }
                
                      .selectize-dropdown {
                        max-width: 500px !important; /* Adjust dropdown width */
                      }
                      /* ===== Slider background color ===== */
                      .irs-bar, .irs-bar-edge, .irs-line, .irs-line-left, .irs-line-mid, .irs-line-right {
                        background-color: #6b479c !important;   /* Purple track */
                      }

                      /* ===== Update button background color ===== */
                      #update_btn {
                        background-color: #6b479c !important;
                        color: white !important;           /* Text color */
                        border-radius: 12px;                /* This creates rounded edges */
                        border: none;                      /* Optional: removes the default border */
                        padding: 10px 20px;                /* Optional: adds some space inside the button */
                      }
                      #update_btn:hover {
                        background-color: #5d4085 !important;   
                      }
                      #update_btn:active {
                        background-color: #5d4085 !important;
                        transform: scale(0.97);
                      }

                       
                      #advanced_setting.dropdown-toggle + .dropdown-menu {
                        min-width: auto !important;
                        width: 270px !important; /* match button width */
                        left: 15px !important;
                      }
                      
                    "))
                   ),
                   width = 300,
                   tags$br(),
                   sidebarMenu(
                     selectizeInput("combination_select", "Primary Height Combination", choices = NULL)
                     
                     
                   ),
                   
                   sidebarMenu(id = "sidebar",
                               # dropdownButton(circle = FALSE, label = "Advanced Settings", inputId = "advanced_setting",
                               #                sliderInput("alpha", 
                               #                            label = "Alpha Limits", 
                               #                            min = -1.0, 
                               #                            max = 2.0, 
                               #                            step = 0.1,
                               #                            value = c(-0.3,1.3)),
                               #                sliderInput("z0", 
                               #                            label = "Z0 Limits", 
                               #                            min = 0.000000001, 
                               #                            max = 11, 
                               #                            step = 0.1,
                               #                            value = c(0.000000001,11)),
                               #                actionButton("update_btn", "Update")
                               #                
                               # ),
                               tags$br(),
                               checkboxInput("drop_na_check",
                                             label = "Use only time steps containing data for all selected sensors (except for timestamp method)",
                                             value = FALSE),
                               div(hidden(downloadButton("but1", "Download Results")), id = "download_results_div"),
                               menuItem(HTML('<img src="icon/Icons-45.png" height="30px" style="margin-right:8px;"> Home'),tabName = "home"),
                               menuItem(HTML('<img src="icon/Icons-46.png" height="30px" style="margin-right:8px;"> Constant'),tabName = "constant"),
                               menuItem(HTML('<img src="icon/Icons-47.png" height="30px" style="margin-right:8px;"> By Month'),tabName = "by_month"),
                               menuItem(HTML('<img src="icon/Icons-48.png" height="30px" style="margin-right:8px;"> By Direction'),tabName = "by_direction"),
                               menuItem(HTML('<img src="icon/Icons-49.png" height="30px" style="margin-right:8px;"> By Hour'),tabName = "by_hour"),
                               menuItem(HTML('<img src="icon/Icons-53.png" height="30px" style="margin-right:8px;"> By Month and Hour'),tabName = "by_month_and_hour"),
                               menuItem( HTML('<img src="icon/Icons-50.png" height="30px" style="margin-right:8px;"> Timestamp'),tabName = "timestamp"), 
                               menuItem(HTML('<img src="icon/Icons-51.png" height="30px" style="margin-right:8px;"> Extrapolation and Outputs'),tabName = "extrapolation_and_outputs"),
                               menuItem(HTML('<img src="icon/Icons-52.png" height="30px" style="margin-right:8px;"> Wind Veer'),tabName = "wind_veer")
                               # sliderInput("threshold",
                               #             label = "Data Availability Threshold (%) ",
                               #             min = 0,
                               #             max = 99,
                               #             step = 1,
                               #             value = 0),
                               
                   )
                 ),
                 
                 
                 
                 dashboardBody(
                   tabItems(
                     # Home Tab
                     tabItem(tabName = "home",
                             div(class = "home-box",
                                 tags$br(),
                                 wellPanel(
                                   fluidRow(
                                     column(12, DT::dataTableOutput("System_details_table1")%>% withSpinner())
                                   ),
                                   div(class = "home-footer")
                                 )
                             )
                     ),

                     # Constant Tab
                     tabItem(tabName = "constant",
                             tags$style(HTML("
                                .dataTables_wrapper .sorting,
                                .dataTables_wrapper .sorting:after,
                                .dataTables_wrapper .sorting:before,
                                .dataTables_wrapper .sorting_asc:after,
                                .dataTables_wrapper .sorting_asc:before,
                                .dataTables_wrapper .sorting_desc:after,
                                .dataTables_wrapper .sorting_desc:before {
                                  color: black !important;
                                }
                              ")),
                             tags$br(),
                             wellPanel(
                               fluidRow(
                                 box(width = 12,
                                     plotOutput("constant", height = 650) %>% withSpinner(),
                                     title = "Constant Plot",
                                     status = "primary", 
                                     solidHeader = TRUE, 
                                     collapsible = TRUE,
                                     collapsed = FALSE
                                 ),
                                 box(width = 12,
                                     dataTableOutput("constant_table") %>% withSpinner(),
                                     tags$br(),
                                     DTOutput("constant_plot_alpha_comb") %>% withSpinner(),
                                     title="Constant Table",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE
                                 ),
                               )
                             )
                     ),
                     tabItem(tabName = "by_month",
                             tags$style(HTML("
                             button.btn.dropdown-toggle[data-id='bymonth_select'] {
            background-color: #6b479c !important; /* Steel Blue */
            border-color: black !important;
        }

        /* Optional: Change style when the mouse hovers over the button */
        button[data-id='bymonth_select']:hover {
            border-color: black !important;
        }
        button.btn.dropdown-toggle[data-id='bymonth_select_ridge'] {
            background-color: #6b479c !important; /* Steel Blue */
            border-color: black !important;
        }
        button[data-id='bymonth_select_ridge']:hover {
            border-color: black !important;
        }
        button[data-id='bymonth_select']::before {
    content: 'Select Month';
    position: absolute;
    left: 12px;
    top: 50%;
    transform: translateY(-50%);
    color: #ffffff;
    font-size: 15px;
    font-weight: 600;   
    pointer-events: none;
        }
         button[data-id='bymonth_select_ridge']::before {
    content: 'Select Month';
    position: absolute;
    left: 12px;
    top: 50%;
    transform: translateY(-50%);
    color: #ffffff;
    font-size: 15px;
    font-weight: 600;   
    pointer-events: none;
         }
        
                            ")),
                             tags$br(),
                             wellPanel(
                               fluidRow(
                                 uiOutput("test1"),
                                 box(width = 12,
                                     DTOutput("bymonth_plot_alpha_value2",width = "100%") %>% withSpinner(),
                                     tags$br(),
                                     uiOutput("bymonth_table"),
                                     title="By Month Table",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 box(width = 12,
                                     fluidRow(column(12, plotOutput("bymonth_ridge_plot_all_month",height = 500) %>% withSpinner())),
                                     tags$br(),
                                     fluidRow(column(12, DTOutput("alpha_table_bymonth_ridge",width = "100%") %>% withSpinner())),
                                     title="All Month Ridge Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 box(width = 12,
                                     plotOutput("alpha_bar_graph") %>% withSpinner(),
                                     title="Alpha Bargraph",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE)
                                 
                               ),
                               uiOutput("Alpha_values_by_month")
                             )
                     ),
                     #By Direction
                     tabItem(tabName = "by_direction",
                             tags$style(HTML("
                             button.btn.dropdown-toggle[data-id='bydirection_select'] {
            background-color: #6b479c !important; /* Steel Blue */
            border-color: black !important;
        }

        /* Optional: Change style when the mouse hovers over the button */
        button[data-id='bydirection_select']:hover {
            border-color: black !important;
        }
        button.btn.dropdown-toggle[data-id='bydirection_select1'] {
            background-color: #6b479c !important; /* Steel Blue */
            border-color: black !important;
        }
        button[data-id='bydirection_select1']:hover {
            border-color: black !important;
        }
         button[data-id='bydirection_select']::before {
    content: 'Select Direction';
    position: absolute;
    left: 12px;
    top: 50%;
    transform: translateY(-50%);
    color: #ffffff;
    font-size: 15px;
    font-weight: 600;   
    pointer-events: none;
         }
         button[data-id='bydirection_select1']::before {
    content: 'Select Direction';
    position: absolute;
    left: 12px;
    top: 50%;
    transform: translateY(-50%);
    color: #ffffff;
    font-size: 15px;
    font-weight: 600;   
    pointer-events: none;
         }
        
                            ")),
                             
                             tags$br(),
                             wellPanel(
                               fluidRow(
                                 box(width= 12,
                                     fluidRow(
                                       column(3,
                                              uiOutput("ui_input_bydirection")
                                              
                                       )
                                     ),
                                     tags$br(),
                                     plotOutput("Bydirection_plot",height = 500) %>% withSpinner(),
                                     title = "By Direction Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE
                                 ),
                                 box(width = 12,
                                     DTOutput("bydirection_plot_alpha_value2",width = "100%") %>% withSpinner(),
                                     tags$br(),
                                     DTOutput("alpha_table_direction",width = "100%") %>% withSpinner(),
                                     tags$br(),
                                     uiOutput("bydirection_table"),
                                     title="By Direction Table",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 box(width= 12,
                                     plotOutput("Bydirection_diurinal_plot") %>% withSpinner(),
                                     title = "Diurnal Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 uiOutput("bydirection_grid_plot"),
                                 box(width = 12,
                                     plotOutput("bydirection_proportion",height = 500) %>% withSpinner(),
                                     title="Proportional Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 box(width = 12,
                                     plotOutput("Bydirection_wind_rose",height = 500) %>% withSpinner(),
                                     title="Wind Rose Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE)
                               )
                             )
                     ),
                     tabItem(tabName = "by_hour",
                             tags$style(HTML("
                             button.btn.dropdown-toggle[data-id='byhour_select'] {
            background-color: #6b479c !important; /* Steel Blue */
            border-color: black !important;
        }

        /* Optional: Change style when the mouse hovers over the button */
        button[data-id='byhour_select']:hover {
            border-color: black !important;
        }
        button.btn.dropdown-toggle[data-id='byhour_select_freq'] {
            background-color: #6b479c !important; /* Steel Blue */
            border-color: black !important;
        }
        button[data-id='byhour_select_freq']:hover {
            border-color: black !important;
        }
        button[data-id='byhour_select']::before {
    content: 'Select Hour';
    position: absolute;
    left: 12px;
    top: 50%;
    transform: translateY(-50%);
    color: #ffffff;
    font-size: 15px;
    font-weight: 600;   
    pointer-events: none;
        }
   button[data-id='byhour_select_freq']::before {
    content: 'Select Hour';
    position: absolute;
    left: 12px;
    top: 50%;
    transform: translateY(-50%);
    color: #ffffff;
    font-size: 15px;
    font-weight: 600;   
    pointer-events: none;
        }
        
                            ")),
                             
                             tags$br(),
                             wellPanel(
                               fluidRow(
                                 box(width = 12,
                                     fluidRow(
                                       column(3,
                                              uiOutput("ui_input_byhour"))),
                                     tags$br(),
                                     plotOutput("byhour_plot_home_tab", height = 500) %>% withSpinner(),
                                     title="By Hour Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 box(width = 12,
                                     DTOutput("byhour_plot_alpha_value2") %>% withSpinner(),
                                     tags$br(),
                                     DTOutput("alpha_table_hour") %>% withSpinner(),
                                     tags$br(),
                                     uiOutput("byhour_table"),
                                     title="By Hour Table",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 box(width = 12,
                                     plotOutput("diurnal_plot_home_tab",height = 600) %>% withSpinner(),
                                     title="Diurnal Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 box(width = 12,
                                     plotOutput("windshear_profile",height = 500) %>% withSpinner(),
                                     title="Mean Wind Shear Profile",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),
                                 
                                 box(width = 12,
                                     plotOutput("variation_alpha_byhour",height = 500) %>% withSpinner(),
                                     title="Proportional Plot",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE)
                               ),
                               uiOutput("frequency_distribution_by_hour")
                             )
                     ),
                     tabItem(tabName = "by_month_and_hour",
                             tags$br(),
                             wellPanel(
                               # uiOutput("by_month_hour_tab_2"),
                               fluidRow(box(width = 12,
                                            div(DTOutput("matrix_alpha") %>% withSpinner(),style = 'overflow-x: auto'),
                                            title="Variation in Alpha by Month and Hour Table",
                                            status = "primary",
                                            solidHeader = TRUE,
                                            collapsible = TRUE,
                                            collapsed = FALSE
                               )),
                               fluidRow(box(width = 12,
                                            div(DTOutput("bymonthhour_plot_alpha_value1") %>% withSpinner(),style = 'overflow-x: auto'),
                                            title="Month Hour Table",
                                            status = "primary",
                                            solidHeader = TRUE,
                                            collapsible = TRUE,
                                            collapsed = FALSE
                               )),
                               fluidRow(
                                 box(width = 12,
                                     div(DTOutput("matrix_capped_alpha") %>% withSpinner(),style = 'overflow-x: auto')
                                     ,title="Variation in Capped Alpha by Month and Hour Table",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE
                                 )
                               )
                             )
                     ),
                     #Timestamp
                     tabItem(tabName = "timestamp",
                             tags$br(),
                             wellPanel(
                               box(width= 16,
                                   fluidRow(dygraphOutput("timestamp_dygraph_display1") %>% withSpinner()),
                                   title = "Power Law",
                                   status = "primary",
                                   solidHeader = TRUE,
                                   collapsible = TRUE,
                                   collapsed = FALSE),
                               
                               box(width= 13,
                                   fluidRow(DTOutput("timestamp_plot_alpha_value1") %>% withSpinner()),
                                   title = "Timestamp Table",
                                   status = "primary",
                                   solidHeader = TRUE,
                                   collapsible = TRUE,
                                   collapsed = FALSE),
                               
                               uiOutput("timestamp_dygraph_display_uioutput"),
                               uiOutput("frequency_distribution_time_stamp"),
                               uiOutput("timestamp_aplha_binning_plot_uioutput")
                             )     
                     ),
                     tabItem(tabName = "extrapolation_and_outputs",
                             tags$style(
                               HTML(
                                 "
          /* General Content Padding */
          .content {
            padding: 15px 15px 0px 0px;
            margin-right: auto;
            margin-left: auto;
          }
          /* Selected row background color */
          table.dataTable tbody tr.odd.selected,
          table.dataTable tbody tr.even.selected,
          table.dataTable tbody tr.odd.selected td,
          table.dataTable tbody tr.even.selected td {
            background-color: #b2d8d8 !important;
            color: black !important;
          }
          
          /* Default checkbox box */
          table.dataTable tbody td.select-checkbox:before{
            content: ' ';
            margin-top: -2px;
            margin-left: -8px;
            width: 16px;
            height: 16px;
            display: block;
            position: absolute;
            background-color: #fff;
            border: 1px solid #aaa; /* Added border for visibility */
          }
          /* Wrap long text inside DataTable cells */
#summ_tab1 table.dataTable td {
  white-space: normal !important;
  word-break: break-word;
}

/* Optional: limit width of text column */
#summ_tab1 table.dataTable td:nth-child(2) {
  max-width: 420px;
}

#summ_tab2 table.dataTable td.select-checkbox {
    width: 30%;
}

#summ_tab2 table.dataTable td:nth-child(2) {
    width: 50%;
    text-align: left !important;
    padding-left: 65px;
}

          /* Tick mark when selected */
          table.dataTable tr.selected td.select-checkbox:after {
            content: '\\2714'; /* ✔ Checkmark */
            font-size: 14px;
            margin-top: -11px;
            margin-left: -8px;
            width: 16px;
            height: 16px;
            text-align: center;
            text-shadow: none !important;
            color: #000000; /* Change tick color here */
            position: absolute;
          }
          
          /* Align checkbox selector vertically */
          table.dataTable tbody td.select-checkbox:before, 
          table.dataTable tbody td.select-checkbox:after, 
          table.dataTable tbody th.select-checkbox:before, 
          table.dataTable tbody th.select-checkbox:after{
            top: 1.0em;
          }
          "
                               )
                             ), # End of tags$style
                             
                             tags$style(HTML("
                             .content {
                                padding: 15px 15px 0px 0px;
                                margin-right: auto;
                                margin-left: auto;
                              }
                              table.dataTable tbody tr.odd.selected,
                              table.dataTable tbody tr.even.selected,
                              table.dataTable tbody tr.odd.selected td,
                              table.dataTable tbody tr.even.selected td {
                                background-color: #b2d8d8 !important;
                                color: black !important;
                              }")),
                             tags$br(),
                             tags$br(),
                             tags$br(),
                             tags$br(),
                             box(width = 12,
                                 fluidRow(
                                   column(7,align="center",DT::dataTableOutput('finalwindspeeds') %>% withSpinner()),
                                   column(3,align="center",
                                          # actionButton("vista_update", "Update to Windvista"),
                                           actionButton("but2", "Update to Windvista"),
                                          uiOutput("shear_note")
                                   ),
                                 ),
                                 title="Final Windspeed",
                                 status = "primary",
                                 solidHeader = TRUE,
                                 collapsible = TRUE,
                                 collapsed = FALSE)
                             ,
                             tags$br(),

                             box(width = 12,
                                 plotOutput("finalplot_3", height = 650) %>% withSpinner(),
                                 title = "Final Wind Speed Shear Plot",
                                 status = "primary",
                                 solidHeader = TRUE,
                                 collapsible = TRUE,
                                 collapsed = FALSE
                             ),

                             tags$br(),

                             wellPanel(
                               fluidRow(

                                 box(width= 12,
                                     fluidRow(
                                       column(6,
                                              tags$div(
                                                id = "my_text",
                                                style = "text-align: center; font-weight: bold; color: black;",
                                                "Step 1: Select/Deselect entire combination."
                                              ),
                                              DTOutput('summ_tab1') %>% withSpinner(),
                                              # HTML("<p style='font-size: 15px; color: black; margin-top: 5px;'>*Note: Please Select one Combination for download</p>"),
                                              HTML("<p style='font-size: 15px; color: black; margin-top: 5px;'>*Note: Grey color corresponds to deselected approaches</p>")
                                       ),
                                       column(6,
                                              tags$div(
                                                id = "my_text",
                                                style = "text-align: center; font-weight: bold; color: black;",
                                                "Step 2: Select/Deselect entire Law."
                                              ),
                                              align="center",
                                              DTOutput('summ_tab2') %>% withSpinner(),
                                              uiOutput("ht_x2")

                                       )
                                     ),
                                     fluidRow(
                                       column(6,
                                              br(),
                                              tags$div(id = "my_text", style = "text-align: center; font-weight: bold; color: black;", "Step 3: Select/Deselect individual approaches.")
                                       )
                                     ),
                                     fluidRow(
                                       # fluidRow(
                                       column(12,
                                              # fluidRow(
                                              DTOutput('allmethod') %>% withSpinner()
                                       )

                                       #column(12,DTOutput('x2') %>% withSpinner())
                                       # )
                                     ),

                                     title="Summary Table",
                                     status = "primary", solidHeader = TRUE, collapsible = TRUE,collapsed = FALSE),
                                 tags$hr(),
                                 box(width = 12,
                                     fluidRow(
                                       column(2,
                                              tags$style(".container { border:2px solid steelblue;
                                                      width: 100%; height: 500px;
                                                      overflow-y: scroll; }"),
                                              uiOutput("summary_radio_btn")
                                       )
                                     ),
                                     plotOutput("comparison_plot",height = 650) %>% withSpinner(),
                                     title="Wind Comparison",
                                     status = "primary",
                                     solidHeader = TRUE,
                                     collapsible = TRUE,
                                     collapsed = FALSE),



                                 tags$br(),
                                 tags$br(),
                                 withMathJax(),


                               )
                             ), tags$img(src = 'Footer_illustration-07.png', style = 'margin-top: -90px; position: relative; z-index: 0; width: 104%;'),style = "margin-top : -64px;"
                     ),
                     tabItem(tabName = "wind_veer",
                             wellPanel(
                               fluidRow(
                                 uiOutput("wind_veer_ui") %>% withSpinner()
                               )
                             )
                     )
                   ),
                   
                   tags$style(HTML("
    /*   .content-wrapper {
        background-image: url('bg4.png');
        background-repeat: no-repeat;
        background-size: cover;
      } */
      /* Remove white/gray background inside tabs */
.content-wrapper .tab-content {
  background: transparent !important;
}

.content-wrapper .tab-pane {
  background: transparent !important;
}

.content-wrapper .box {
  background: transparent !important;
  border: none !important; /* optional, remove borders */
} 
      .skin-blue .main-header .logo {
        background-color: #361752;
      }
      .skin-blue .main-header .navbar {
        background-color: #361752; 
      }
       .main-header .sidebar-toggle {
      margin-left: 57px; /* adjust horizontal alignment */
    }
      .skin-blue .main-header {
        position: fixed;
        width: 100%;
        z-index: 1030; /* Adjust z-index if needed */
      }
      .modal-footer .btn-default {
        color: white;
      }.centered-button {
        display: flex;
        justify-content: center;
        align-items: center;
        margin: 15px 0;
      }
      .selectize-input.full {
width: 100% ;
}
    
                              .formula_img{
                              display: block;
    margin-left: auto;
    margin-right: auto;
    border-radius: 17px;
    margin-top: 14px;
    margin-bottom: 14px;
                              }
                            .dropdown .dropdown-menu{
                            width : 100% !important;
                            }
                            #advanced_setting .dropdown .dropdown-menu{
                                top: -1075%;
                                width : 100%;
                            }
                            #name {
        color: white;
        font-weight: bold;
        display: flex;
        align-items: center;
        height: 100%;
        margin: -5px;
        padding: 0;
      }
                            #ss-connect-dialog {
    background: #361755a6 !important;
    color: white !important;
    width: 650px !important;
    transform: translateX(-50%) translateY(0) !important;
    font-size: 22px !important;
    top: 200px !important;
    position: absolute !important;
    bottom: auto !important;
    left: 50% !important;
    padding: 0.8em 1.5em !important;
    text-align: center !important;
    height: 300px !important;
    opacity: 1 !important;
    z-index: 99999 !important;
    border-radius: 3px !important;
    box-shadow: rgba(0, 0, 0, 0.3) 3px 3px 10px !important;
                            }
                            
  td {
  text-align: center;
  /* center checkbox horizontally */
  vertical-align: middle;
  /* center checkbox vertically */
  padding-top: 15px;
  }
#ss-connect-dialog a {
    display: block !important;
    color: #fff !important;
    font-size: 0 !important;
    margin-top: 22px !important;
    font-weight: normal !important;
}

#excludeui {
  display: none;
}

#cancel {
  margin-left: 320px;
}

#method_msg{
font-weight: 600;
}
#vista_update{
color: white;
height: 50px;/* Set text color to white */;
width:80%;
}
#but2 {
  background-color: #6b479c !important;  /* purple */
  color: white !important;               /* text */
  border-radius: 12px;                   /* rounded corners */
  height: 50px;
  width: 95%;
  border: none;                          /* remove default border */
  display: flex;
  justify-content: center;
  align-items: center;
}

/* Optional: hover effect */
#but2:hover {
  background-color: #825cb5 !important;  /* slightly lighter purple */
}
#but1 {
  color: white;
  background-color: #6b479c !important; /* custom purple */
  border-radius: 12px; /* rounded corners */
  height: 50px;
  width: 95%;
  display: flex;
  justify-content: center;
  align-items: center;
  border: none; /* remove default border */
}

#download_results_div{
  margin-bottom: 13px;
  text-align: center;
  margin-left: 15px;
}


#drop1{
color: white;
height: 50px;/* Set text color to white */;
width:80%;
}
#click_tabfile{
color: white; /* Set text color to white */;
height: 50px; /* Adjust the height as needed */;
width:80%;
}
#download_plots{
color: white; /* Set text color to white */;
vertical-align: center !important;
align-items: center !important;
width:80%;
height: 50px; /* Adjust the height as needed */;
}
#download_tab_file{
    color: white; /* Set text color to white */;
    width: 80%;
    line-height: 11px;
}
#summary_tsv{
color: white; /* Set text color to white */;
height: 50px; /* Adjust the height as needed */;
width: 80% !important;
}
table.dataTable thead th{
font-size: 20PX;
    font-weight: 500;
}
table.dataTable.display tbody td{
    font-size: 21px;
    font-weight: 600;
}
table.dataTable tbody td{
font-size: 21px;
    font-weight: 600;
}

#scale_factor_value{
height: 36px;
}

       .dropdown-menu label.control-label {
        color: black;
      }
.dygraph-legend{
width: 933px !important;
    top: -8px !important;
    left: 12px !important;
    text-align: left !important;
background: #ffffff05 !important;
}
#momm_user_input {
    height: 34px;
}
#go{
text-transform: none;
}

#formulaUsed {
    position: absolute;
    font-size: 18px;
    margin-top: -20px;
    margin-left: 20px;
    padding-right: 10px;
    
    
  
}
.actions-btn.bs-deselect-all.btn.btn-default {
    width: 100px !important;
    margin-left: 10px;
    border-radius: 10%;
    
}
#update_btn {
  margin-left: 0px !important;
}

#ht_x2_inp + .selectize-control .selectize-input {
        width: 200px !important; /* Adjust width as needed */
      }
.bootstrap-select .dropdown-menu {
    min-width: 80%!important;
    -webkit-box-sizing: border-box;
    -moz-box-sizing: border-box;
    box-sizing: border-box;
    min-height: 20%!important;
}
.bs-searchbox .form-control {
    margin-bottom: 0;
    width: 100%;
    float: none;
    height: 30px !important;
}

.btn-group, .btn-group-vertical {
    position: relative;
    display: inline-block;
    vertical-align: middle;
    display: flex;
    justify-content: space-between;
}
.checkbox {
    position: relative;
    display: block;
    margin-top: 0px;
    margin-bottom: 0px;
}
table.dataTable.row-border tbody th, table.dataTable.row-border tbody td, table.dataTable.display tbody th, table.dataTable.display tbody td {
    padding: 4px;
}



 
/* Reduced spacing above and below checkbox in Extrapolation table but it impacts all other check box. But, this impacts all the checkboxes
.form-group.shiny-input-container {
    margin-bottom: -20px;
    margin-top: 0px;
}
*/

/* Changed font size of all the table headers */
table.dataTable thead th {
  font-size: 14PX;
  font-weight: bold;
}

#all_data{
  display: none;
}

/* Added CSS for all the three boxes in Extrapolation tab. But since it is all in terms of pixels, it impacts the site when resized. Some tinkering with styling and using % instead of px might help 
#summary_val_box {
position: absolute;
margin-top: 25px;
padding-left: 200px !important;
background-color: white !important;
}

#summary_radio_btn {
margin-top: 20px;
}

#group_input1 {
margin-top: 22px;
width: 170%;
margin-left: -15px;
}


*/
    "))
                 )                    
                 
                 
               )
               
)



server <- function(input, output,session) { 
  # #   
  # # })
  rv <- reactiveValues(
    last_valid_tab1_sel = NULL, # For the first table
    last_valid_tab2_sel = NULL  # For the second table
  )
  
  # 2. Create a proxy for each table you want to control.
  proxy_summ_tab1 <- dataTableProxy("summ_tab1")
  proxy_summ_tab2 <- dataTableProxy("summ_tab2")
  
  #observe event for first table
  observeEvent(input$summ_tab1_rows_selected, {
    
    current_selection <- input$summ_tab1_rows_selected
    
    # Check if the selection is now empty (user deselected the last row)
    if (length(current_selection) == 0) {
      
      # Show a notification
      showNotification(
        "You cannot deselect all combinations. At least one must remain selected.",
        type = "error",
        duration = 5
      )
      
      
      # Revert to the last known valid selection using the proxy
      selectRows(proxy_summ_tab1, selected = rv$last_valid_tab1_sel)
      
    } else {
      # If the selection is valid, update our memory for the next click
      rv$last_valid_tab1_sel <- current_selection
    }
    
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  #observe event for second table
  observeEvent(input$summ_tab2_rows_selected, {
    
    current_selection <- input$summ_tab2_rows_selected
    
    if (length(current_selection) == 0) {
      showNotification(
        "You cannot deselect all Laws. At least one must remain selected.",
        type = "error",
        duration = 5
      )
      selectRows(proxy_summ_tab2, selected = rv$last_valid_tab2_sel)
    } else {
      rv$last_valid_tab2_sel <- current_selection
    }
    
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  observe({
    shinyalert("Data Loading",
               "Please wait...", type = "",
               closeOnEsc = FALSE, closeOnClickOutside = FALSE,
               imageUrl = "wind.gif",
               showConfirmButton = FALSE)
  })
  
  
  
  

  is_download <- reactiveValues()
  is_download$yes <- FALSE
  first_load <- reactiveVal(TRUE)
  polling <- reactiveVal(FALSE)  # Controls polling state
  timer <- reactiveTimer(30000)
  # 
  observe({
    dir.create(session$token)
    dir.create(paste0(session$token,"/summary_tab"))
    dir.create(paste0(session$token,"/Shear Analysis"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Constant"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Month"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Shear-Profile-Plots"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Distribution plots"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Direction"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Shear-Profile-Plots"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Distribution-Plots"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Hour"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Shear-Profile-Plots"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Distribution-plots"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Timestamp"))
    dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Extrapolation-Outputs"))
    dir.create(paste0(session$token,"/Shear Analysis/03 Tables"))
    dir.create(paste0(session$token,"/Shear Analysis/03 Tables/Month-Hour"))
    dir.create(paste0(session$token,"/Shear Analysis/03 Tables/Extrapolation-Outputs"))
    dir.create(paste0(session$token,"/Shear Analysis/03 Tables/Direction"))
    dir.create(paste0(session$token,"/Shear Analysis/02 Report"))
    dir.create(paste0(session$token,"/raw_txt"))
    dir.create(paste0(session$token,"/overall_report_tables"))
  })

  click_event <- reactiveValues(x = 0,gp=0, y= 0, z= 0, k= 0, mul= 1,anemometer=0, windrose= NULL, bymonthhourtable= NULL, windshear_profile= NULL)

  windvista_con <- function(){
    dbConnect(
      drv = RPostgres::Postgres(),
      dbname = Sys.getenv('dbname'),
      host = Sys.getenv('host'),
      user = Sys.getenv('username'),   # Note: 'user' not 'username'
      password = Sys.getenv('password'),
      port = as.integer(Sys.getenv('port')),
      options = Sys.getenv('DB_Cred')
    )
  }
  
  renderwind_db_connect <- function(){
    dbConnect(
      drv=RMariaDB::MariaDB(),
      dbname = Sys.getenv("WS_DBNAME2"),
      host = Sys.getenv("WS_DBHOST2"),
      username = Sys.getenv("WS_DBUSERNAME2"),
      password = Sys.getenv("WS_DBPASSWORD2"))
  }
  
  systems_list <- reactive({
    print('systems_list')
    con <- dbConnect(
      drv=RMariaDB::MariaDB(),
      dbname = Sys.getenv("WS_DBNAME2"),
      host = Sys.getenv("WS_DBHOST2"),
      username = Sys.getenv("WS_DBUSERNAME2"),
      password = Sys.getenv("WS_DBPASSWORD2"))

    con %>%
      dbReadTable("masts") -> list

    con %>%
      dbDisconnect()

    list
  })
  
  # get_initial_settings <- reactive({
  # print("=============rds checker reactive is running====================")
  # get_prsid()->get_prsid
  # windvista_con() %>%
  #   tbl("shear_analysis") %>%
  #   filter(system_id==get_prsid) %>%
  #   collect()->windvista_dat
  # windvista_dat$system_id->system_id
  # result <- dbGetQuery(
  #   windvista_con(),
  #   glue_sql("SELECT * FROM systems WHERE id = {system_id}", .con = windvista_con())
  # )
  # result %>% as.tibble()->con2
  # 
  # con2 %>%
  #   filter(id==system_id) %>%
  #   collect()->systempage
  # systempage$analysis_id->analysis_id
  # 
  # glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
  # dbGetQuery(windvista_con(), que)->result3
  # 
  # result3$user_id->project_owner_id
  # result3$organization_id->org_id
  # ana <- glue::glue("select * from analysis where id = {analysis_id}")
  # analysis_table <- dbGetQuery(windvista_con(),ana)
  # analysis_table %>%
  #   collect()->analysis_table
  # analysis_table$user_id->analysis_owner_id
  # analysis_table$project_id->project_id
  # 
  # adv_obj_name <- paste0(project_owner_id, "/", project_id, "/", analysis_owner_id, "/", 
  #                        analysis_id, "/", system_id, "/shear/advance_settings.rds")
  #   
  #   # Check if the object exists on S3
  #   rds_present_s3 <- aws.s3::object_exists(
  #     object = adv_obj_name,
  #     bucket = Sys.getenv("AWS_S3_BUCKET"),
  #     key = Sys.getenv("AWS_ACCESS_KEY_ID"),
  #     secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
  #     region = Sys.getenv("AWS_DEFAULT_REGION")
  #   )
  #   
  #   if (rds_present_s3) {
  #     # If it exists, read the RDS file from S3
  #     advanced_setting_rds <- aws.s3::s3readRDS(
  #       object = adv_obj_name,
  #       bucket = Sys.getenv("AWS_S3_BUCKET"),
  #       key = Sys.getenv("AWS_ACCESS_KEY_ID"),
  #       secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
  #       region = Sys.getenv("AWS_DEFAULT_REGION")
  #     )
  #     
  #     print("-------------Returning a list with the values from the file-----------")
  #     
  #       list(
  #         alpha = c(advanced_setting_rds$alpha[1], advanced_setting_rds$alpha[2]),
  #         z0 = c(advanced_setting_rds$z0[1], advanced_setting_rds$z0[2])
  #       )
  # 
  #     
  #   } else {
  #     # If it does not exist, return a list with default values
  #       list(
  #         alpha = c(-0.3, 1.3),
  #         z0 = c(0.000000001, 11)
  #       )
  #     
  #   }
  # })
  
  
  # vals <- reactiveValues(
  #   alpha = NULL,
  #   z0 = NULL
  # )
  # observe({
  #   # Get the latest data from your reactive expression
  #   print("----------------assigned values to vals$alpha and z0----------------------")
  #   settings <- get_initial_settings()
  #   
  #   # Assign the new values to your vals object
  #   vals$alpha <- settings$alpha
  #   vals$z0 <- settings$z0
  # })
  
  # Update only when button clicked
  # observeEvent(input$update_btn, {
  #   print("________________clicked on update button_______________________")
  #   vals$alpha <- input$alpha
  #   vals$z0 <- input$z0
  # })
  
  browse_table_rec <- reactive({
    
    username_rec() -> loggeduser
    
    # get_prsid() -> recent_system
    # recent_system<- NULL
    
    
    # if(length(recent_system) != 0){
    #   windvista_con() %>% 
    #     tbl("processed_systems_unreg") %>% 
    #     dplyr::filter(prsID %in% recent_system) %>% 
    #     collect() %>% 
    #     drop_na(txtKey) -> windvista_dat
    #   
    #   windvista_dat %>% 
    #     #dplyr::select(user, title, timestamp, txtKey, comb_shear, prsID, Target_height, shear_rds) %>% 
    #     mutate(rdskey = paste(user,prsID,"shear","result","shear_ts_analysis.rds",sep='/')) %>% 
    #     mutate(Source = "Windvista") %>% 
    #     mutate(timestamp = timestamp %>% as.numeric() %>%  lubridate::as_datetime()) %>% 
    #     mutate(status = "Completed") %>% 
    #     mutate(file = title,
    #            dt = timestamp,
    #            configkey = comb_shear,
    #            txtkey = txtKey) -> finaldata
    # } else {
    #   print("No recent system ===")
    
    # } 
    get_prsid()->get_prsid
    windvista_con() -> con
    
    con %>%
      tbl("systems") %>%
      filter(id==get_prsid) %>%
      collect()->winddata_2
    winddata_2 %>%
      pull(file_metadata)
    con %>%
      tbl("shear_analysis") %>%
      filter(system_id==get_prsid) %>%
      collect()->windvista_dat
    # dplyr::filter(prsID %in% recent_system) %>%
    # collect() %>% -> windvista_dat

   con %>%
      tbl("systems") %>%
      filter(id == get_prsid) %>%
      collect()-> df
   con %>%
     dbDisconnect()
   
    return (df)
   
  })
  get_prsid <- reactive({
   username_rec() -> loggeduser
   windvista_con()->con
   print("The connection has been made")
   glue::glue("select * from users u where u.email like '%{loggeduser}%'")->que
   dbGetQuery(con, que)->result3
   result3 %>%
     collect()->result3
   result3$id->id

   print("The First connection has been made")

   glue::glue("select * from recent_systems rs where rs.requested_by = {id};")->que
   dbGetQuery(con, que)->result4
   result4 %>%
     collect()->result4
   result4$shear->shear
   print(" The second connection has been made")

   glue::glue("select * from systems s where s.id = {shear};")->que
   dbGetQuery(con, que)->result5
   print(" The third connection is also made")
   result5 %>%
     collect()->result5
   con %>% dbDisconnect()
   return (result5$id)
   # return(1974)
  })
  
  
  system_text_url <- reactive({
    print("system_text_url")
    
    browse_table_rec() %>% 
      collect()-> selected_row
    selected_row 
    
  })
  
  CheckboxGroupInput.windsensor <- reactive({
    system_text_url()
    print("CheckboxGroupInput.windsensor executed")
    get_prsid()->get_prsid
    username_rec() -> loggeduser
    windvista_con() -> con
    con %>%
      tbl("systems") %>%
      filter(id == get_prsid) %>%
      collect()-> df
    
    con %>%
      dbDisconnect()
    # system_text_url()$configkey
    #paste0(session$token,"/raw_txt/ws_config.rds") -> rds_from_db

    library(jsonlite)

    selected_combinations <- df$selected_combinations %>% fromJSON(flatten = TRUE)
    # Convert to long format tibble
    selected_combinations_df <- selected_combinations %>%
      purrr::imap_dfr(~tibble(combination = .y, height = names(.x), selected = unlist(.x)))


    # Construct the dynamic file path using session$token
    #rds_from_db <- file.path(session$token, "raw_txt", "ws_config.rds")

    # Ensure the directory exists
    #dir.create(dirname(rds_from_db), recursive = TRUE, showWarnings = FALSE)

    # Save the dataframe
    #saveRDS(selected_combinations_df, file = rds_from_db)

    #readRDS(rds_from_db) -> selected_combinations_df_loaded



    # if(tools::file_ext(system_text_url()$configkey) == "rds"){
    #   aws.s3::save_object(
    #     object = system_text_url()$configkey,
    #     file = rds_from_db,
    #     bucket = Sys.getenv("AWS_S3_BUCKET"),
    #     key = Sys.getenv("AWS_ACCESS_KEY_ID"),
    #     secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
    #     region = Sys.getenv("AWS_DEFAULT_REGION"))
    #
    #   rds_from_db %>%
    #     read_rds() -> rds_from_db_1
    # } else {
    #   aws.s3::save_object(
    #     object = system_text_url()$configkey,
    #     file = paste0(session$token,"/raw_txt/ws_config.json"),
    #     bucket = Sys.getenv("AWS_S3_BUCKET"),
    #     key = Sys.getenv("AWS_ACCESS_KEY_ID"),
    #     secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
    #     region = Sys.getenv("AWS_DEFAULT_REGION"))
    #
    #   paste0(session$token,"/raw_txt/ws_config.json") %>%
    #     jsonlite::fromJSON() -> rds_from_db_1
    # }
    selected_combinations_df %>%
      filter(selected == TRUE) %>%
      group_by(combination) %>%
      summarise(hts = glue::glue_collapse(height, sep = "_")) %>%
      ungroup() %>%
      pull(hts) %>%
      as.character() -> combs

    combs %>% unique()

  })
  # 
  observe({
    choices <- CheckboxGroupInput.windsensor()
    # updateSelectInput(session, "combination_select", choices = choices)
    updateSelectizeInput(session, "combination_select", choices = choices, options = list(render = I("{
                           option: function(item) {
                             return '<div title=\"' + item.value + '\">' + item.value + '</div>';
                           }
                         }")))
    main_rds()
    load_txt_file()
  })

  new_data_rec <- reactive({
    browse_table_rec() %>%
      collect()->browse_table_rec
    browse_table_rec
  })
  # 
  username_rec <- reactive({

    print("username_rec")
    # if(!is.null(session$userData$auth0_info$name)){
    # 
    #   req(session$userData$auth0_info$name) -> email_name
    #   return(email_name)
    # }else{
    # 
    #   "muzaffar@sirpi.io" -> email_name
    # #   return(email_name)
    # 
    # }

    req(session$userData$auth0_info$name) -> email_name
    return(email_name)


    # "abhijith@sirpi.io" -> email_name
    # return(email_name)

  })
  
   
  # observe({
  #   new_data_rec()
  #   new_data_rec()$target_height %>%
  #     str_remove_all("[{}]") %>%          # Remove curly braces
  #     str_split(",") %>%                  # Split by comma
  #     unlist() %>%
  #     parse_number() -> th                  # Convert to numeric-> th
  #   updateSelectInput(session, "select_height", selected = th)
  # })
  # 
  # 
  # load_txt_file <- reactive({
  #   paste0(session$token,"/raw_txt/loaded.txt") -> txt_from_db
  #   get_prsid()->get_prsid
  #   windvista_con() %>%
  #     tbl(in_schema("wv_v2_dev", "systems")) %>%
  #     filter(id == get_prsid) -> df
  #   
  #   df %>%
  #     pull(file_metadata) %>%
  #     fromJSON(flatten = TRUE) %>%
  #     as.data.frame() -> text_path_db
  #   
  #   text_path_db %>% 
  #     pull(path)->path_raw
  #   
  #   aws.s3::save_object(
  #     object = path_raw, 
  #     file = txt_from_db,
  #     bucket = Sys.getenv("AWS_S3_BUCKET"),
  #     key = Sys.getenv("AWCCESS_KEY_ID"),
  #     secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
  #     region = Sys.getenv("AWS_DEFAULT_REGION"))
  #   txt_from_db
  # })
  # 
  winddata_mean0 <- reactive({

    print("winddata_mean0 executed")

    load_txt_file() %>%
      raw_txt_read_clean() %>%
      drop_na(date_time) %>%
      raw_with_mean() %>%
      dplyr::select(c(date_time,all_of(contains(c("WS","ws","WD","wd"))))) %>%
      add_col_for_direction() -> df

    df %>%
      colnames() -> winddata_colnames

    df %>%
      select(date_time) %>% mutate(time_window = row_number()) -> df1

    df %>%
      select(-date_time) %>%
      mutate_if(is.character,as.numeric) %>%
      mutate_all(~ifelse(is.nan(.), NA, .)) %>%
      mutate(time_window = row_number()) -> df2
    df1 %>%
      left_join(df2) %>%
      select(-time_window) -> df

    df %>%
      pivot_longer(-1) %>%
      group_by(name) %>%
      summarise(total = n(),
                total_na = length(which(!is.na(value))), .groups = 'drop') %>%
      ungroup() %>%
      mutate(drr = ((total_na / total * 100) %>% round(2))) %>%
      pull(name) %>% unique() -> clean_column_names

    all_na <- function(x) any(!is.na(x))
    df %>%
      dplyr::select(date_time, clean_column_names) %>%
      select_if(all_na)->df2
    df2
  })


  system_details_table1  <- reactive({
    
    browse_table_rec() -> system_data
    
    paste0(session$token,"/measure.feather") -> measure_path
    
    # save_object(file =measure_path,object = system_data$measure_feather,bucket = Sys.getenv("AWS_S3_BUCKET"),
    #             key = Sys.getenv("AWS_ACCESS_KEY_ID"),
    #             secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
    #             region = Sys.getenv("AWS_DEFAULT_REGION"))
    # 
    # read_feather(measure_path) %>%
    #   as_tibble()->measure_feather
    # measure_feather$DCR->dcr
    # measure_feather$DRR->drr
    # measure_feather$Mean->mean_value
    # measure_feather$MoMM->momm_value
    # 
    # as.POSIXct((system_data$timestamp) %>% as.numeric()/1000,origin="1970-01-01") %>% 
    #   as_date() %>% 
    #   as.character()->upload_date
    get_prsid()->get_prsid
    windvista_con() -> con
    con %>%
      tbl("systems") %>% 
      filter(id==get_prsid) %>% 
      collect()->df
    con %>%
      dbDisconnect()

    df %>% 
      pull(measurement_details)->df_measure
    
    library(jsonlite)
    library(tibble)
    
    # Assuming df is your input
    df_parsed <- fromJSON(df_measure)
    df_tibble <- as_tibble(df_parsed)
    
    # "Directional Consistency Ratio" -> dcr
    # measure_feather$DCR->dcr
    # df_tibble$DCR-> dcr
    # df_tibble$DRR->drr
    # df_tibble$Mean->mean_value
    # df_tibble$MoMM->momm_value
    dcr <- paste0(df_tibble$DCR, " %")
    drr <- paste0(df_tibble$DRR, " %")
    mean_value <- paste0(df_tibble$Mean, " m/s")
    momm_value <- paste0(df_tibble$MoMM, " m/s")
    df %>% 
      pull(created_at)->upload_date
    upload_date <- as.character(as.Date(upload_date))
    
    # as.POSIXct((upload_date) %>% as.numeric()/1000,origin="1970-01-01") %>% 
    #   as_date() %>% 
    #   as.character()->upload_date
    
    winddata_mean0() %>%
      pull("date_time") %>%
      unique() %>%
      min() %>%
      as_date() %>%
      as.character()-> start_date
    
    winddata_mean0() %>%
      pull("date_time") %>%
      unique() %>%
      max() %>%
      as_date() %>%
      as.character() -> end_date
    
    df %>% 
      pull(title)->system_name
    
    # system_data %>% 
    #   pull(user)-> owner_name
    
    # windvista_con() %>%
    #   tbl(in_schema("wv_v2_dev", "users")) %>% 
    #   filter(id==get_prsid)->df_users
    analysis_id <- as.integer(system_data$analysis_id)
    
    windvista_con()->con
    glue::glue("select * from users where id = (select user_id from analysis where id = {analysis_id} );")->que
    
    dbGetQuery(con, que)->df_users
    con %>% 
      dbExecute(que)
    
    con %>%
      dbDisconnect()
    
    df_users$email->owner_name
    df_users %>% 
      pull(email)->owner_name
    
    df %>%
      pull(type)->devicename
    devicename <- as.character(unclass(devicename))
    
    df %>% 
      pull(primary_wd) %>% sensor_rename() %>% str_replace_all("\u00b0","deg")->primary_wd
    
    df %>% 
      pull(primary_ws)%>% sensor_rename()->primary_ws
    
    # windvista_con() %>%
    #   tbl('analysis') %>% 
    #   collect() %>%
    #   filter(anlysID ==system_data$anlysID) ->system_analysis
    
    df %>% 
      pull(analysis_id)->system_analysis
    
    # system_analysis %>% pull(published) %>% toupper() %>%  str_replace_all("UNPUBLISHED","Unpublished") %>% 
    #   str_replace_all("PUBLISHED","Published") -> published_status
    
    published() %>% 
      str_replace_all("FALSE","Unpublished") %>% 
      str_replace_all("TRUE","Published")->published_status
    
    
    
    # windvista_con() %>%
    #   tbl('windvista_project') %>% 
    #   collect() %>% 
    #   filter(projectID == system_analysis$projectID) %>% 
    #   pull(title)->project_name
    
   
    
    # system_analysis %>% 
    #   pull(title)->analysis_name
    
    windvista_con() -> con
    con %>%
      tbl("analysis") %>%
      filter(id == !!analysis_id) %>% 
    collect()->df_analysis
    df_analysis %>% 
      pull(title)->analysis_name
    df_projects <- con %>%
      tbl("projects") %>% 
      filter(id == !!df_analysis$project_id) %>%
      collect()
    
    df_projects %>% 
      pull(title)->project_name
    
    con %>%
      tbl("systems") %>%
      filter(id==get_prsid) %>%
      collect()->df_alias
    
    aliass_name <- ifelse(is.na(df_alias$report_alias), df_alias$title, df_alias$report_alias)
    
    `Project Details` <- c("System Name","Alias Name","Analysis Name","Project Name","Owner","Primary WS","Primary WD","DCR","DRR","Mean","MoMM","Published Status","Start Date","End Date","Upload Date")
    `Client Details` <- c( system_name,aliass_name,analysis_name,project_name,owner_name,primary_ws,primary_wd,dcr,drr,mean_value,momm_value,published_status,start_date,end_date,upload_date)
    
    tibble(`Project Details`,`Client Details`)-> project_details
    print("done with system_details_table1")
    
    return(project_details)
    
    con %>%
      dbDisconnect()
    
    
  })
  
  published <- reactive({
    con <- windvista_con()
    # one row per analysis
    
    
    
    result <- dbGetQuery(con, paste0("SELECT * FROM systems WHERE id = ", get_prsid(), ";"))
    result %>% as.tibble()->con2
    con2 %>% 
      filter(id==get_prsid()) %>% 
      collect() ->systempage
    systempage$analysis_id -> analysis_id
    
    published <- DBI::dbGetQuery(
      con,
      glue::glue("SELECT published 
                FROM analysis 
                WHERE id = {analysis_id}")
    )$published[1]
    
    dbDisconnect(con)
    
    published
  })
  
  
  shared <- reactive({
    windvista_con()->con
    result <- dbGetQuery(con, paste0("SELECT * FROM systems WHERE id = ", get_prsid(), ";"))
    result %>% as.tibble()->con2
    con2 %>% 
      filter(id==get_prsid()) ->systempage
    systempage$analysis_id -> analysis_id
    username_rec() -> user_logged
    glue::glue("select * from users where id = (select user_id from analysis where id = {analysis_id} );")->que
    dbGetQuery(con, que)->result1
    con %>% 
      dbExecute(que)
    
    result1$email ->owner_name
    
    
    if(owner_name == user_logged){
      status <- "owner"
    }else{
      status <- "shared"
    }
    
    con %>% 
      dbDisconnect()
    
    status
  })
  
  observe({
    shared() -> share
    
    if(share == "owner") {
      shinyjs::enable("but2")
    } else {
      shinyjs::disable("but2")
    }
  }, priority = -1)
  
  output$System_name <- renderUI({
    
    browse_table_rec() %>% 
      collect()-> system_data
    if(is.na(system_data$report_alias)){
      system_data %>% 
        pull(title)->system_name
    }else{
      system_data %>% 
        pull(report_alias)->system_name
    }
    
    span(system_name)
  })
  # #
  system_name_constant  <- reactive({

    browse_table_rec() -> system_data

    ifelse(is.na(system_data$report_alias), system_data$title, system_data$report_alias)->system_name

  })

  system_summary_data_excel <- reactive({
    browse_table_rec() -> system_data
    system_data %>% 
      pull(title)->system_name
    
    system_data %>% 
      pull(primary_ws)->primary_ws
    
    system_data %>% 
      pull(primary_wd)->primary_wd
    
    `Project Details` <- c("System Name","Primary WS","Primary WD")
    `Client Details` <- c( system_name,primary_ws,primary_wd)
    tibble(`Project Details`,`Client Details`)->excel_detail
    return(excel_detail)
  })
  # #
  # #
  # # observe({
  # #   browse_table_rec() %>% pull(type) -> system_data
  # #
  # #   updateCheckboxInput(session,"drop_na_check","Use only time steps containing data for all selected sensors  (except for timestamp method)",
  # #                       value = ifelse(system_data == "masts", TRUE, FALSE))
  # # })
  
  observe({
    browse_table_rec() %>% pull(type) %>% as.character() -> system_data
    
    updateCheckboxInput(session,"drop_na_check","Use only time steps containing data for all selected sensors  (except for timestamp method)",
                        value = ifelse(system_data == "MAST", TRUE, FALSE))
  })
  
  output$System_details_table1 <- renderDataTable({

    # Here - filtered_table() is a reactive with values from the "Big Table" after user selection
    tryCatch(
      {

        system_details_table1() -> system_details_ui
        
        sketch = htmltools::withTags(table(
          class = 'display',
          thead(
            tr(
              lapply(rep(c('System Details '), 1), th)
            )
          )))

        DT::datatable(
          system_details_ui,
          container = sketch,
          rownames = FALSE,
          # extensions=c('FixedColumns'),
          # class="compact cell-border",
          options = list( columnDefs = list(list(title = " ", targets = c(1)),
                                            list(width = "50%", targets = c(0)),
                                            list(className = 'dt-center', width = '100px',targets = "_all")),
                          dom='t',
                          ordering=FALSE,
                          info=FALSE, pageLength = 20,
                          # fixedColumns = list(leftColumns = 2),
                          # initComplete = JS(
                          #   "function(settings, json) {",
                          #   "$('td').css({'border': '1px solid black'});",
                          #   "$('th').css({'border': '0px solid black'});",
                          #   "$(this.api().table().header()).css({'background-color': '#554178','color':'#FFFF22'});",
                          #   "}"),
                          columnDefs = list(list(visible=FALSE, targets=c(0))),
                          scrollX = TRUE),
          selection = "none") %>%

          formatStyle(fontSize = "10pt", "Project Details",
                      `text-align` = 'center',
                      fontWeight = 'bold',
                      # fontFamily="Verdana",
                      # backgroundColor = "white"
          ) %>%
          formatStyle(fontSize = "10pt", "Client Details",
                      `text-align` = 'center',
                      # fontFamily="Verdana",
                      fontWeight = 'bold',
                      # backgroundColor = "white"
          )
      
      },
      error = function(e) {
        #error handling code
        cat("ERROR :",conditionMessage(e), "\n")
        DT::datatable(
          tibble("Kindly Load a project from Pre-Compiled Project Tab" = "No Data To Show"),
          options = list(
            dom='t',
            ordering=FALSE,
            pageLength = 20,
            autoWidth=FALSE,
            info=FALSE
          )
        )
        # tibble() +
        #   labs(title = "Please refresh again")
      })
  })
  main_rds <- reactive({
    print("in mainrds!!")
    # new_data_rec() -> newdata
    # newdata$user -> user
    # newdata$prsID -> prsID
    choices <- CheckboxGroupInput.windsensor()
    browse_table_rec()
    choices
    get_prsid()->get_prsid
    print(" The first connection has been made")
    windvista_con() -> con
    con %>%
      tbl("shear_analysis") %>%
      filter(system_id==get_prsid) %>%
      collect()->windvista_dat
    print(" The second  connection has been made")
    result <- dbGetQuery(
      con,
      glue_sql("SELECT * FROM systems WHERE id = {get_prsid}", .con = con)
    )
    result %>% as.tibble()->con2
    windvista_dat$system_id->system_id
    con2 %>%
      filter(id==system_id) %>%
      collect()->systempage
    systempage$analysis_id->analysis_id

    glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
    dbGetQuery(con, que)->result3
    result3 %>%
      collect()->result3

    result3$user_id->project_owner_id
    result3$organization_id->org_id
    print(" The last connection is made")
    ana <- glue::glue("select * from analysis where id = {analysis_id}")
    analysis_table <- dbGetQuery(con,ana)
    analysis_table %>%
      collect()->analysis_table
    analysis_table$user_id->analysis_owner_id
    analysis_table$project_id->project_id
    print(" It entered the for loop")
    con %>%
      dbDisconnect()
    # for (i in choices){
    #   paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id,"/shear/rds/without_na/",i,".zip") -> s3_path
    #   # s3_path <- paste0(user,"/",prsID,"/shear/rds/with_na/",i,".zip")
    #   if(object_exists(s3_path, bucket = Sys.getenv('AWS_S3_BUCKET'))){
    #     for(j in c("with_na", "without_na")){
    # 
    #       if(!dir.exists(paste0(session$token,"/",j))){
    #         dir.create(paste0(session$token,"/",j))
    #       }
    # 
    #       paste0(session$token,"/",j, "/",i) -> combdir
    #       if(!dir.exists(combdir)){
    #         dir.create(combdir)
    #       }
    #       s3_path <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id,"/shear/rds/",j,"/",i,".zip")
    #       local_path <- paste0(combdir,"/",i,".zip")
    #       save_object(s3_path,
    #                   file = local_path,
    #                   bucket = Sys.getenv('AWS_S3_BUCKET'))
    #       local_path %>%
    #         unzip(exdir = combdir)
    #     }
    #   }
    #   # else{
    #   #   s3_path <- paste0(user,"/",prsID,"/shear/rds/",i,".zip")
    #   #   paste0(session$token, "/",i) -> combdir
    #   #   if(!dir.exists(combdir)){
    #   #     dir.create(combdir)
    #   #   }
    #   #   local_path <- paste0(combdir,"/",i,".zip")
    #   #
    #   #   save_object(s3_path,
    #   #               file = local_path,
    #   #               bucket = "windvista-dev")
    #   #
    #   #   local_path %>%
    #   #     unzip(exdir = combdir)
    #   # }
    # }
    print("main rds end!!")
  })
  load_txt_file <- reactive({
    paste0(session$token,"/raw_txt/loaded.txt") -> txt_from_db
    get_prsid()->get_prsid
    windvista_con() -> con
    con %>%
      tbl("systems") %>%
      filter(id == get_prsid)%>% 
      collect()-> df
    con %>%
      dbDisconnect()
    
    df %>%
      pull(file_metadata) %>%
      fromJSON(flatten = TRUE) %>%
      as.data.frame() -> text_path_db

    text_path_db %>%
      pull(path)->path_raw

    aws.s3::save_object(
      object = as.character(path_raw),
      file = txt_from_db,
      bucket = Sys.getenv("AWS_S3_BUCKET"),
      key = Sys.getenv("AWS_ACCESS_KEY_ID"),
      secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
      region = Sys.getenv("AWS_DEFAULT_REGION"))
    txt_from_db
  })

  observe({
    if(input$combination_select != ""){

      main_rds()
      load_txt_file()
    }
  })
  heights_rec <- reactive({
    print("heights_rec")
    seq(0,400,by = 1)
  })

  new_heights <- reactive({
    req(input$select_height) %>% as.numeric()
  })

  bymonth_select_input <- reactive({
    print("bymonth_select_input")
    if(is.null(input$bymonth_select)){
      return()
    }else if("All" %in% input$bymonth_select == TRUE){
      print("exe")
      month_threshold_rec() %>% as.vector()
    }else{
      input$bymonth_select
    }
  })
  bymonth_predicted_transposed_filtered <- reactive({
    print("bymonth_predicted_transposed_filtered")
    bymonth_predicted_transposed() %>%
      left_join(ws_bymonth() %>%
                  dplyr::select(month,time_window_id) %>%
                  unique(),
                by = "time_window_id") %>%
      mutate(law = law %>%
               factor() %>%
               fct_recode("Power Law" = "predicted_wind_speeds_pl",
                          "Log Law" = "predicted_wind_speeds_ll")) %>%
      filter(month %in% req(bymonth_select_input()))
  })

  bymonth_predicted_transposed_filtered_ml <- reactive({
    print("bymonth_predicted_transposed_filtered_ml")
    bymonth_predicted_transposed_ml() %>%
      left_join(ws_bymonth() %>%
                  select(month,time_window_id) %>%
                  unique(),
                by = "time_window_id") %>%
      filter(month  %in% req(bymonth_select_input()))
  })
  ridge_plot_all_month <- reactive({
    print("+++++++++++++++++came to ridge plot++++++++++++++++")
    
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
    input_alpha_ridge_df <- read_parquet(file_path)
    input_alpha_ridge_df$value -> input_alpha_ridge
    
    file_path <- file.path(dir_path, "ts_master.parquet")
    ts_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "month_threshold_rec_df.parquet")
    month_threshold_rec_df <- read_parquet(file_path)
    month_threshold_rec_df$month->month_threshold_rec
    
    input.alpha <- input_alpha_ridge
    
    print("ridge_plot_all_month")
    ts_master -> ts_master_data
    month_threshold_ridge <-month_threshold_rec
    system_name <- system_name_constant()

    ts_master_data %>%
      create_ridge_plot_all_month(month_threshold_ridge,input.alpha,system_name,"All Month Ridge Plot")
  })
  bydirection_select_input <- reactive({
    print("bydirection_select_input")
    if(is.null(input$bydirection_select)){
      return()
    }else if("All" %in% input$bydirection_select == TRUE){
      print("exe")
      direction_threshold_rec() %>% as.vector()
    }else{
      input$bydirection_select
    }
  })
  bymonth_select_ridge_input <- reactive({
    print("bymonth_select_ridge_input")
    if(is.null(input$bymonth_select_ridge)){
      return()
    }else if("All" %in% input$bymonth_select_ridge == TRUE){
      print("exe")
      month_threshold_rec() %>% as.vector()
    }else{
      input$bymonth_select_ridge
    }
  })
  bydirection_select_freq_input <- reactive({
    print("bydirection_select_freq_input")
    if(is.null(input$bydirection_select1)){
      return()
    }else if(input$bydirection_select1 == "All"){
      print("exe")
      direction_threshold_rec() %>% as.vector()
    }else{
      input$bydirection_select1
    }
  })
  bydirection_master_filtered <- reactive({
    print("bydirection_master_filtered")
    bydirection_master() %>%
      filter(direction %in% c(direction_threshold_rec() %>% as.character())) %>%
      select(direction,bydirection_alpha_pl_capped,
             bydirection_z0_ll_capped) %>%
      mutate_if(is.numeric,round,3) %>%
      filter(bydirection_alpha_pl_capped<0) %>% as.data.frame()
  })
  byhour_select_input <- reactive({
    print("byhour_select_input")
    if(is.null(input$byhour_select)){
      return()
    }else if("All" %in% input$byhour_select == TRUE){
      print("exe")
      hour_threshold_rec() %>% as.vector()
    }else{
      input$byhour_select
    }
  })
  byhour_select_freq_input <- reactive({
    print("byhour_select_freq_input")
    if(is.null(input$byhour_select_freq)){
      return()
    }else if("All" %in% input$byhour_select_freq == TRUE){
      print("exe")
      hour_threshold_rec() %>% as.vector()
    }else{
      input$byhour_select_freq
    }
  })
  # #
  ridge_plot_selected_byhour2 <- reactive({
    print("ridge_plot_selected_byhour2")
    system_name <- system_name_constant()
    vals$alpha %>% as.numeric() -> input.alpha
    ts_master() %>%
      create_grid_plot_selected_byhour_max_ht(input$bin_frequency_byhour,
                                              input.alpha,
                                              byhour_select_freq_input(),
                                              max_height_sensor_name_optimal_table_rec(),system_name,"")
  })
  # #
  # #
  observeEvent({
    input$bin_frequency_byhour
    input$byhour_select_freq},{
      # if(isolate(click_event$x) != 0 & length(isolate(windsensor_input()))> 1){
      print("++++++++++++dir path done+++++++++++")
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
      print("+++++++++++ts_master loading+++++")
      file_path <- file.path(dir_path, "ts_master.parquet")
      ts_master <- read_parquet(file_path)
      print("++++ts_master loaded++++++")
      file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
      max_height_sensor_name_optimal_table_rec_df <- read_parquet(file_path)
      max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_df$value
     
      file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
      input_alpha_ridge_df <- read_parquet(file_path)
      alpha <- input_alpha_ridge_df$value
      
      print("+++++++sensor done++++++")
      ts_master %>%
        create_grid_plot_selected_byhour_max_ht(input$bin_frequency_byhour,
                                                alpha,
                                                byhour_select_freq_input(),
                                                max_height_sensor_name_optimal_table_rec,client_mast_name_rec(),"") -> grid_plot_selected_bybour_max_ht

      if(length(byhour_select_freq_input()) == 24){
        plot_ht <- 1600
      }
      if(0 < length(byhour_select_freq_input()) && length(byhour_select_freq_input()) <= 6){
        plot_ht <- plot_ht <- 600
      }
      if(6 < length(byhour_select_freq_input()) && length(byhour_select_freq_input()) <= 12){
        plot_ht <- plot_ht <- 700
      }
      if(12 < length(byhour_select_freq_input()) && length(byhour_select_freq_input()) <= 18){
        plot_ht <- plot_ht <- 1000
      }
      if(18 < length(byhour_select_freq_input()) && length(byhour_select_freq_input()) < 24){
        plot_ht <- plot_ht <- 1300
      }



      output$ridge_byhour3 <- renderPlot({

        tryCatch(
          {
            if(!is.null(input$byhour_select_freq)){
              grid_plot_selected_bybour_max_ht
            }else{
              ggplot() +
                labs(title = "Please select Hour")
            }

          },
          error = function(e) {
            ggplot()
          }
        )

      },height =  plot_ht)
      # }
    })

  byhour_master_filtered <- reactive({
    print("byhour_master_filtered")
    byhour_master() %>%
      filter(hour %in% c(hour_threshold_rec() %>% as.character())) %>%
      select(hour,byhour_alpha_pl_capped,
             byhour_z0_ll_capped) %>%
      mutate_if(is.numeric,round,3) %>%
      filter(byhour_alpha_pl_capped<0) %>% as.data.frame()
  })
  hts_for_computation_reactive <- reactive({

    # input$combination_select -> ht_combinations
    if(!is_download$yes){
      req(input$combination_select) -> ht_combinations
    }else{
      is_download$comb -> ht_combinations
    }
    ht_combinations %>%
      # hts_for_computation_reactive() %>%
      str_split(pattern = "_") %>%
      unlist()

  })
  optimal_heights_rec <- reactive({

    print("optimal_heights_rec")
    tibble(input_heights = new_heights(),
           nearest_sensor_heights = new_heights() %>%
             map_dbl(get_nearest_height_val,
                     req(windsensor_input()) %>%
                       parse_number()),
           nearest_override_sensor_heights = new_heights() %>%
             map_dbl(get_nearest_height_val,
                     req(hts_for_computation_reactive()) %>% as.numeric())) -> df

    data_from_cron()$winddata_mean0 %>%
      dplyr::select(starts_with("ws")) %>%
      colnames() %>%
      get_ws_for_all_ht() %>%
      enframe() %>%
      rename(nearest_override_sensor_heights_colname = value) %>%
      mutate(nearest_sensor_heights = nearest_override_sensor_heights_colname %>% parse_number()) %>%
      group_by(nearest_sensor_heights) %>%
      mutate(count = n()) %>%
      mutate(l1 = (count == 1)) %>%
      mutate(l2 =  nearest_override_sensor_heights_colname %>% str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_l_|_syn_|_ne_|_sd_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_")) %>%
      filter(l1 == T | l2 == F) %>%
      ungroup() %>%
      mutate(l3 = nearest_override_sensor_heights_colname %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>%
      filter(l3 == F) %>%
      filter(nearest_sensor_heights %in% df$nearest_sensor_heights) %>%
      dplyr::select("nearest_sensor_heights","nearest_override_sensor_heights_colname") -> new_col_df

    left_join(df,new_col_df,by = "nearest_sensor_heights") ->ohr
  })

  get_extrapolation_data_rec <- reactive({
    CheckboxGroupInput.windsensor() -> all_combinations_list
    shinyalert("Fetching all Combination data for extrapolation",
               "Please wait...", type = "",
               closeOnEsc = FALSE, closeOnClickOutside = FALSE,
               imageUrl = "wind.gif",
               showConfirmButton = FALSE)
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    windvista_con() -> con
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }

    system_id <- get_prsid
    
    query <- glue::glue("
    SELECT constant_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
    
    result_constant <- dbGetQuery(con, query)
    
    query <- glue::glue("
    SELECT extrapolation_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
    
    result_extrapolation <- dbGetQuery(con, query)
    
    query <- glue::glue("
    SELECT timestamp_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
    
    result_timestamp <- dbGetQuery(con, query)
    
    con %>%
      dbDisconnect()

    s3_path_db_const <- result_constant$constant_tab
    s3_path_db_extrapolation <- result_extrapolation$extrapolation_tab
    s3_path_db_timestamp <- result_timestamp$timestamp_tab
    
    for(combs in all_combinations_list){
      dir_path <- file.path("session", receiver_email, get_prsid, "constant_tab",na_type, combs)
      if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)

      s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
      if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")

      # S3 object path — built to match what you showed is saved on S3
      s3_path_usr  <- paste0(s3_path_db_const,na_type,"/",combs)

      # Define S3 object path (customize as needed)
      s3_object <- file.path(s3_path_usr,
                             paste0("constant_tab_",combs, ".zip"))

      # Local path where the ZIP will be saved (inside dir_path)
      local_zip_path <- file.path(dir_path, basename(s3_object))

      # Download + unzip with error handling
      tryCatch({
        # download ZIP from S3 to local_zip_path
        save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)

        # unzip into dir_path (will preserve internal ZIP folders)
        unzip(zipfile = local_zip_path, exdir = dir_path)

        # list extracted files
        extracted <- list.files(dir_path, recursive = TRUE)

      }, error = function(e) {
        message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
      })

      dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,combs)
      if (!dir.exists(dir_path_extrapolation)) dir.create(dir_path_extrapolation, recursive = TRUE)

      s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
      if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")

      # S3 object path — built to match what you showed is saved on S3
      s3_path_usr  <- paste0(s3_path_db_extrapolation,na_type,"/",combs)


      # Define S3 object path (customize as needed)
      s3_object <- file.path(s3_path_usr,
                             paste0("extrapolation_tab_",combs,".zip"))

      local_zip_path <- file.path(dir_path_extrapolation, basename(s3_object))

      # Download + unzip with error handling
      tryCatch({
        # download ZIP from S3 to local_zip_path
        save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)

       # unzip into dir_path (will preserve internal ZIP folders)
        unzip(zipfile = local_zip_path, exdir = dir_path_extrapolation)

        # list extracted files
        # extracted <- list.files(dir_path, recursive = TRUE)

      }, error = function(e) {
        message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
      })
    }
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
    if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
    
    s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
    if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
    
    # S3 object path — built to match what you showed is saved on S3
    s3_path_usr  <- paste0(s3_path_db_extrapolation,na_type)
    
    
    # Define S3 object path (customize as needed)
    s3_object <- file.path(s3_path_usr,
                           paste0("extrapolation_tab_", na_type, ".zip"))
    
    # Local path where the ZIP will be saved (inside dir_path)
    local_zip_path <- file.path(dir_path, basename(s3_object))
    
    message("Will download from: s3://", s3_bucket, "/", s3_object)
    message("Will save locally to: ", local_zip_path)
    
    # Download + unzip with error handling
    tryCatch({
      # download ZIP from S3 to local_zip_path
      save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
      message("✅ Downloaded ZIP: ", local_zip_path)
      
      # unzip into dir_path (will preserve internal ZIP folders)
      unzip(zipfile = local_zip_path, exdir = dir_path)
      message("✅ Unzipped into: ", dir_path)
      
      # list extracted files
      extracted <- list.files(dir_path, recursive = TRUE)
      message("Files extracted (showing up to 200):")
      print(head(extracted, 200L))
      
      
      
    }, error = function(e) {
      message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
    })
    
    file_path <- file.path(dir_path, "get_extrapolation_data_ui.parquet")
    get_extrapolation_data_ui <- read_parquet(file_path)

    # get_extrapolation_data_ui(input$select_height, input$drop_na_check,
    #                           all_combinations_list,  req(vals$alpha) %>% as.numeric(),
    #                           req(vals$z0) %>% as.numeric(), session$token) -> ext_data
    # shinyalert::closeAlert()

  })

  output$summ_tab1 <- renderDataTable({
    req(CheckboxGroupInput.windsensor()) -> combs
    
    # tibble(`Step 1: Select/Deselect entire combination.` = combs)-> tab_data 
    tibble(
      Checkbox = "", 
      `Step 1: Select/Deselect entire combination.` = combs
    ) -> tab_data
    
    get_prsid()->get_prsid
    windvista_con() -> con
    
    # browse_table_rec() -> system_data
    
    # s3_path_usr  <- paste0(system_data$user,"/", get_prsid(), "/shear/selected_data_by_user.rds")
    
    con %>%
      tbl("shear_analysis") %>%
      filter(system_id==get_prsid) %>%
      collect()->windvista_dat
    result <- dbGetQuery(
      con,
      glue_sql("SELECT * FROM systems WHERE id = {get_prsid}", .con = con)
    )
    result %>% as.tibble()->con2
    windvista_dat$system_id->system_id 
    con2 %>%
      filter(id==system_id) %>%
      collect()->systempage
    systempage$analysis_id->analysis_id
    
    glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
    dbGetQuery(con, que)->result3
    
    result3$user_id->project_owner_id
    result3$organization_id->org_id
    ana <- glue::glue("select * from analysis where id = {analysis_id}")
    analysis_table <- dbGetQuery(con,ana)
    analysis_table %>%
      collect()->analysis_table
    analysis_table$user_id->analysis_owner_id
    analysis_table$project_id->project_id
    
    
    s3_path_usr  <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id, "/shear/selected_data_by_user.rds")
    
    object_exists(object = s3_path_usr,
                  bucket = Sys.getenv("AWS_S3_BUCKET"),
                  key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                  secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                  region = Sys.getenv("AWS_DEFAULT_REGION")) -> rds_present_s3
    
    
    
    windvista_dat$shear_retentions->file_present
    
    con %>%
      dbDisconnect()
    if (!is.na(file_present)) {
      
      aws.s3::s3readRDS(object = s3_path_usr,
                        bucket = Sys.getenv("AWS_S3_BUCKET"),
                        key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                        secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                        region = Sys.getenv("AWS_DEFAULT_REGION")) -> selection_made_by_user
      selection_made_by_user$table1 -> selection_to_be_made
    }else{
      selection_to_be_made <- c(0:nrow(tab_data))
    }
    
    DT::datatable(
      tab_data,
      extensions = 'Select',
      colnames = rep("", ncol(tab_data)),
      rownames = FALSE,
      selection = list(
        mode = 'multiple',
        selected = selection_to_be_made,
        target = 'row'
      ),
      options = list(
        dom = 't',
        pageLength = 7,
        ordering = FALSE,
        columnDefs = list(
          list(
            orderable = FALSE,
            className = 'select-checkbox',
            targets = 0,
            defaultContent = ""
          )
        )
      )
    ) %>%
      formatStyle(names(tab_data) ,
                  fontSize = "10pt",
                  fontWeight = 'normal',
                  backgroundColor = "#eaeaea",
                  lineHeight='226%')
    
  }, server = FALSE)
  output$summ_tab2 <- renderDataTable({
    get_prsid()->get_prsid
    
    # tibble(`Step 2: Select/Deselect entire Law.` = c('Log', 'Power')) -> tab2_data
    tibble(
      Checkbox = "", 
      `Step 2: Select/Deselect entire Law.` = c('Log', 'Power')
    ) -> tab2_data
    
    # paste0(project_owner_id,"/",org_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id,"/shear/rds/without_na/",i,".zip") -> s3_path
    
    # browse_table_rec() -> system_data
    windvista_con() -> con
    con %>%
      tbl("shear_analysis") %>%
      filter(system_id==get_prsid) %>%
      collect()->windvista_dat
    result <- dbGetQuery(
      con,
      glue_sql("SELECT * FROM systems WHERE id = {get_prsid}", .con = con)
    )
    result %>% as.tibble()->con2
    windvista_dat$system_id->system_id
    con2 %>%
      filter(id==system_id) %>%
      collect()->systempage
    systempage$analysis_id->analysis_id
    
    glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
    dbGetQuery(con, que)->result3
    
    result3$user_id->project_owner_id
    result3$organization_id->org_id
    ana <- glue::glue("select * from analysis where id = {analysis_id}")
    analysis_table <- dbGetQuery(con,ana)
    analysis_table %>%
      collect()->analysis_table
    analysis_table$user_id->analysis_owner_id
    analysis_table$project_id->project_id
    
    
    s3_path_usr  <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id, "/shear/selected_data_by_user.rds")
    
    
    object_exists(object = s3_path_usr,
                  bucket = Sys.getenv("AWS_S3_BUCKET"),
                  key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                  secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                  region = Sys.getenv("AWS_DEFAULT_REGION")) -> rds_present_s3
    
    
    windvista_dat$shear_retentions->file_present
    con %>%
      dbDisconnect()
    
    if (!is.na(file_present)) {
      
      aws.s3::s3readRDS(object = s3_path_usr,
                        bucket = Sys.getenv("AWS_S3_BUCKET"),
                        key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                        secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                        region = Sys.getenv("AWS_DEFAULT_REGION")) -> selection_made_by_user
      selection_made_by_user$table2 -> selection_to_be_made
    }else{
      selection_to_be_made<-c(0:nrow(tab2_data))
    }
    
    DT::datatable(
      tab2_data,
      extensions = 'Select',
      colnames = rep("", ncol(tab2_data)),
      rownames = FALSE,
      selection = list(
        mode = 'multiple',
        selected = selection_to_be_made,
        target = 'row'
      ),
      options = list(
        dom = 't',
        pageLength = 5,
        ordering = FALSE,
        columnDefs = list(
          list(
            orderable = FALSE,
            className = 'select-checkbox',
            targets = 0,
            defaultContent = ""
          )
        )
      )
    ) %>%
      formatStyle(names(tab2_data) ,
                  fontSize = "10pt",
                  fontWeight = 'normal',
                  backgroundColor = "#eaeaea",
                  lineHeight='226%')
    
  }, server = FALSE)
  
  observeEvent({input$sidebar
    input$drop_na_check
  }, {
    if (input$sidebar == "extrapolation_and_outputs") {
      # Your code to execute when the tab is opened
      CheckboxGroupInput.windsensor() -> all_combinations_list
      print("++++++++++++++++++++++++++++++++++++++++ clicked on extrapolation +++++++++++++++++++++++++++++++++++++++++++++++++++++")
      
      
      con <- windvista_con()
      get_prsid() -> get_prsid
      
      con %>%
        tbl("shear_analysis") %>%
        filter(system_id == get_prsid) %>%
        select(shear_report_cron_status) %>%
        collect() %>% 
        as.character() -> shear_report_cron_status
      dbDisconnect(con)  
      
      
      if (shear_report_cron_status %in% c("CRON_TAKEN", "REQUEST_MADE")) {
        shinyjs::disable("but2")
        updateActionButton(session, "but2", label = "Generating Plots & Tables")
      }
      
      username_rec()->receiver_email
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
      
      get_extrapolation_data_rec() -> all_method_df

      output$allmethod <- renderDataTable({

        tryCatch({
          showNotification("Loading..", type = "error", duration = 10)
      
          username_rec()->receiver_email
          get_prsid()->get_prsid
          
          if(input$drop_na_check == T){
            na_type <- "without"
          }else{
            na_type <- "with"
          }

          dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
          
          file_path <- file.path(dir_path, "new_heights_str.parquet")
          new_heights <- read_parquet(file_path)
          input_select_height <- new_heights$new_heights_str
          
          
          
          input$summ_tab1_rows_selected -> tab1_sel

          input$summ_tab2_rows_selected -> tab2_sel
         

          all_method_df %>%
            mutate(Law = str_to_title(Law)) %>%
            dplyr::select(c("Law", "Method", "Combination")) %>% unique() -> methoddata

          all_method_df %>%
            filter(`Height [M]` %in% input_select_height) %>%
            dplyr::select(-c(`Windspeed [m/s]`)) %>%
            pivot_wider(names_from = `Height [M]`, values_from = `MoMM [m/s]`) %>%
            dplyr::select(-c("Law", "Method", "Combination")) %>%
            rename_all(~paste0(.x, " m")) -> column_output_table

          tot_rows <- nrow(methoddata)
          req(CheckboxGroupInput.windsensor()) -> combs
          combs ->> combs_super
          tibble(Combination = combs) %>%
            mutate(`Sr No.` = row_number()) %>%
            filter(!`Sr No.` %in% tab1_sel) %>%
            pull(Combination) -> combination_selected

          tibble(`Select Law` = c('Log', 'Power')) %>%
            mutate(roww = row_number()) %>%
            filter(!roww %in% tab2_sel) %>%
            pull(`Select Law`) -> law_selected

          methoddata %>%
            mutate(roww = row_number()) %>%
            filter(!Combination %in% combination_selected) %>%
            filter(!Law %in% law_selected) %>%
            pull(roww) -> selection_to_be_made

          if (first_load()) {
            print("=========================first load ================================")
            get_prsid()->get_prsid
            windvista_con() -> con
            con %>%
              tbl("shear_analysis") %>%
              filter(system_id==get_prsid) %>%
              collect()->windvista_dat
            windvista_dat$system_id->system_id
            result <- dbGetQuery(
              con,
              glue_sql("SELECT * FROM systems WHERE id = {system_id}", .con = con)
            )
            result %>% as.tibble()->con2
            
            con2 %>%
              filter(id==system_id) %>%
              collect()->systempage
            systempage$analysis_id->analysis_id

            glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
            dbGetQuery(con, que)->result3

            result3$user_id->project_owner_id
            result3$organization_id->org_id
            ana <- glue::glue("select * from analysis where id = {analysis_id}")
            analysis_table <- dbGetQuery(con,ana)
            analysis_table %>%
              collect()->analysis_table
            analysis_table$user_id->analysis_owner_id
            analysis_table$project_id->project_id


            s3_path_usr  <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id, "/shear/selected_data_by_user.rds")


            # browse_table_rec() -> system_data
            #
            # s3_path_usr  <- paste0(system_data$user,"/", get_prsid(), "/shear/V2/selected_data_by_user.rds")
            #
            object_exists(object = s3_path_usr,
                          bucket = Sys.getenv("AWS_S3_BUCKET"),
                          key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                          secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                          region = Sys.getenv("AWS_DEFAULT_REGION")) -> rds_present_s3

            
            windvista_dat$shear_retentions->file_present
            con %>%
              dbDisconnect()
            
            if (!is.na(file_present)) {

              aws.s3::s3readRDS(object = s3_path_usr,
                                bucket = Sys.getenv("AWS_S3_BUCKET"),
                                key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                                secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                                region = Sys.getenv("AWS_DEFAULT_REGION")) -> selection_made_by_user

              if(all(tab1_sel == selection_made_by_user$table1) & all(tab2_sel == selection_made_by_user$table2)){
                selection_made_by_user$table3 -> selection_to_be_made
              }else{
                print
                first_load(FALSE)
              }
            }
          }
          print("========================== 2========================")
          methoddata %>%
            bind_cols(column_output_table) -> extrapolation_table
          datatable(extrapolation_table %>%
                      rownames_to_column(var = "Sr No."),
                    rownames = FALSE,
                    escape = FALSE,
                    selection = list(mode = 'multiple',
                                     selected = selection_to_be_made,
                                     target="row"),
                    options = list(ordering=T, dom= "t",scrollX = TRUE,
                                   columnDefs = list(list(className = 'dt-center', targets = "_all")),
                                   pageLength = tot_rows
                    )) %>%
            formatStyle('Law',
                        fontSize = "10pt",
                        fontWeight = 'normal',
                        backgroundColor = "#eaeaea",
                        lineHeight="226%") %>%
            formatStyle('Sr No.',
                        fontSize = "10pt",
                        fontWeight = 'normal',
                        backgroundColor = "#eaeaea",
                        lineHeight='226%') %>%
            formatStyle('Method' ,
                        fontSize = "10pt",
                        fontWeight = 'normal',
                        backgroundColor = "#eaeaea",
                        lineHeight='226%') %>%
            formatStyle('Combination' ,
                        fontSize = "10pt",
                        fontWeight = 'normal',
                        backgroundColor = "#eaeaea",
                        lineHeight='226%') %>%
            formatStyle(
              names(column_output_table),
              background = styleColorBar(
                stylecolorlimit(column_output_table),
                '#3cbbb0',
                angle = -90
              ),
              fontSize = "10pt",
              fontWeight = 'normal',
              backgroundSize = '98% 88%',
              backgroundRepeat = 'no-repeat',
              backgroundPosition = 'center',
              lineHeight='226%'
            ) %>%
            formatRound(names(column_output_table),3)




        },error= function(e) {
          print("allmethod Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          output$allmethod = DT::renderDataTable({
            tibble()
          })
        })
      }, server = FALSE)



      output$finalwindspeeds <- renderDataTable({
        # finalwindspeed_extrapolation()
        info <- input$allmethod_rows_selected
        
        username_rec()->receiver_email
        get_prsid()->get_prsid
        
        if(input$drop_na_check == T){
          na_type <- "without"
        }else{
          na_type <- "with"
        }
        
        input$combination_select -> comb_selected
        dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
        
        file_path <- file.path(dir_path, "optimal_heights_rec.parquet")
        optimal_heights_rec <- read_parquet(file_path)


        if(!is.null(info)){
          optimal_heights_rec %>%
            rename(`Height [M]` = input_heights) %>%
            dplyr::select(c("Height [M]")) -> heights_extrapolation

          all_method_df %>%
            dplyr::select(c("Combination","Law","Method")) %>%
            unique() %>%
            slice(info) %>%
            mutate(var = paste0(Law,"-",Method,"-",Combination)) %>% pull(var) -> methods_selected

          all_method_df %>%
            mutate(var = paste0(Law,"-",Method,"-",Combination)) %>%
            filter(var %in% methods_selected) %>%
            group_by(`Height [M]`) %>%
            summarise(`Windspeed [m/s]` = `MoMM [m/s]` %>%
                        mean(na.rm = T)) %>%
            left_join(heights_extrapolation) %>%
            rename("Height [m]" = `Height [M]`) %>%
            mutate(`Windspeed [m/s]` =  format(round(`Windspeed [m/s]`, 3), nsmall = 3)) %>% drop_na() -> tab
          datatable(tab,
                    rownames = FALSE,
                    escape = FALSE,
                    options = list(ordering=T,paging = FALSE,searching = FALSE,dom = 't',
                                   columnDefs = list(list(className = 'dt-center', targets = "_all"))
                    ))
        }
      }, server = FALSE)

      output$finalplot_3 <- renderPlot({
        
        print("create_final_plot")
        shinyalert::closeAlert()
        username_rec()->receiver_email
        get_prsid()->get_prsid
        
        if(input$drop_na_check == T){
          na_type <- "without"
        }else{
          na_type <- "with"
        }
        
        input$combination_select -> comb_selected
        dir_path <- file.path("session", receiver_email, get_prsid, "constant_tab",na_type, comb_selected)
        dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type, comb_selected)
        
        file_path <- file.path(dir_path, "ws_constant.parquet")
        ws_constant <- read_parquet(file_path)
        
        file_path <- file.path(dir_path, "constant_predicted_transposed.parquet")
        constant_predicted_transposed <- read_parquet(file_path)
        
        file_path <- file.path(dir_path, "constant_predicted_transposed_ml.parquet")
        constant_predicted_transposed_ml <- read_parquet(file_path)
        
        file_path <- file.path(dir_path, "heights_rec.parquet")
        heights_rec <- read_parquet(file_path)
        heights <- heights_rec
        
        file_path <- file.path(dir_path, "new_heights.parquet")
        new_heights <- read_parquet(file_path)
        input.select_height <- new_heights$new_heights
        
        file_path <- file.path(dir_path, "value_box_alpha_z0.parquet")
        value_box_alpha_z0 <- read_parquet(file_path)
        
        file_path <- file.path(dir_path_extrapolation,"optimal_heights_rec.parquet")
        optimal_heights_rec <- read_parquet(file_path)
        
        file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
        data_from_cron_winddata_mean0 <- read_parquet(file_path)
        
        file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
        windsensor_input_var_df <- read_parquet(file_path)
        
        
        system_name <- system_name_constant()
        input$combination_select -> comb_selected

        as.numeric(strsplit(comb_selected, "_")[[1]]) -> input.hts_for_computation
        "Constant plot" -> subtitle_name

        ws_constant<-ws_constant %>% mutate(sensors="Existing sensors")


        max(input.hts_for_computation,input.select_height, na.rm = TRUE) %>% sum(10) -> set_limits


        constant_predicted_transposed_ml %>%
          pivot_wider(names_from = "law", values_from = "ws") %>%
          clean_names() -> df1
        df1 %>%
          pivot_longer(-1) %>%
          filter(height<= set_limits) %>%
          pull(value) -> v1
        v1[!is.infinite(v1)] %>%
          max(na.rm= TRUE) %>%
          ceiling() %>%
          sum(0.5)-> set_x_limits

        df1[df1 == -Inf] <- NA
        df1[df1 == Inf] <- NA
        df1$power_law <- rollmean(df1$power_law,3,fill="extend")
        #for displaying values in scientifoc format and numeric in 6 decimals
        val <- value_box_alpha_z0$z0
        
        if(val < 0.001){
          val <- formatC(val, format = "e", digits = 2)
        }else{
          val <- formatC(val, format = "f", digits = 6)
        }

        paste0("Alpha: ",round(value_box_alpha_z0$Alpha, 4),", Z\U2080: ",val) -> plot_sub


        windsensor_input_var_df$windsensor_input_var -> check_data
        
        tab_data <- tibble()
        print("___________came near for loop____________")
        for (wsel in check_data) {
          momm <- momm_calculation(wsel, data_from_cron_winddata_mean0) %>%
            pull(wsel)
          tab_data <- tab_data %>%
            rbind(
              tibble(
                `Height [m]` = parse_number(wsel),
                `Windspeed [m/s]` = round(momm, 3),
                Type = "Existing Height"
              )
            )
        }
        info <- req(input$allmethod_rows_selected)
        info ->> info_super
        print("___________optimal heights_rec____________")
        
        if (!is.null(info)) {
          heights_extrapolation <- optimal_heights_rec %>%
            rename(`Height [M]` = input_heights) %>%
            dplyr::select(`Height [M]`)


          methods_selected <- all_method_df %>%
            dplyr::select(Combination, Law, Method) %>%
            unique() %>%
            slice(info) %>%
            mutate(var = paste0(Law, "-", Method, "-", Combination)) %>%
            pull(var)

          tab <- all_method_df %>%
            mutate(var = paste0(Law, "-", Method, "-", Combination)) %>%
            filter(var %in% methods_selected) %>%
            group_by(`Height [M]`) %>%
            summarise(`Windspeed [m/s]` = mean(`MoMM [m/s]`, na.rm = TRUE)) %>%
            left_join(heights_extrapolation, by = "Height [M]") %>%
            rename(`Height [m]` = `Height [M]`) %>%
            mutate(
              `Windspeed [m/s]` = format(round(`Windspeed [m/s]`, 3), nsmall = 3)
            ) %>%
            drop_na()
        }
        plot_data <- tab %>%
          mutate(
            Type = "Target Height",
            `Windspeed [m/s]` = as.numeric(`Windspeed [m/s]`)
          ) %>%
          full_join(tab_data, by = c("Height [m]", "Windspeed [m/s]", "Type"))

        print("it ran till here 4------")

        set_limits<<- set_limits <- max(plot_data$`Height [m]`, na.rm = TRUE) + 10

        set_x_limits<<-set_x_limits <- plot_data$`Windspeed [m/s]` %>%
          max(na.rm = TRUE) %>%
          ceiling() %>%
          `+`(2)
        if (set_x_limits > 25) {
          set_x_limits <- 25
        }
        #ploting starts from here
        ggplot(df1, aes(x = power_law, y = height)) +
          geom_line(data = df1,
                    aes(x = power_law, y = height),
                    color = "red",
                    linetype = 2,
                    alpha = 0.6) +
          geom_line(data = df1,
                    aes(x = log_law, y = height),
                    color = "green",
                    linetype = 2,
                    alpha = 0.6) +
          geom_point(data = ws_constant,
                     aes(x = ws, y = ht, shape = sensors),
                     colour = "#7570B3",
                     size = 5,
                     stroke = 1,
                     show.legend = TRUE) +
          geom_point(data = constant_predicted_transposed,
                     aes(x = ws, y = height, color = law, shape = law),
                     size = 5,
                     show.legend = TRUE) +
          geom_point(data = plot_data,
                     aes(x = `Windspeed [m/s]`, y = `Height [m]`, shape = Type),
                     color = "black",
                     size = 4,
                     stroke = 1,
                     show.legend = TRUE) +
          labs(title = system_name,
               subtitle = plot_sub,
               x = "Wind Speed (m/s)",
               y = "Height Above Ground (m)",
               color = "") +
          guides(
            shape = guide_legend(
              title.theme = element_blank(),
              title.position = 'right',
              title.hjust = 0.5,
              order = 2,
              override.aes = list(shape = c(4, 2, 0, 16), color = c("#7570B3", "#1B9E77", "#D95F02", "black"))
            )
          ) +
          guides(fill = FALSE, colour = "none") +
          scale_color_manual(values = c("#1B9E77", "#D95F02")) +
          scale_shape_manual(values = c("Existing sensors" = 4,
                                        "Log Law" = 2,
                                        "Power Law" = 0,
                                        "Target Height" = 16)) +
          theme_bw(base_size = 8) +
          scale_y_continuous(
            expand = c(0, 0),
            breaks = seq(0, set_limits, by = 10),
            limits = c(0, set_limits)
          ) +
          scale_x_continuous(
            expand = c(0, 0),
            breaks = seq(3, plyr::round_any(set_x_limits, accuracy = 1, f = ceiling), by = 1),
            limits = c(3, plyr::round_any(set_x_limits, accuracy = 1, f = ceiling))
          ) +
          theme(
            panel.grid.major = element_line("gray", linetype = 1),
            plot.title = element_text(size = 17, face = "bold"),
            plot.subtitle = element_text(size = 13, face = "bold", colour = "#414141"),
            axis.title = element_text(size = 17, face = "bold"),
            axis.text = element_text(size = 13, face = "bold"),
            legend.text = element_text(face = "bold", size = 14),
            legend.title = element_text(face = "bold", size = 16),
            panel.background = element_rect(fill = "white", colour = "white"),
            plot.background = element_rect(fill = "white", colour = "white"),
            legend.position = "right",
            legend.key.size = unit(1.0, "cm")
          )
      })

      output$finalplot <- renderPlot({
        windsensor_input() -> check_data

        tab_data <- tibble()

        for (wsel in check_data) {
          momm <- momm_calculation(wsel, data_from_cron()$winddata_mean0) %>%
            pull(wsel)

          tab_data <- tab_data %>%
            rbind(
              tibble(
                `Height [m]` = parse_number(wsel),
                `Windspeed [m/s]` = round(momm, 3),
                Type = "Existing Height"
              )
            )
        }
        print("it ran till here------")
        info <- req(input$allmethod_rows_selected)

        if (!is.null(info)) {
          heights_extrapolation <- req(optimal_heights_rec()) %>%
            rename(`Height [M]` = input_heights) %>%
            dplyr::select(`Height [M]`)


          print("it ran till here 1------")
          methods_selected <- all_method_df %>%
            dplyr::select(Combination, Law, Method) %>%
            unique() %>%
            slice(info) %>%
            mutate(var = paste0(Law, "-", Method, "-", Combination)) %>%
            pull(var)
          print("it ran till here 2------")

          tab <- all_method_df %>%
            mutate(var = paste0(Law, "-", Method, "-", Combination)) %>%
            filter(var %in% methods_selected) %>%
            group_by(`Height [M]`) %>%
            summarise(`Windspeed [m/s]` = mean(`MoMM [m/s]`, na.rm = TRUE)) %>%
            left_join(heights_extrapolation, by = "Height [M]") %>%
            rename(`Height [m]` = `Height [M]`) %>%
            mutate(
              `Windspeed [m/s]` = format(round(`Windspeed [m/s]`, 3), nsmall = 3)
            ) %>%
            drop_na()
        }
        print("it ran till here 3------")

        plot_data <- tab %>%
          mutate(
            Type = "Target Height",
            `Windspeed [m/s]` = as.numeric(`Windspeed [m/s]`)
          ) %>%
          full_join(tab_data, by = c("Height [m]", "Windspeed [m/s]", "Type"))

        print("it ran till here 4------")

        set_limits <- max(plot_data$`Height [m]`, na.rm = TRUE) + 10

        set_x_limits <- plot_data$`Windspeed [m/s]` %>%
          max(na.rm = TRUE) %>%
          ceiling() %>%
          `+`(2)

        if (set_x_limits > 25) {
          set_x_limits <- 25
        }

        ggplot(plot_data) +
          geom_line(
            aes(x = `Windspeed [m/s]`, y = `Height [m]`),
            color = "red", linetype = 2, alpha = 0.6
          ) +
          geom_point(
            aes(x = `Windspeed [m/s]`, y = `Height [m]`, color = Type, shape = Type),
            size = 5, show.legend = TRUE
          ) +
          labs(
            title = "Final WindSpeeds",
            x = "Wind Speed (m/s)",
            y = "Height Above Ground (m)",
            color = ""
          ) +
          guides(
            color='none',
            shape = guide_legend(
              title.theme = element_blank(),
              title.position = 'right',
              title.hjust = 0.5,
              order = 2,
              override.aes = list(shape = c(4, 2), color = c("#7570B3", "#1B9E77"))
            )
          ) +
          scale_x_continuous(
            expand = c(0, 0),
            breaks = seq(3, plyr::round_any(set_x_limits, accuracy = 1, f = ceiling), by = 1),
            limits = c(3, plyr::round_any(set_x_limits, accuracy = 1, f = ceiling))
          ) +
          scale_color_manual(values = c("#7570B3", "#1B9E77")) +
          scale_shape_manual(values = c(4, 2)) +
          theme_bw(base_size = 8) +
          scale_y_continuous(
            expand = c(0, 0),
            breaks = seq(0, set_limits, by = 10),
            limits = c(0, set_limits)
          ) +
          theme(
            panel.grid.major = element_line(color = "gray", linetype = 1),
            plot.title = element_text(size = 17, face = "bold"),
            plot.subtitle = element_text(size = 13, face = "bold", colour = "#414141"),
            axis.title = element_text(size = 17, face = "bold"),
            axis.text = element_text(size = 13, face = "bold"),
            legend.text = element_text(face = "bold", size = 14),
            legend.title = element_text(face = "bold", size = 16),
            panel.background = element_rect(fill = "white", colour = "white"),
            plot.background = element_rect(fill = "white", colour = "white"),
            legend.position = "right",
            legend.key.size = unit(1.0, "cm")
          )

      })


      wind_comparison_plot <- function(all_method_df){
        print("wind_comparison_plot")
        
        req(input$summary_ht) -> xxx2

        if(xxx2 == "NA"){
          ggplot() +
            theme(plot.caption = element_text(hjust=1,size=10,face="bold",color="red"))+
            theme(panel.background = element_rect(fill="white",color="black",size=1),
                  panel.grid.major = element_line(color="#f1f1f1",size=0.3),
                  panel.grid.minor = element_line(color="#f1f1f1",size=0.05))+
            annotate("text", x ='', y ='', label = "No Target Height Selected",size=13)+
            theme(axis.text = element_blank(),
                  axis.ticks = element_blank(),
                  axis.title = element_blank(),)-> plot_empty1
          plot_empty1
        }else{
          all_method_df  %>%
            filter(`Height [M]` == req(req(input$summary_ht))) %>%
            rename("Height[m]" = `Height [M]`,
                   "MoMM" = `MoMM [m/s]`) -> allheights_means
          # res_2_filtered_function()

          system_name <- system_name_constant()
          allheights_means %>%
            # master_tab() %>%
            create_wind_comparision_graph(xxx2,system_name,paste0("Wind Comparison Plot at ",xxx2,"m"))

        }

      }

      output$comparison_plot <- renderPlot({
        print("_________output$comparison_plot")
        tryCatch(
          {
            
            username_rec()->receiver_email
            get_prsid()->get_prsid
            
            if(input$drop_na_check == T){
              na_type <- "without"
            }else{
              na_type <- "with"
            }
            
            dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
            
            file_path <- file.path(dir_path, "get_extrapolation_data_ui.parquet")
            get_extrapolation_data_ui <- read_parquet(file_path)
            
            if(length(req(CheckboxGroupInput.windsensor()))>= 1){
              get_extrapolation_data_ui -> all_method_df
              wind_comparison_plot(all_method_df)
            }

          },
          error = function(e) {
            print("comparison_plot Failed")
            cat("ERROR :",conditionMessage(e), "\n")
            ggplot()
          }
        )

      })

      # Additional actions can be placed here
    }
  })

  # windsensor_input_fun <- function(height_comb_tbl){
  #   print("windsensor_input_fun")
  #   data_from_cron()$winddata_mean0 %>%
  #     colnames() %>%
  #     get_ws_for_all_ht() -> filesensors
  # 
  #   comb_sel <- height_comb_tbl
  # 
  #   comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
  # 
  #   filesensors %>%
  #     enframe() %>%
  #     mutate(dig = value %>% parse_number() %>% round(4)) %>%
  #     filter(dig %in% hts) %>%
  #     mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>%
  #     filter(l3 == F) %>%
  #     pull(value)
  # }
  # hts_for_computation_reactive_fun <- function(height_comb_tbl){
  # 
  #   height_comb_tbl -> ht_combinations
  #   ht_combinations %>%
  #     # hts_for_computation_reactive() %>%
  #     str_split(pattern = "_") %>%
  #     unlist()
  # 
  # }
  # optimal_heights_rec_fun <- function(height_comb_tbl){
  #   print("optimal_heights_rec")
  #   tibble(input_heights = new_heights(),
  #          nearest_sensor_heights = new_heights() %>%
  #            map_dbl(get_nearest_height_val,
  #                    windsensor_input_fun(height_comb_tbl) %>%
  #                      parse_number()),
  #          nearest_override_sensor_heights = new_heights() %>%
  #            map_dbl(get_nearest_height_val,
  #                    req(hts_for_computation_reactive_fun(height_comb_tbl)) %>% as.numeric())) -> df
  # 
  #   data_from_cron()$winddata_mean0 %>%
  #     dplyr::select(starts_with("ws")) %>%
  #     colnames() %>%
  #     get_ws_for_all_ht() %>%
  #     enframe() %>%
  #     rename(nearest_override_sensor_heights_colname = value) %>%
  #     mutate(nearest_sensor_heights = nearest_override_sensor_heights_colname %>% parse_number()) %>%
  #     group_by(nearest_sensor_heights) %>%
  #     mutate(count = n()) %>%
  #     mutate(l1 = (count == 1)) %>%
  #     mutate(l2 =  nearest_override_sensor_heights_colname %>% str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_l_|_syn_|_ne_|_sd_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_")) %>%
  #     filter(l1 == T | l2 == F) %>%
  #     ungroup() %>%
  #     mutate(l3 = nearest_override_sensor_heights_colname %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>%
  #     filter(l3 == F) %>%
  #     filter(nearest_sensor_heights %in% df$nearest_sensor_heights) %>%
  #     dplyr::select("nearest_sensor_heights","nearest_override_sensor_heights_colname") -> new_col_df
  # 
  #   left_join(df,new_col_df,by = "nearest_sensor_heights") ->ohr
  # }
  # winddata_mean_fun <- function(height_comb_tbl){
  # 
  #   print("winddata_mean_fun start")
  # 
  #   req(data_from_cron()$winddata_mean0) %>%
  #     colnames() -> wscols
  # 
  #   wscols %>%
  #     enframe() %>%
  #     filter(value %in% windsensor_input_fun(height_comb_tbl)) -> check_data
  #   if(nrow(check_data) == length(req(windsensor_input_fun(height_comb_tbl)))){
  # 
  #     req(data_from_cron()$winddata_mean0) %>%
  #       dplyr::select(c(date_time,
  #                       all_of(req(windsensor_input_fun(height_comb_tbl))),contains("wd"))) -> df
  # 
  # 
  #     if(input$drop_na_check == T){
  #       df %>%
  #         drop_na(-c(contains("wd"))) -> df
  #     }
  # 
  # 
  #     df %>%
  #       arrange(date_time) %>%
  #       mutate(time_window_id = row_number()) %>%
  #       rename("WD" = all_of(starts_with("wd"))) -> wsmean
  #   } else {
  #     tibble() -> wsmean
  #   }
  #   print("winddata_mean end")
  #   wsmean
  # 
  # }
  # winddata_mean_constant_fun <- function(height_comb_tbl){
  #   print("winddata_mean_constant")
  # 
  #   winddata_mean_fun(height_comb_tbl)  %>%
  #     as_tibble() %>%
  #     dplyr::select(-c(time_window_id,contains("WD"))) -> winddata_momm
  # 
  # 
  #   winddata_momm %>%
  #     dplyr::select(1,2) -> tabdata
  # 
  #   winddata_momm %>%
  #     dplyr::select(-1) %>%
  #     colnames() -> wscolsnames
  # 
  #   wscolsnames %>%
  #     map_dfc(momm_calculation, winddata_momm) %>%
  #     mutate(ts = 1) %>%
  #     mutate(time_window_id = 1) -> constant_momm
  #   constant_momm
  # }
  # ws_constant_fun <- function(height_comb_tbl){
  #   print("ws_constant")
  # 
  #   winddata_mean_constant_fun(height_comb_tbl) %>%
  #     pivot_longer(-c(ts,time_window_id),
  #                  names_to = "sensor",
  #                  values_to = "ws") %>%
  #     separate(sensor,
  #              into = c("c1","ht","stat","m","s"),
  #              sep = "_",
  #              convert = TRUE) %>%
  #     dplyr::select(-c(c1,stat,m,s)) %>%
  #     mutate(x = log(ht),
  #            yp = log(ws))
  # }
  # constant_models_pl_fun <- function(height_comb_tbl){
  #   print("constant_models_pl")
  #   ws_constant_fun(height_comb_tbl) %>%
  #     plyr::dlply("time_window_id",
  #                 function(df) lm(yp ~ x, data = df, na.action=na.omit))
  # }
  # constant_models_ll_fun <- function(height_comb_tbl){
  #   print("constant_models_ll")
  #   ws_constant_fun(height_comb_tbl) %>%
  #     plyr::dlply("time_window_id",
  #                 function(df) lm(ws ~ x, data = df, na.action=na.omit))
  # }
  # constant_slope_ll_fun <- function(height_comb_tbl){
  #   print("constant_slope_ll")
  #   plyr::ldply(constant_models_ll_fun(height_comb_tbl), coef) %>% pull(x)
  # 
  # }
  # constant_intercept_ll_fun <- function(height_comb_tbl){
  #   print("constant_intercept_ll")
  #   plyr::ldply(constant_models_ll_fun(height_comb_tbl), coef) %>% pull("(Intercept)")
  # 
  # }
  # constant_alpha_pl_fun <- function(height_comb_tbl){
  #   print("constant_alpha_pl")
  #   plyr::ldply(constant_models_pl_fun(height_comb_tbl), coef) %>% pull(x)
  # }
  # constant_z0_ll_fun <- function(height_comb_tbl){
  #   print("constant_z0_ll")
  #   exp(-(constant_intercept_ll_fun(height_comb_tbl)/constant_slope_ll_fun(height_comb_tbl)))
  # }
  # constant_alpha_z0_fun <- function(height_comb_tbl){
  #   print("constant_alpha_z0")
  #   # vals$alpha[1] ->> input_alpha_super_lower
  #   # vals$alpha[2] ->> input_alpha_super_upper
  #   # vals$z0[1] ->> input_z0_super_lower
  #   # vals$z0[2] ->> input_z0_super_upper
  #   input.alpha <- req(vals$alpha) %>% as.numeric()
  #   input.z0 <- req(vals$z0) %>% as.numeric()
  # 
  #   tibble(constant_alpha_pl = constant_alpha_pl_fun(height_comb_tbl),
  #          constant_z0_ll = constant_z0_ll_fun(height_comb_tbl),
  #          constant_slope_ll= constant_slope_ll_fun(height_comb_tbl)) %>%
  #     mutate(
  #       constant_alpha_pl_capped = case_when(
  #         constant_alpha_pl < input.alpha[1] ~ input.alpha[1],
  #         constant_alpha_pl > input.alpha[2] ~ input.alpha[2],
  #         TRUE ~ constant_alpha_pl
  #       ),
  #       constant_z0_ll_capped = case_when(
  #         constant_z0_ll < input.z0[1] ~ input.z0[1],
  #         constant_z0_ll > input.z0[2] ~ input.z0[2],
  #         TRUE ~ constant_z0_ll
  #       ),
  #       time_window_id = row_number()
  #     )
  # }
  # constant_winddata_mean_az_fun <- function(height_comb_tbl){
  #   print("constant_winddata_mean_az")
  #   winddata_mean_constant_fun(height_comb_tbl) %>%
  #     left_join(constant_alpha_z0_fun(height_comb_tbl),
  #               by = "time_window_id")
  # }
  # constant_predicted_power_law_fun <- function(height_comb_tbl){
  #   print('constant_predicted_power_law')
  #   new_heights() %>%
  #     map_dfc(predict_constant_ws,
  #             data_from_cron()$winddata_mean0,
  #             constant_winddata_mean_az_fun(height_comb_tbl)$constant_alpha_pl,
  #             optimal_heights_rec_fun(height_comb_tbl)) -> ts_constant_alpha
  # 
  # 
  #   ts_constant_alpha %>%
  #     summarise_all(mean, na.rm = T) %>%
  #     mutate(time_window_id = row_number()) -> alpha
  # 
  # }
  # constant_predicted_log_law_fun <- function(height_comb_tbl){
  #   print("constant_predicted_log_law")
  # 
  #   new_heights() %>%
  #     map_dfc(predict_constant_ws_log_law,
  #             data_from_cron()$winddata_mean0,
  #             constant_winddata_mean_az_fun(height_comb_tbl)$constant_z0_ll,
  #             optimal_heights_rec_fun(height_comb_tbl)) -> ts_constant_z0
  # 
  # 
  #   ts_constant_z0 %>%
  #     summarise_all(mean, na.rm = T) %>%
  #     mutate(time_window_id = row_number())
  # }
  # constant_master_fun <- function(height_comb_tbl){
  #   print("constant_master")
  #   constant_winddata_mean_az_fun(height_comb_tbl) %>%
  #     left_join(left_join(constant_predicted_power_law_fun(height_comb_tbl),
  #                         constant_predicted_log_law_fun(height_comb_tbl)))
  # }
  # alpha_for_the_range_of_heights <- reactive({
  # 
  #   sensors <- data_from_cron()$winddata_mean0 %>%
  #     dplyr::select(starts_with("ws")) %>%
  #     colnames() %>%
  #     enframe(name = NULL, value = "sensor") %>%
  #     separate(sensor, into = c("ws", "height"), sep = "_") %>%
  #     mutate(height = height %>% parse_number())
  #   # filter(height %in% input$height)
  #   height_comb <- sort(unique(sensors$height))
  #   length(height_comb)->ht
  #   # subsets <- list()
  #   choices <- CheckboxGroupInput.windsensor()
  #   # for (i in 2:length(height_comb)) {
  #   #   subsets[[i-1]] <- height_comb[1:i]
  #   # }
  #   #
  # 
  #   finaldf <- as.data.frame(tibble())
  #   for (i in choices){
  #     constant_master_fun(i) -> constant_master_super_syt
  #     constant_master_super_syt %>%
  #       dplyr::select(c("constant_alpha_pl_capped","constant_z0_ll_capped")) %>%
  #       mutate(constant_alpha_pl = constant_alpha_pl_capped %>% round(9)) %>%
  #       mutate(constant_z0_ll= constant_z0_ll_capped%>% round(9)) %>%
  #       select(-c("constant_alpha_pl_capped","constant_z0_ll_capped")) %>%
  #       rename("Power law shear alpha" = constant_alpha_pl ,
  #              "z0" = constant_z0_ll) -> constant_dt
  #     c(i %>%
  #         glue_collapse(sep = "_"),constant_dt) -> all_new
  #     as.data.frame(all_new) -> new_heigth_dt
  #     c("Sensor Height Combinations","Power law shear alpha","z0 [m]") -> colnames_to_be
  #     colnames(new_heigth_dt) <- colnames_to_be
  #     finaldf %>% rbind(new_heigth_dt) -> finaldf
  #   }
  #   finaldf
  # })

  output$constant_plot_alpha_comb <- renderDataTable({
    print("____________ output$constant_plot_alpha_comb_____________")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    windvista_con() -> con
  
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    system_id <- get_prsid
    
    query <- glue::glue("
    SELECT constant_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
    
    result <- dbGetQuery(con, query)
    
    s3_path_db <- result$constant_tab
    con %>%
      dbDisconnect()
    
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "constant_tab",na_type, comb_selected)
      if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
      
      s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
      if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
      
      s3_path_usr  <- paste0(s3_path_db,na_type,"/",comb_selected)
      
      # Define S3 object path (customize as needed)
      s3_object <- file.path(s3_path_usr, 
                             paste0("constant_tab_",comb_selected, ".zip"))

      
      # Local path where the ZIP will be saved (inside dir_path)
      local_zip_path <- file.path(dir_path, basename(s3_object))

      message("Will download from: s3://", s3_bucket, "/", s3_object)
      message("Will save locally to: ", local_zip_path)
      
      # Download + unzip with error handling
      tryCatch({
        # download ZIP from S3 to local_zip_path
        save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
        message("✅ Downloaded ZIP: ", local_zip_path)
        
        # unzip into dir_path (will preserve internal ZIP folders)
        unzip(zipfile = local_zip_path, exdir = dir_path)
        message("✅ Unzipped into: ", dir_path)
        
        # list extracted files
        extracted <- list.files(dir_path, recursive = TRUE)
        message("Files extracted (showing up to 200):")
        print(head(extracted, 200L))
        
        
        
      }, error = function(e) {
        message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
      })  
    
    file_path <- file.path(dir_path, "alpha_for_the_range_of_heights.parquet")
    alpha_for_the_range_of_heights <- read_parquet(file_path)
    
    alpha_for_the_range_of_heights -> dtable
    datatable(dtable,
              rownames = F,
              options = list(dom = 't',
                             paging = FALSE,
                             pageLength = 15,
                             lengthChange = FALSE,
                             columnDefs = list(list(className = 'dt-center', targets = "_all"),
                                               list(
                                                 targets = 2, # Target the 3rd column ('z0 [m]'), which is index 2
                                                 render = DT::JS(
                                                   "function(data, type, row, meta) {",
                                                   "  if (type === 'display' && data !== null && data < 0.001 && data != 0) {",
                                                   "    return Number.parseFloat(data).toExponential(2);", 
                                                   "  } else if (type === 'display' && data !== null) {",
                                                   "    return Number.parseFloat(data).toFixed(6);",    
                                                   "  }",
                                                   "  return data;", 
                                                   "}"
                                                 )
                                               )
                                              ),
                             autoWidth = FALSE)
    ) %>%
      formatRound(c(2), 4)%>%
    #  formatRound(c(3), 4) %>%
      formatStyle(fontSize = "10pt", "Sensor Height Combinations",
                  `text-align` = 'center',
                  fontWeight = 'bold',
                  backgroundColor = "#FAEBEB") %>%
      formatStyle(fontSize = "10pt", "Power law shear alpha",
                  `text-align` = 'center',
                  fontWeight = 'bold')%>%
      formatStyle(fontSize = "10pt",
                  "z0 [m]",
                  `text-align` = 'center',
                  fontWeight = 'bold')

  })

  data_from_cron <- reactive({
    print("data_from_cron")

    
    comb_selected <- if (is_download$yes) {
      is_download$comb
    } else {
      req(input$combination_select)
    }

    

    folder_path <- paste0(session$token, '/', comb_selected)
    if (!dir.exists(folder_path)) {

      if (input$drop_na_check) {
        folder_path <- paste0(session$token, '/without_na/', comb_selected)
      } else {
        folder_path <- paste0(session$token, '/with_na/', comb_selected)
      }
    }

    df <- read_parquet_files_in_folder(folder_path)
  })
  #
  # ws_constant <- reactive({
  #   print("ws_constant")
  # 
  #   data_from_cron()$winddata_mean_constant %>%
  #     pivot_longer(-c(ts,time_window_id),
  #                  names_to = "sensor",
  #                  values_to = "ws") %>%
  #     separate(sensor,
  #              into = c("c1","ht","stat","m","s"),
  #              sep = "_",
  #              convert = TRUE) %>%
  #     dplyr::select(-c(c1,stat,m,s)) %>%
  #     mutate(x = log(ht),
  #            yp = log(ws))
  # })
  constant_alpha_z0 <- reactive({
    print("constant_alpha_z0")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab","Update_to_WV/",na_type,comb_selected)    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_constant_alpha_from_cron.parquet")
    data_from_cron_constant_alpha_from_cron <- read_parquet(file_path)
    
    get_prsid() -> get_prsid
    windvista_con() -> con
    
    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
    
    input.alpha <- alpha_num_db
    input.z0 <- z0_num_db

    data_from_cron_constant_alpha_from_cron %>%
      mutate(
        constant_alpha_pl_capped = case_when(
          constant_alpha_pl < input.alpha[1] ~ input.alpha[1],
          constant_alpha_pl > input.alpha[2] ~ input.alpha[2],
          TRUE ~ constant_alpha_pl
        ),
        constant_z0_ll_capped = case_when(
          constant_z0_ll < input.z0[1] ~ input.z0[1],
          constant_z0_ll > input.z0[2] ~ input.z0[2],
          TRUE ~ constant_z0_ll
        ),
        time_window_id = row_number()
      )
  })
  constant_winddata_mean_az <- reactive({
    print("constant_winddata_mean_az")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab","Update_to_WV/",na_type,comb_selected)
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean_constant.parquet")
    data_from_cron_winddata_mean_constant <- read_parquet(file_path)
    
    data_from_cron_winddata_mean_constant %>%
      left_join(constant_alpha_z0(),
                by = "time_window_id")
  })
  # constant_predicted_power_law <- reactive({
  #   print('constant_predicted_power_law')
  #   new_heights() %>%
  #     map_dfc(predict_constant_ws,
  #             data_from_cron()$winddata_mean0,
  #             constant_winddata_mean_az()$constant_alpha_pl,
  #             optimal_heights_rec()) -> ts_constant_alpha
  # 
  # 
  #   ts_constant_alpha %>%
  #     summarise_all(mean, na.rm = T) %>%
  #     mutate(time_window_id = row_number()) -> alpha
  # 
  # })
  # constant_predicted_power_law_constant_plot <- reactive({
  #   print('constant_predicted_power_law_constant_plot')
  # 
  #   constant_winddata_mean_az() %>%
  #     select(c(ts,constant_alpha_pl,time_window_id)) -> constantz
  # 
  #   req(winddata_mean()) %>%
  #     select(-contains("WD")) %>%
  #     mutate(time_window_id= row_number())  -> timeseries_constant
  # 
  #   timeseries_constant %>%
  #     mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
  #     mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
  # 
  #   new_heights() %>%
  #     as.numeric() %>%
  #     map_dfc(add_col_to_df,
  #             timeseries_constant_all,
  #             new_heights() %>% as.numeric() %>%
  #               lookup_sensor_colname(optimal_heights_rec()),
  #             new_heights() %>% as.numeric() %>%
  #               lookup_sensor_colname(optimal_heights_rec()) %>%
  #               parse_number(),
  #             "constant_alpha_pl") %>%
  #     mutate(time_window_id = row_number()) -> predicted_windspeed_constant1
  # 
  #   timeseries_constant_all %>%
  #     left_join(predicted_windspeed_constant1,
  #               by="time_window_id")%>%
  #     select(c(date_time,
  #              contains(paste0("ws_pl_",new_heights(),"_m_s")))) -> data_for_momm_constant
  # 
  #   data_for_momm_constant %>%
  #     dplyr::select(-1) %>%
  #     colnames() -> wscolsnames
  # 
  #   wscolsnames %>%
  #     map_dfc(momm_calculation, data_for_momm_constant) %>%
  #     mutate(ts = 1) %>%
  #     mutate(time_window_id = 1) -> constant_momm
  # 
  # })
  # constant_predicted_log_law_constant_plot <- reactive({
  # 
  #   constant_winddata_mean_az() %>%
  #     select(c(ts,constant_z0_ll,time_window_id)) -> constantz
  # 
  #   req(winddata_mean()) %>%
  #     select(-contains("WD")) %>%
  #     mutate(time_window_id= row_number())  -> timeseries_constant
  # 
  #   timeseries_constant %>%
  #     mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
  #     mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
  # 
  #   new_heights() %>%
  #     as.numeric() %>%
  #     map_dfc(add_col_to_df_log_law,
  #             timeseries_constant_all,
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()),
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()) %>%
  #               parse_number(),
  #             "constant_z0_ll") %>%
  #     mutate(time_window_id = row_number()) -> predicted_windspeed_constant
  # 
  #   timeseries_constant_all %>%
  #     left_join(predicted_windspeed_constant, by="time_window_id") %>%
  #     select(c(date_time,
  #              contains(paste0("ws_ll_",new_heights(),"_m_s"))))-> data_for_momm_constant
  # 
  #   data_for_momm_constant %>%
  #     dplyr::select(-1) %>%
  #     colnames() -> wscolsnames
  # 
  #   wscolsnames %>%
  #     map_dfc(momm_calculation, data_for_momm_constant) %>%
  #     mutate(time_window_id = 1) -> constant_momm_ll
  # 
  # 
  # })
  # constant_predicted_log_law <- reactive({
  #   print("constant_predicted_log_law")
  # 
  #   new_heights() %>%
  #     map_dfc(predict_constant_ws_log_law,
  #             data_from_cron()$winddata_mean0,
  #             constant_winddata_mean_az()$constant_z0_ll,
  #             optimal_heights_rec()) -> ts_constant_z0
  # 
  # 
  #   ts_constant_z0 %>%
  #     summarise_all(mean, na.rm = T) %>%
  #     mutate(time_window_id = row_number())
  # 
  # })
  # constant_master <- reactive({
  #   print("constant_master")
  #   constant_winddata_mean_az() %>%
  #     left_join(left_join(constant_predicted_power_law(),
  #                         constant_predicted_log_law()))
  # })
  # constant_predicted_power_law_transposed <- reactive({
  #   print("constant_predicted_power_law_transposed")
  #   constant_predicted_power_law_constant_plot() %>%
  #     pivot_longer(-time_window_id,
  #                  names_to = "synthetic_sensors",
  #                  values_to = "predicted_wind_speeds_pl") %>%
  #     mutate(height = synthetic_sensors %>%
  #              parse_number())
  # })
  # 
  # constant_predicted_log_law_transposed <- reactive({
  #   print("constant_predicted_log_law_transposed")
  #   constant_predicted_log_law_constant_plot() %>%
  #     pivot_longer(-time_window_id,
  #                  names_to = "synthetic_sensors",
  #                  values_to = "predicted_wind_speeds_ll") %>%
  #     mutate(height = synthetic_sensors %>%
  #              parse_number())
  # })
  # 
  # constant_predicted_transposed <- reactive({
  #   print("constant_predicted_transposed")
  #   constant_predicted_power_law_transposed() %>%
  #     left_join(constant_predicted_log_law_transposed(),
  #               by = "height") %>%
  #     select(height,predicted_wind_speeds_pl,
  #            predicted_wind_speeds_ll) %>%
  #     pivot_longer(-height,names_to = "law",
  #                  values_to = "ws") %>%
  #     mutate(law = law %>%
  #              factor() %>%
  #              fct_recode("Power Law" = "predicted_wind_speeds_pl",
  #                         "Log Law" = "predicted_wind_speeds_ll"))
  # })
  # 
  # constant_predicted_power_law_ml <- reactive({
  # 
  #   print("constant_predicted_power_law_ml")
  # 
  #   heights_rec()  %>%
  #     map_dfc(add_col_to_df,
  #             constant_winddata_mean_az(),
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()),
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()) %>%
  #               parse_number(),
  #             "constant_alpha_pl_capped") %>%
  #     mutate(time_window_id = row_number()) -> my_data2
  #   return(my_data2)
  # })
  # 
  # constant_predicted_log_law_ml <- reactive({
  #   print("constant_predicted_log_law_ml")
  #   heights_rec() %>%
  #     map_dfc(add_col_to_df_log_law,
  #             constant_winddata_mean_az(),
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()),
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()) %>%
  #               parse_number(),
  #             "constant_z0_ll_capped") %>%
  #     mutate(time_window_id = row_number())
  # })
  # 
  # constant_predicted_power_law_transposed_ml <- reactive({
  #   print("constant_predicted_power_law_transposed_ml")
  #   constant_predicted_power_law_ml() %>%
  #     pivot_longer(-time_window_id,
  #                  names_to = "synthetic_sensors",
  #                  values_to = "predicted_wind_speeds_pl") %>%
  #     mutate(height = synthetic_sensors %>%
  #              parse_number())
  # })
  # 
  # constant_predicted_log_law_transposed_ml <- reactive({
  #   print("constant_predicted_log_law_transposed_ml")
  #   constant_predicted_log_law_ml() %>%
  #     pivot_longer(-time_window_id,
  #                  names_to = "synthetic_sensors",
  #                  values_to = "predicted_wind_speeds_ll") %>%
  #     mutate(height = synthetic_sensors %>% parse_number())
  # })
  # 
  # constant_predicted_transposed_ml <- reactive({
  #   print("constant_predicted_transposed_ml")
  #   constant_predicted_power_law_transposed_ml() %>%
  #     left_join(constant_predicted_log_law_transposed_ml(),
  #               by = "height") %>%
  #     select(height,predicted_wind_speeds_pl,
  #            predicted_wind_speeds_ll) %>%
  #     pivot_longer(-height,names_to = "law",
  #                  values_to = "ws") %>%
  #     mutate(law = law %>% factor() %>%
  #              fct_recode("Power Law" = "predicted_wind_speeds_pl",
  #                         "Log Law" = "predicted_wind_speeds_ll"))
  # })
  # value_box_ws <- reactive({
  #   print("value_box_ws")
  #   constant_master() %>%
  #     create_value_box_ws(new_heights())
  # })
  value_box_alpha_z0 <- reactive({
    print("value_box_alpha_z0")
    constant_master() %>%
      create_value_box_alpha_z0()

  })
  # windsensor_input <- reactive({
  #   print("windsensor_input")
  # 
  #   data_from_cron()$winddata_mean0 %>%
  #     colnames() %>%
  #     get_ws_for_all_ht() -> filesensors
  #   # choices[1] -> comb_sel
  #   # comb_sel <- input$combination_select
  #   if(!is_download$yes){
  #     req(input$combination_select) -> comb_sel
  #   }else{
  #     is_download$comb -> comb_sel
  #   }
  # 
  #   comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts
  # 
  #   filesensors %>%
  #     enframe() %>%
  #     mutate(dig = value %>% parse_number() %>% round(4)) %>%
  #     filter(dig %in% hts) %>%
  #     mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>%
  #     filter(l3 == F) %>%
  #     pull(value)
  # })
  winddata_mean_download_tsv_2 <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)

    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)

    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var

    data_from_cron_winddata_mean0 %>%
      colnames() -> wscols

    wscols %>%
      enframe() %>%
      filter(value %in% windsensor_input) -> check_data
    if(nrow(check_data) == length(windsensor_input)){

      data_from_cron_winddata_mean0 %>%
        dplyr::select(c(date_time,
                        all_of(windsensor_input),contains("wd"))) %>%
        arrange(date_time) %>%
        mutate(time_window_id = row_number()) %>%
        rename("WD" = all_of(starts_with("wd"))) -> wsmean
    } else {
      tibble() -> wsmean
    }
    wsmean

  })
  # const_momm <- reactive({
  # 
  #   print("const_momm reactive")
  # 
  #   # list(new_heights(),
  #   #      optimal_heights_rec(),
  #   #      input$summary_ht,
  #   #      constant_winddata_mean_az(),
  #   #      winddata_mean_download_tsv_2()) -> const_list_super
  # 
  #   constant_winddata_mean_az() %>%
  #     select(c(ts,constant_alpha_pl,time_window_id)) -> constantz
  # 
  #   winddata_mean_download_tsv_2() %>%
  #     select(-contains("WD")) %>%
  #     mutate(time_window_id= row_number())  -> timeseries_constant
  # 
  #   timeseries_constant %>%
  #     mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
  #     mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
  # 
  #   new_heights() %>%
  #     as.numeric() %>%
  #     map_dfc(add_col_to_df,
  #             timeseries_constant_all,
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()),
  #             new_heights() %>%
  #               lookup_sensor_colname(optimal_heights_rec()) %>%
  #               parse_number(),
  #             "constant_alpha_pl") %>%
  #     mutate(time_window_id = row_number()) -> predicted_windspeed_constant
  # 
  #   timeseries_constant_all %>%
  #     left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
  # 
  #   # data_for_momm_constant %>%
  #   #   select(contains(paste0("ws_pl_",new_heights(),"_m_s"))) %>%
  #   #   pull() %>%
  #   #   mean(na.rm = T) -> simple_mean_constant
  # 
  #   # data_for_momm_ts
  # 
  # 
  #   vector_momm_pl<-c()
  #   new_heights()->target_heights
  # 
  #   for(i in 1:length(target_heights)){
  # 
  #     target_heights[i] %>%
  #       as.numeric() %>%
  #       map_dfc(add_col_to_df,
  #               timeseries_constant_all,
  #               target_heights[i] %>%
  #                 lookup_sensor_colname(optimal_heights_rec()),
  #               target_heights[i] %>%
  #                 lookup_sensor_colname(optimal_heights_rec()) %>%
  #                 parse_number(),
  #               "constant_alpha_pl") %>%
  #       mutate(time_window_id = row_number()) -> predicted_windspeed_constant
  # 
  #     timeseries_constant_all %>%
  #       left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
  # 
  #     get_tab_alldata_power_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
  #     get_method_momm(tab_alldata) -> constant_momm
  #     vector_momm_pl <- c(vector_momm_pl, constant_momm)
  #   }
  #   constant_momm_tibble_pl = tibble("Law" = "power",
  #                                    "Height [M]" = new_heights(),
  #                                    "MoMM [m/s]" = vector_momm_pl)
  # 
  # 
  #   constant_winddata_mean_az() %>%
  #     select(c(ts,constant_z0_ll,time_window_id)) -> constantz
  # 
  #   winddata_mean_download_tsv_2() %>%
  #     select(-contains("WD")) %>%
  #     mutate(time_window_id= row_number())  -> timeseries_constant
  # 
  #   timeseries_constant %>%
  #     mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
  #     mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all
  # 
  # 
  #   # data_for_momm_constant %>%
  #   #   select(contains(paste0("ws_ll_",req(new_heights()) ,"_m_s"))) %>%
  #   #   pull() %>%
  #   #   mean(na.rm = T) -> simple_mean_constant
  # 
  #   #get_tab_alldata_log_law(data_for_momm_constant, new_heights()) -> tab_alldata_constant
  #   # constant_momm_vector_ll = c()
  #   vector_momm_ll <- c()
  #   new_heights()->target_heights
  #   for(i in 1:length(target_heights)){
  #     target_heights[i] %>%
  #       as.numeric() %>%
  #       map_dfc(add_col_to_df_log_law,
  #               timeseries_constant_all,
  #               target_heights[i] %>%
  #                 lookup_sensor_colname(optimal_heights_rec()),
  #               target_heights[i] %>%
  #                 lookup_sensor_colname(optimal_heights_rec()) %>%
  #                 parse_number(),
  #               "constant_z0_ll") %>%
  #       mutate(time_window_id = row_number()) -> predicted_windspeed_constant
  #     timeseries_constant_all %>%
  #       left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant
  #     get_tab_alldata_log_law(data_for_momm_constant, target_heights[i]) -> tab_alldata
  #     get_method_momm(tab_alldata) -> constant_momm
  #     vector_momm_ll <- c(vector_momm_ll, constant_momm)
  #   }
  # 
  #   constant_momm_tibble_ll = tibble("Law" = "log",
  #                                    "Height [M]" = new_heights(),
  #                                    "MoMM [m/s]" = vector_momm_ll)
  # 
  #   rbind(constant_momm_tibble_pl, constant_momm_tibble_ll) ->const_tibble
  # 
  #   value_box_ws() -> df1
  # 
  # 
  #   df1 %>%
  #     rename(`Height [M]` = `Height [m]`)-> df1
  #   df1 %>%
  #     left_join(const_tibble, by = c("Law","Height [M]"))->df1
  # 
  # 
  # })

  #by direction reactives =====

  ws_bydirection <- reactive({
    print("ws_bydirection")
    winddata_mean_bydirection() %>%
      pivot_longer(-c(ts,direction,direction_id),
                   names_to = "sensor",
                   values_to = "ws") %>%
      separate(sensor,
               into = c("c1","ht","stat","m","s"),
               sep = "_",
               convert = TRUE) %>%
      dplyr::select(-c(c1,stat,m,s)) %>%
      filter(ws > 0) %>%
      mutate(x = log(ht),
             yp = log(ws))
  })
  winddata_mean_bydirection <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var
    
    print("winddata_mean_bydirection")
    c("N","NNE","NE","ENE","E","ESE",
      "SE","SSE","S","SSW","SW","WSW",
      "W","WNW","NW","NNW") -> direction_levels
    req(winddata_mean()) %>%
      dplyr::select(-c(date_time,
                       time_window_id)) %>%
      rename("WD" = all_of(starts_with("WD"))) %>%
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          WD %>% is.na() ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>%
      group_by(direction) %>%
      mutate(direction = factor(direction, levels = direction_levels))%>%
      arrange(direction) %>%
      summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input),
                                                        mean, na.rm = TRUE), .groups = 'drop') %>%
      mutate(direction_id = row_number())
  })
  wdcheck <- function(){
    print("wdcheck")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)
    
    data_from_cron_winddata_mean0 %>%
      colnames() -> wscols

    wscols %>%
      enframe() %>%
      mutate(wdcatch = value %>% str_detect("wd")) %>%
      filter(wdcatch == T)
  }
  direction_threshold_rec <- reactive({
    print("direction threshold")

    data_from_cron()$winddata_mean0 %>%
      colnames() -> wscols

    if(nrow(wdcheck()) != 0){

      wscols %>%
        enframe() %>%
        filter(value %in% windsensor_input()) -> check_data

      if(nrow(check_data) == length(windsensor_input())){
        data_from_cron()$winddata_mean0 %>%
          dplyr::select(c(date_time,
                          all_of(windsensor_input()),contains("wd"))) -> df

        if(input$drop_na_check == T){

          df %>%
            drop_na(-c(contains("wd"))) -> df
        }

        df %>%
          get_direction_threshold_table(windsensor_input())%>%
          get_direction_threshold(0) %>% select(direction)-> with_cap
        data_from_cron()$winddata_mean0 %>%
          get_direction_threshold_table(windsensor_input())%>%
          get_direction_threshold(0) %>% select(direction)->without_cap
        inner_join(with_cap,without_cap,by=c("direction"="direction")) %>% pull(direction) %>% as.vector()-> direction_dropdown
        if("NA" %in% direction_dropdown){
          direction_dropdown[!(direction_dropdown %in% "NA")]
        }else{
          direction_dropdown
        }
      } else {
        NA
      }
    } else {
      NA
    }

  })
  bydirection_alpha_z0 <- reactive({
    print("bydirection_alpha_z0")
    
    get_prsid() -> get_prsid
    windvista_con() -> con
    
    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
    
    input.alpha <- alpha_num_db
    input.z0 <- z0_num_db
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab","Update_to_WV/",na_type,comb_selected)
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_by_direction_method_from_cron.parquet")
    data_from_cron_by_direction_method_from_cron <- read_parquet(file_path)
    
    data_from_cron_by_direction_method_from_cron %>%
      mutate(
        bydirection_alpha_pl_capped = case_when(
          bydirection_alpha_pl < input.alpha[1] ~ input.alpha[1],
          bydirection_alpha_pl > input.alpha[2] ~ input.alpha[2],
          TRUE ~ bydirection_alpha_pl
        ),
        bydirection_z0_ll_capped = case_when(
          bydirection_z0_ll < input.z0[1] ~ input.z0[1],
          bydirection_z0_ll > input.z0[2] ~ input.z0[2],
          TRUE ~ bydirection_z0_ll
        ),
        direction_id = row_number()
      )
  })
  bydirection_winddata_mean_az <- reactive({
    print("bydirection_winddata_mean_az")
    winddata_mean_bydirection() %>%
      left_join(bydirection_alpha_z0(),
                by = "direction_id")
  })
  bydirection_predicted_power_law <- reactive({
    print("bydirection_predicted_power_law")
    new_heights() %>%
      map_dfc(add_col_to_df,
              bydirection_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bydirection_alpha_pl") %>%
      mutate(direction_id = row_number())
  })
  bydirection_predicted_power_law_transposed <- reactive({
    print("bydirection_predicted_power_law_transposed")
    bydirection_predicted_power_law() %>%
      pivot_longer(-direction_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_pl") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })
  bydirection_predicted_log_law <- reactive({
    print("bydirection_predicted_log_law")
    new_heights() %>%
      map_dfc(add_col_to_df_log_law,
              bydirection_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bydirection_z0_ll") %>%
      mutate(direction_id = row_number())
  })
  bydirection_predicted_log_law_transposed <- reactive({
    print("bydirection_predicted_log_law_transposed")
    bydirection_predicted_log_law() %>%
      pivot_longer(-direction_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_ll") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())

  })
  bydirection_predicted_transposed <- reactive({
    print("bydirection_predicted_transposed")
    bydirection_predicted_power_law_transposed() %>%
      left_join(bydirection_predicted_log_law_transposed(),
                by = c("height", "direction_id")) %>%
      select(height,direction_id,
             predicted_wind_speeds_pl,predicted_wind_speeds_ll) %>%
      pivot_longer(-c(height,direction_id),
                   names_to = "law",values_to = "ws")
  })
  bydirection_predicted_power_law_ml <- reactive({
    print("bydirection_predicted_power_law_ml")
    heights_rec() %>%
      map_dfc(add_col_to_df,
              bydirection_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bydirection_alpha_pl_capped") %>%
      mutate(direction_id = row_number())
  })
  bydirection_predicted_log_law_ml <- reactive({
    print("bydirection_predicted_log_law_ml")
    heights_rec() %>%
      map_dfc(add_col_to_df_log_law,
              bydirection_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bydirection_z0_ll_capped") %>%
      mutate(direction_id = row_number())


  })
  bydirection_predicted_power_law_transposed_ml <- reactive({
    print("bydirection_predicted_power_law_transposed_ml")
    bydirection_predicted_power_law_ml() %>%
      pivot_longer(-direction_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_pl") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })
  bydirection_predicted_log_law_transposed_ml <- reactive({
    print("bydirection_predicted_log_law_transposed_ml")
    bydirection_predicted_log_law_ml() %>%
      pivot_longer(-direction_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_ll") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())

  })
  bydirection_predicted_transposed_ml <- reactive({
    print("bydirection_predicted_transposed_ml")
    bydirection_predicted_power_law_transposed_ml() %>%
      left_join(bydirection_predicted_log_law_transposed_ml(),
                by = c("height", "direction_id")) %>%
      select(height,direction_id,
             predicted_wind_speeds_pl,
             predicted_wind_speeds_ll) %>%
      pivot_longer(-c(height,direction_id),
                   names_to = "law",
                   values_to = "ws")
  })
  bydirection_momm <- reactive({
    bydirection_winddata_mean_az() %>%
      select(c(ts,direction,bydirection_alpha_pl)) -> directionz
    winddata_mean_download_tsv_2() %>%
      dplyr::select(-time_window_id) %>%
      rename("WD" = all_of(starts_with("WD"))) %>%
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          WD %>% is.na() ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>%
      mutate(time_window_id = row_number()) -> timeseries_bydirection

    timeseries_bydirection %>%
      left_join(directionz, by="direction")  -> timeseries_bydirection_all
    vector_mean_pl <- c()
    vector_momm_pl <- c()
    new_heights()->target_heights

    for(i in 1:length(target_heights)){
      target_heights[i] %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_bydirection_all,
                target_heights[i] %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                target_heights[i] %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "bydirection_alpha_pl") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bydirection1
      timeseries_bydirection_all %>%
        left_join(predicted_windspeed_bydirection1, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_bydirection
      data_for_momm_bydirection %>%
        select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_bydirection
      vector_mean_pl <- c(vector_mean_pl, simple_mean_bydirection)

      get_tab_alldata_power_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
      get_method_momm(tab_alldata_bydirection) -> bydirection_momm_pl
      vector_momm_pl <- c(vector_momm_pl, bydirection_momm_pl)
    }



    bydirection_momm_vector_pl = tibble("Law" = "power",
                                        "Height [M]" = new_heights(),
                                        "Windspeed [m/s]" = vector_mean_pl,
                                        "MoMM [m/s]" = vector_momm_pl)

    bydirection_winddata_mean_az() %>%
      select(c(ts,direction,bydirection_z0_ll)) -> directionz

    winddata_mean_download_tsv_2() %>%
      dplyr::select(-time_window_id) %>%
      rename("WD" = all_of(starts_with("WD"))) %>%
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          WD %>% is.na() ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>%
      mutate(time_window_id = row_number()) -> timeseries_bydirection

    timeseries_bydirection %>%
      left_join(directionz, by="direction")  -> timeseries_bydirection_all



    vector_mean_ll <- c()
    vector_momm_ll <- c()
    new_heights()->target_heights

    for(i in 1:length(target_heights)){

      target_heights[i] %>%
        as.numeric() %>%
        map_dfc(add_col_to_df_log_law,
                timeseries_bydirection_all,
                target_heights[i] %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                target_heights[i] %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "bydirection_z0_ll") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bydirection

      print("Direction done...")
      timeseries_bydirection_all %>%
        left_join(predicted_windspeed_bydirection, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_bydirection

      data_for_momm_bydirection %>%
        select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_bydirection

      vector_mean_ll <- c(vector_mean_ll, simple_mean_bydirection)

      get_tab_alldata_log_law(data_for_momm_bydirection, target_heights[i]) -> tab_alldata_bydirection
      get_method_momm(tab_alldata_bydirection) -> bydirection_momm_ll

      vector_momm_ll <- c(vector_momm_ll, bydirection_momm_ll)
    }

    bydirection_momm_vector_ll = tibble("Law" = "log",
                                        "Height [M]" = new_heights(),
                                        "Windspeed [m/s]" = vector_mean_ll,
                                        "MoMM [m/s]" = vector_momm_ll)

    rbind(bydirection_momm_vector_pl, bydirection_momm_vector_ll) -> bydirection_tibble

  })
  bydirection_master <- reactive({
    print("bydirection_master")
    bydirection_winddata_mean_az() %>%
      left_join(left_join(bydirection_predicted_power_law(),
                          bydirection_predicted_log_law()))
  })
  max_height_sensor_name_optimal_table_rec <- reactive({
    print("max_height_sensor_name_optimal_table_rec")
    optimal_heights_rec() %>%
      pull(nearest_override_sensor_heights) %>%
      max() -> max_height_optimal_table

    optimal_heights_rec()  %>%
      filter(nearest_override_sensor_heights == max_height_optimal_table) %>%
      slice(1) %>%
      pull(nearest_override_sensor_heights_colname)
  })

  alpha_count_below_0_direction<- reactive({
    ts_master() %>%
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          WD %>% is.na() ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>%
      filter(direction %in% c(direction_threshold_rec() %>% as.character())) %>%
      group_by(direction) %>%
      arrange(direction) %>% filter(ts_alpha_pl <as.numeric( vals$alpha[1])) %>%
      summarise(alpha_count_below_0 = n(), .groups = 'drop')->result_below_0
    if (nrow(result_below_0) == 0) {
      result_below_0 <- tibble(direction = direction_threshold_rec()%>% as.character(), alpha_count_below_0 = 0)
    }
    result_below_0

  })
  
  alpha_count_below_0_hour<-reactive({
    ts_master() %>%
      mutate(hour = date_time %>% hour()) %>%
      dplyr::select(-c(date_time,time_window_id)) %>%
      filter(hour %in% c(hour_threshold_rec() %>% as.character())) %>%
      group_by(hour) %>%
      filter(ts_alpha_pl < as.numeric(vals$alpha[1])) %>%
      summarise(alpha_count_below_0 = n(), .groups = 'drop') ->result_below_0

    if (nrow(result_below_0) == 0) {
      result_below_0 <- tibble(hour = hour_threshold_rec()%>% as.character(), alpha_count_below_0 = 0)
    }
    result_below_0

  })


  alpha_count_over_0.3_hour <- reactive({
    print("alpha_count_over_0.3")
    ts_master() %>%
      mutate(hour = date_time %>% hour())  %>%
      filter(hour %in% c(hour_threshold_rec() %>% as.character())) %>%
      group_by(hour)  %>%
      filter(ts_alpha_pl >as.numeric(vals$alpha[2])) %>%
      summarise(alpha_count_over_0.3 = n(), .groups = 'drop')->result_over_3

    if (nrow(result_over_3) == 0) {
      result_over_3 <- tibble(hour = hour_threshold_rec()%>% as.numeric(), alpha_count_over_0.3 = 0)
    }
    result_over_3
  })

  alpha_count_over_0.3_direction<- reactive({
    ts_master() %>%
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          WD %>% is.na() ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>%
      group_by(direction) %>%
      arrange(direction) %>% filter(ts_alpha_pl >as.numeric(vals$alpha[2])) %>%
      summarise(alpha_count_over_0.3 = n(), .groups = 'drop')->result_over_3



    if (nrow(result_over_3) == 0) {
      result_over_3 <- tibble(direction = direction_threshold_rec()%>% as.character(), alpha_count_over_0.3 = 0)
    }
    result_over_3

  })


  alpha_Table_Direction<-reactive({

    print("alpha_table")
    
    # receiver_email <- "vishal@sirpi.io"
    # get_prsid <- 173
    # na_type <- "without"
    # comb_selected<-"82_85"
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "alpha_count_below_0_direction.parquet")
    alpha_count_below_0_direction <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "alpha_count_over_0.3_direction.parquet")
    alpha_count_over_0.3_direction <- read_parquet(file_path)
    
    alpha_count_below_0_direction -> alpha_count_below_0
    alpha_count_over_0.3_direction -> alpha_count_over_0.3


    if(nrow(alpha_count_over_0.3) < nrow(alpha_count_below_0)){
      left_join(alpha_count_below_0,alpha_count_over_0.3) %>%
        rename(Direction=direction) %>% rename("Alpha Count Over 0.3"=alpha_count_over_0.3,
                                               "Alpha Count Below 0"=alpha_count_below_0) -> org_alpha_table
    } else {
      left_join(alpha_count_over_0.3,alpha_count_below_0) %>%
        rename(Direction=direction) %>% rename("Alpha Count Over 0.3"=alpha_count_over_0.3,
                                               "Alpha Count Below 0"=alpha_count_below_0) -> org_alpha_table
    }
    org_alpha_table <- org_alpha_table %>%
      mutate(across(everything(), ~replace(., is.na(.), 0)))
    if (nrow(org_alpha_table)==0){
      return(org_alpha_table)
    }
    else {
      transpose_alpha_table = org_alpha_table
      transpose_alpha_table1 = t(transpose_alpha_table)
      transpose_alpha_table2 = data.frame(transpose_alpha_table1)
      colnames(transpose_alpha_table2) = transpose_alpha_table$Direction
      transpose_alpha_table2 -> transpose_alpha_table2
      transpose_alpha_table2[!rownames(transpose_alpha_table2) %in% c("Month"),] -> transpose_alpha_table3
      transpose_alpha_table3 <-as.data.frame(transpose_alpha_table3)
      colnames(transpose_alpha_table3) <- transpose_alpha_table$Direction
      # rowname_column <- c("Alpha Count Below 0", "Alpha Count Over 0.3")
      print("running")

      transpose_alpha_table3 %>%
        rownames_to_column(var = 'X1') -> transpose_alpha_table3

      print("No Corner Case")
      # add_column(transpose_alpha_table3, X1 = rowname_column, .before = colnames(transpose_alpha_table3)[1]) -> transpose_alpha_table3
      data.frame(transpose_alpha_table3) -> transpose_alpha_table3
      return(transpose_alpha_table3)
    }
  })


  # timeseries reactives ======
  winddata_mean <- reactive({

    print("winddata_mean start")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var

    data_from_cron_winddata_mean0 %>%
      colnames() -> wscols

    wscols %>%
      enframe() %>%
      filter(value %in% windsensor_input) -> check_data
    if(nrow(check_data) == length(windsensor_input)){

      data_from_cron_winddata_mean0 %>%
        dplyr::select(c(date_time,
                        all_of(windsensor_input),contains("wd"))) -> df


      if(input$drop_na_check == T){
        df %>%
          drop_na(-c(contains("wd"))) -> df
      }


      df %>%
        arrange(date_time) %>%
        mutate(time_window_id = row_number()) %>%
        rename("WD" = all_of(starts_with("wd"))) -> wsmean
    } else {
      tibble() -> wsmean
    }
    print("winddata_mean end")
    wsmean

  })
  winddata_mean_ts <- reactive({
    print("winddata_mean_ts")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)

    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var
    
    data_from_cron_winddata_mean0 %>%
      colnames() -> wscols

    wscols %>%
      enframe() %>%
      filter(value %in% windsensor_input) -> check_data
    if(nrow(check_data) == length(windsensor_input)){
      data_from_cron_winddata_mean0 %>%
        dplyr::select(c(date_time,
                        all_of(windsensor_input),contains("wd"))) %>%
        arrange(date_time) %>%
        mutate(time_window_id = row_number()) %>%
        rename("WD" = all_of(starts_with("wd"))) -> wsmean
    } else {
      tibble() -> wsmean
    }
    print("winddata_mean end")
    wsmean

  })
  ts_alpha_z0 <- reactive({
    print("ts_alpha_z0")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab","Update_to_WV/",na_type,comb_selected)
    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_ts_alpha_z0_cron.parquet")
    data_from_cron_ts_alpha_z0_cron <- read_parquet(file_path)
    
    get_prsid() -> get_prsid
    windvista_con() -> con
    
    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
    
    input.alpha <- alpha_num_db
    input.z0 <- z0_num_db
    
    data_from_cron_ts_alpha_z0_cron %>%
      mutate(
        ts_alpha_pl_capped = case_when(
          ts_alpha_pl < input.alpha[1] ~ input.alpha[1],
          ts_alpha_pl > input.alpha[2] ~ input.alpha[2],
          TRUE ~ ts_alpha_pl
        ),
        ts_z0_ll_capped = case_when(
          ts_z0_ll < input.z0[1] ~ input.z0[1],
          ts_z0_ll > input.z0[2] ~ input.z0[2],
          TRUE ~ ts_z0_ll
        ),
        ts_u_star = 0.4 * ts_slope_ll,
        time_window_id = row_number()
      ) -> ts_alpha_z0
    # End ts_alpha_z0 ----
    print("time stamp ended =============== ")
    ts_alpha_z0
  })
  ts_winddata_mean_az <- reactive({
    print("ts_winddata_mean_az")

    winddata_mean_ts() %>%
      left_join(ts_alpha_z0(), by = "date_time") %>%
      mutate(ts = n() %>% as.numeric())
  })
  ts_predicted_power_law <- reactive({
    print("ts_predicted_power_law")
    new_heights() %>%
      map_dfc(predict_ts_ws, ts_winddata_mean_az(), optimal_heights_rec()) %>%
      as_tibble()

  })

  ts_predicted_log_law <- reactive({

    print("ts_predicted_log_law")
    new_heights() %>%
      map_dfc(add_col_to_df_log_law,
              ts_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "ts_z0_ll_capped")
  })

  ts_master <- reactive({
    print("ts_master")
    ts_winddata_mean_az() %>%
      cbind(ts_predicted_power_law(),ts_predicted_log_law() ) %>%
      mutate(time_window_id = row_number())
  })

  # By month reactives =====

  winddata_mean_bymonth <- reactive({
    print("winddata_mean_bymonth")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var    
    
    req(winddata_mean()) %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      dplyr::select(-c(date_time,time_window_id)) %>%
      group_by(month) %>%
      summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input),
                                                        mean, na.rm = TRUE), .groups = 'drop') %>%
      mutate(time_window_id = row_number())
  })
  ws_bymonth <- reactive({
    print("ws_bymonth")

    winddata_mean_bymonth() %>%
      pivot_longer(-c(ts,month,time_window_id),
                   names_to = "sensor",
                   values_to = "ws") %>%
      separate(sensor,
               into = c("c1","ht","stat","m","s"),
               sep = "_",
               convert = TRUE) %>%
      dplyr::select(-c(c1,stat,m,s)) %>%
      filter(ws > 0) %>%
      mutate(x = log(ht),
             yp = log(ws))
  })
  bymonth_alpha_z0 <- reactive({
    print("bymonth_alpha_z0")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab","Update_to_WV/",na_type,comb_selected)
    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_by_month_from_cron.parquet")
    data_from_cron_by_month_from_cron <- read_parquet(file_path)
    
    get_prsid() -> get_prsid
    windvista_con() -> con
    
    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
    
    input.alpha <- alpha_num_db
    input.z0 <- z0_num_db
    
    data_from_cron_by_month_from_cron %>%
      mutate(
        bymonth_alpha_pl_capped = case_when(
          bymonth_alpha_pl < input.alpha[1] ~ input.alpha[1],
          bymonth_alpha_pl > input.alpha[2] ~ input.alpha[2],
          TRUE ~ bymonth_alpha_pl
        ),
        bymonth_z0_ll_capped = case_when(
          bymonth_z0_ll < input.z0[1] ~ input.z0[1],
          bymonth_z0_ll > input.z0[2] ~ input.z0[2],
          TRUE ~ bymonth_z0_ll
        )
      ) -> df

    if(!"time_window_id" %in% names(df)) {
      df <- df %>%
        mutate(time_window_id = row_number())
    }

    df
  })
  month_threshold_rec <- reactive({
    print("month threshold")

    data_from_cron()$winddata_mean0 %>%
      colnames() -> wscols
    wscols %>%
      enframe() %>%
      filter(value %in% windsensor_input()) -> check_data
    if(nrow(check_data) == length(windsensor_input())){
      data_from_cron()$winddata_mean0 %>%
        dplyr::select(c(date_time,
                        all_of(windsensor_input()),contains("wd")))  -> df

      if(input$drop_na_check == T){
        print("yellow")
        df %>%
          drop_na(-c(contains("wd"))) -> df
      }

      df %>%
        get_month_threshold_table(windsensor_input())%>%
        get_month_threshold(0) %>% select(month)-> with_cap
      data_from_cron()$winddata_mean0 %>%
        get_month_threshold_table(windsensor_input())%>%
        get_month_threshold(0) %>% select(month)->without_cap
      inner_join(with_cap,without_cap,by=c("month"="month")) %>% pull(month) %>% as.vector()
    } else {
      NA
    }
  })
  bymonth_winddata_mean_az <- reactive({
    print("bymonth_winddata_mean_az")
    winddata_mean_bymonth() %>%
      left_join(bymonth_alpha_z0(),
                by = "time_window_id")
  })
  bymonth_predicted_power_law <- reactive({
    print("bymonth_predicted_power_law")

    new_heights() %>%
      map_dfc(add_col_to_df,
              bymonth_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bymonth_alpha_pl") %>%
      mutate(time_window_id = row_number())
  })

  bymonth_ts_predicted_power_law <- reactive({
    print("bymonth_ts_predicted_power_law")
    new_heights() %>%
      map_dfc(predict_month_ws, data_from_cron()$winddata_mean0,  bymonth_winddata_mean_az() %>%
                dplyr::select(month, bymonth_alpha_pl), optimal_heights_rec())
  })

  bymonth_ts_predicted_log_law <- reactive({
    print("bymonth_ts_predicted_log_law")
    new_heights() %>%
      map_dfc(predict_month_ws_log_law, data_from_cron()$winddata_mean0,  bymonth_winddata_mean_az() %>%
                dplyr::select(month, bymonth_z0_ll), optimal_heights_rec())
  })

  bymonth_predicted_log_law <- reactive({

    print("bymonth_predicted_log_law")
    new_heights() %>%
      map_dfc(add_col_to_df_log_law,
              bymonth_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bymonth_z0_ll") %>%
      mutate(time_window_id = row_number())
  })

  bymonth_master  <- reactive({
    print("bymonth_master")

    bymonth_winddata_mean_az() %>%
      left_join(left_join(bymonth_predicted_power_law(),
                          bymonth_predicted_log_law()))

  })

  bymonth_predicted_power_law_transposed <- reactive({
    print("bymonth_predicted_power_law_transposed")
    bymonth_predicted_power_law() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_pl") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })

  bymonth_predicted_log_law_transposed <- reactive({
    print("bymonth_predicted_log_law_transposed")
    bymonth_predicted_log_law() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_ll") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })

  bymonth_predicted_transposed <- reactive({
    print("bymonth_predicted_transposed")

    bymonth_predicted_power_law_transposed() %>%
      left_join(bymonth_predicted_log_law_transposed(),
                by = c("height", "time_window_id")) %>%
      dplyr::select(height,time_window_id,
                    predicted_wind_speeds_pl,predicted_wind_speeds_ll) %>%
      pivot_longer(-c(height,time_window_id),
                   names_to = "law",values_to = "ws")
  })

  bymonth_predicted_power_law_ml <- reactive({
    print("bymonth_predicted_power_law_ml")
    heights_rec() %>%
      map_dfc(add_col_to_df,
              bymonth_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bymonth_alpha_pl_capped") %>%
      mutate(time_window_id = row_number())
  })

  bymonth_predicted_log_law_ml <- reactive({
    print("bymonth_predicted_log_law_ml")
    heights_rec() %>%
      map_dfc(add_col_to_df_log_law,
              bymonth_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bymonth_z0_ll_capped") %>%
      mutate(time_window_id = row_number())
  })

  bymonth_predicted_power_law_transposed_ml <- reactive({
    print("bymonth_predicted_power_law_transposed_ml")
    bymonth_predicted_power_law_ml() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_pl") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })


  bymonth_predicted_log_law_transposed_ml <- reactive({
    print("bymonth_predicted_log_law_transposed_ml")
    bymonth_predicted_log_law_ml() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_ll") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })


  bymonth_predicted_transposed_ml <- reactive({
    print("bymonth_predicted_transposed_ml")
    bymonth_predicted_power_law_transposed_ml() %>%
      left_join(bymonth_predicted_log_law_transposed_ml(),
                by = c("height", "time_window_id")) %>%
      select(height,time_window_id,
             predicted_wind_speeds_pl,
             predicted_wind_speeds_ll) %>%
      pivot_longer(-c(height,time_window_id),
                   names_to = "law",
                   values_to = "ws")
  })

  bymonth_momm <-  reactive({


    # list(bymonth_winddata_mean_az(),
    #      winddata_mean_download_tsv_2(),
    #      new_heights(),
    #      optimal_heights_rec())->mylist_super

    bymonth_winddata_mean_az()  %>%
      select(c(ts,month,bymonth_alpha_pl))->monthz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(time_window_id= row_number())  -> timeseries_bymonth

    timeseries_bymonth %>%
      left_join(monthz, by="month") ->timeseries_bymonth_all





    #get_tab_alldata_power_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
    vector_momm_pl = c()
    vector_mean_pl = c()
    new_heights()->target_heights

    for(i in 1:length(target_heights)){

      target_heights[i] %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_bymonth_all,
                target_heights[i] %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                target_heights[i] %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "bymonth_alpha_pl") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bymonth1

      timeseries_bymonth_all %>%
        left_join(predicted_windspeed_bymonth1, by="time_window_id") -> data_for_momm_bymonth

      data_for_momm_bymonth %>%
        select(contains(paste0("ws_pl_",target_heights[i],"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T)->simple_mean_bymonth
      vector_mean_pl <- c(vector_mean_pl, simple_mean_bymonth)

      get_tab_alldata_power_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
      get_method_momm(tab_alldata_bymonth) -> bymonth_momm
      vector_momm_pl <- c(vector_momm_pl, bymonth_momm)
    }




    bymonth_momm_vector_pl = tibble("Law" = "power",
                                    "Height [M]" = new_heights(),
                                    "Windspeed [m/s]" = vector_mean_pl,
                                    "MoMM [m/s]" = vector_momm_pl)
    #get_method_momm(tab_alldata_bymonth) -> bymonth_momm



    bymonth_winddata_mean_az()  %>%
      select(c(ts,month,bymonth_z0_ll))->monthz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(time_window_id= row_number())  -> timeseries_bymonth

    timeseries_bymonth %>%
      left_join(monthz, by="month") ->timeseries_bymonth_all




    #get_tab_alldata_log_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth
    vector_momm_ll = c()
    vector_mean_ll = c()
    new_heights()->target_heights
    for(i in 1:length(target_heights)){

      target_heights[i] %>%
        as.numeric() %>%
        map_dfc(add_col_to_df_log_law,
                timeseries_bymonth_all,
                target_heights[i] %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                target_heights[i] %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "bymonth_z0_ll") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bymonth

      timeseries_bymonth_all %>%
        left_join(predicted_windspeed_bymonth, by="time_window_id") -> data_for_momm_bymonth

      data_for_momm_bymonth %>%
        select(contains(paste0("ws_ll_",target_heights[i],"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T)->simple_mean_bymonth
      vector_mean_ll <- c(vector_mean_ll, simple_mean_bymonth)

      get_tab_alldata_log_law(data_for_momm_bymonth, target_heights[i]) -> tab_alldata_bymonth
      get_method_momm(tab_alldata_bymonth) -> bymonth_momm
      vector_momm_ll <- c(vector_momm_ll, bymonth_momm)
    }




    bymonth_momm_vector_ll = tibble("Law" = "log",
                                    "Height [M]" = new_heights(),
                                    "Windspeed [m/s]" = vector_mean_ll,
                                    "MoMM [m/s]" = vector_momm_ll)

    rbind(bymonth_momm_vector_pl, bymonth_momm_vector_ll) -> bymonth_momm_tibble



  })

  bymonth_master_filtered <- reactive({
    print("bymonth_master_filtered")
    bymonth_master() %>%
      filter(month %in% c(month_threshold_rec() %>% as.character())) %>%
      select(month,bymonth_alpha_pl_capped,
             bymonth_z0_ll_capped) %>%
      mutate_if(is.numeric,round,3) %>%
      filter(bymonth_alpha_pl_capped<0) %>% as.data.frame()
  })

  alpha_count_over_0.3 <- reactive({
    print("alpha_count_over_0.3")
    ts_master() %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      filter(month %in% c(month_threshold_rec() %>% as.character())) %>%
      group_by(month)  %>% filter(ts_alpha_pl >as.numeric(vals$alpha[2])) %>%
      summarise(alpha_count_over_0.3 = n(), .groups = 'drop')->result_below_3
    if (nrow(result_below_3) == 0) {
      result_below_3 <- tibble(month = month_threshold_rec() %>% as.character(), alpha_count_over_0.3 = 0)
    }
    result_below_3
  })

  alpha_count_below_0 <- reactive({
    print("alpha_count_below_0")
    ts_master() %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      filter(month %in% c(month_threshold_rec() %>% as.character())) %>%
      group_by(month)  %>% filter(ts_alpha_pl <as.numeric(vals$alpha[1])) %>%
      summarise(alpha_count_below_0 = n(), .groups = 'drop')->result_below_0
    if (nrow(result_below_0) == 0) {
      result_below_0 <- tibble(month = month_threshold_rec() %>% as.character(), alpha_count_below_0 = 0)
    }
    result_below_0
  })
  alpha_table <- reactive({
    print("alpha_table")
    alpha_count_below_0() -> alpha_count_below_0
    alpha_count_over_0.3() -> alpha_count_over_0.3
    if(nrow(alpha_count_over_0.3) < nrow(alpha_count_below_0)){
      left_join(alpha_count_below_0,alpha_count_over_0.3) %>%
        rename(Month=month) %>% rename("Alpha Count Over 0.3"=alpha_count_over_0.3,
                                       "Alpha Count Below 0"=alpha_count_below_0) -> org_alpha_table
    } else {
      left_join(alpha_count_over_0.3,alpha_count_below_0) %>%
        rename(Month=month) %>% rename("Alpha Count Over 0.3"=alpha_count_over_0.3,
                                       "Alpha Count Below 0"=alpha_count_below_0) -> org_alpha_table
    }
    org_alpha_table <- org_alpha_table %>%
      mutate(across(everything(), ~replace(., is.na(.), 0)))
    if (nrow(org_alpha_table)==0){
      return(org_alpha_table)
    }
    else {
      transpose_alpha_table = org_alpha_table
      transpose_alpha_table1 = t(transpose_alpha_table)
      transpose_alpha_table2 = data.frame(transpose_alpha_table1)
      colnames(transpose_alpha_table2) = transpose_alpha_table$Month
      transpose_alpha_table2 -> transpose_alpha_table2
      transpose_alpha_table2[!rownames(transpose_alpha_table2) %in% c("Month"),] -> transpose_alpha_table3
      transpose_alpha_table3 <-as.data.frame(transpose_alpha_table3)
      colnames(transpose_alpha_table3) <- transpose_alpha_table$Month
      # rowname_column <- c("Alpha Count Below 0", "Alpha Count Over 0.3")
      print("running")

      transpose_alpha_table3 %>%
        rownames_to_column(var = 'X1') -> transpose_alpha_table3

      print("No Corner Case")
      # add_column(transpose_alpha_table3, X1 = rowname_column, .before = colnames(transpose_alpha_table3)[1]) -> transpose_alpha_table3
      data.frame(transpose_alpha_table3) -> transpose_alpha_table3
      return(transpose_alpha_table3)
    }
  })



  # by hour reactive =======

  byhour_alpha_z0 <- reactive({
    print("byhour_alpha_z0")
    
    get_prsid() -> get_prsid
    windvista_con() -> con
    
    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))

    alpha_num_db -> input.alpha
    z0_num_db -> input.z0
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab","Update_to_WV/",na_type,comb_selected)
    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_by_hour_cron_data.parquet")
    data_from_cron_by_hour_cron_data <- read_parquet(file_path)

    data_from_cron_by_hour_cron_data %>%
      mutate(
        byhour_alpha_pl_capped = case_when(
          byhour_alpha_pl < input.alpha[1] ~ input.alpha[1],
          byhour_alpha_pl > input.alpha[2] ~ input.alpha[2],
          TRUE ~ byhour_alpha_pl
        ),
        byhour_z0_ll_capped = case_when(
          byhour_z0_ll < input.z0[1] ~ input.z0[1],
          byhour_z0_ll > input.z0[2] ~ input.z0[2],
          TRUE ~ byhour_z0_ll
        ),
        time_window_id = row_number()
      )
  })
  ws_byhour <- reactive({
    print("ws_byhour")
    winddata_mean_byhour() %>%
      pivot_longer(-c(ts,hour,time_window_id),
                   names_to = "sensor",
                   values_to = "ws") %>%
      separate(sensor,
               into = c("c1","ht","stat","m","s"),
               sep = "_",
               convert = TRUE) %>%
      dplyr::select(-c(c1,stat,m,s)) %>%
      filter(ws > 0) %>%
      mutate(x = log(ht),
             yp = log(ws))
  })
  winddata_mean_byhour <- reactive({
    print("winddata_mean_byhour")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var
    
    req(winddata_mean()) %>%
      select(-contains("WD")) %>%
      mutate(hour = date_time %>% hour()) %>%
      dplyr::select(-c(date_time,time_window_id)) %>%
      group_by(hour) %>%
      summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input), mean, na.rm = TRUE), .groups = 'drop') %>%      mutate(time_window_id = row_number())

  })
  byhour_predicted_transposed_ml <- reactive({
    print("byhour_predicted_transposed_ml")
    byhour_predicted_power_law_transposed_ml() %>%
      left_join(byhour_predicted_log_law_transposed_ml(),
                by = c("height", "time_window_id")) %>%
      select(height,time_window_id,
             predicted_wind_speeds_pl,
             predicted_wind_speeds_ll) %>%
      pivot_longer(-c("height","time_window_id"),
                   names_to = "law",
                   values_to = "ws")
  })
  byhour_predicted_power_law_transposed_ml <- reactive({
    print("byhour_predicted_power_law_transposed_ml")
    byhour_predicted_power_law_ml() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_pl") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })
  byhour_predicted_power_law_ml <- reactive({
    print("byhour_predicted_power_law_ml")
    heights_rec() %>%
      map_dfc(add_col_to_df,
              byhour_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "byhour_alpha_pl_capped") %>%
      mutate(time_window_id = row_number())
  })
  byhour_predicted_log_law_transposed_ml <- reactive({
    print("byhour_predicted_log_law_transposed_ml")
    byhour_predicted_log_law_ml() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_ll") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })
  byhour_predicted_log_law_ml <- reactive({
    print("byhour_predicted_log_law_ml")
    heights_rec() %>%
      map_dfc(add_col_to_df_log_law,
              byhour_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "byhour_z0_ll_capped") %>%
      mutate(time_window_id = row_number())
  })
  byhour_predicted_log_law <- reactive({
    print("byhour_predicted_log_law")
    new_heights() %>%
      map_dfc(add_col_to_df_log_law,
              byhour_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "byhour_z0_ll") %>%
      mutate(time_window_id = row_number())
  })
  byhour_predicted_transposed <- reactive({
    print("byhour_predicted_transposed")
    byhour_predicted_power_law_transposed() %>%
      left_join(byhour_predicted_log_law_transposed(),
                by = c("height", "time_window_id")) %>%
      select(height,time_window_id,
             predicted_wind_speeds_pl,
             predicted_wind_speeds_ll) %>%
      pivot_longer(-c("height","time_window_id"),
                   names_to = "law",
                   values_to = "ws")
  })
  byhour_predicted_power_law_transposed <- reactive({
    print("byhour_predicted_power_law_transposed")
    byhour_predicted_power_law() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_pl") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })
  byhour_predicted_log_law_transposed <- reactive({
    print("byhour_predicted_log_law_transposed")
    byhour_predicted_log_law() %>%
      pivot_longer(-time_window_id,
                   names_to = "synthetic_sensors",
                   values_to = "predicted_wind_speeds_ll") %>%
      mutate(height = synthetic_sensors %>%
               parse_number())
  })
  byhour_predicted_power_law <- reactive({
    print("byhour_predicted_power_law")
    new_heights() %>%
      map_dfc(add_col_to_df,
              byhour_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "byhour_alpha_pl") %>%
      mutate(time_window_id = row_number())
  })
  byhour_winddata_mean_az <- reactive({
    print("byhour_winddata_mean_az")
    winddata_mean_byhour() %>%
      left_join(byhour_alpha_z0(),
                by = "time_window_id")
  })
  existing_sensor_heights <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)
    
    data_from_cron_winddata_mean0 %>%
      select(starts_with("ws")) %>%
      colnames() %>%
      enframe(name = NULL, value = "sensor") %>%
      separate(sensor, into = c("ws", "height"), sep = "_") %>%
      mutate(height = height %>% parse_number()) %>% pull(height)
  })
  new_heights_timestamp <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)

    file_path <- file.path(dir_path, "new_heights_str.parquet")
    new_heights <- read_parquet(file_path)
    input_select_height <- new_heights$new_heights_str
    
    print("new_heights")
    existing_sensor_heights() -> list1
    c(40, 60, 80, 100, 120, 130, 140, 150, 160, 180) -> list2
    #removing ht from default heights if it's present in input file.
    list2 <- list2[!list2 %in% list1]

    if(is.null(input_select_height)){

      NA
    }else{
      TRUE -> height_selected
      c(input_select_height %>% as.numeric(),list2) %>% unique()
    }
  })
  optimal_heights_rec_timestamp <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var

    print("optimal_heights_rec")
    tibble(input_heights = new_heights_timestamp(),
           nearest_sensor_heights = new_heights_timestamp() %>%
             map_dbl(get_nearest_height_val,
                     windsensor_input %>%
                       parse_number()),
           nearest_override_sensor_heights = new_heights_timestamp() %>%
             map_dbl(get_nearest_height_val,
                     req(hts_for_computation_reactive()) %>% as.numeric())) -> df

    data_from_cron_winddata_mean0 %>%
      dplyr::select(starts_with("ws")) %>%
      colnames() %>%
      get_ws_for_all_ht() %>%
      enframe() %>%
      rename(nearest_override_sensor_heights_colname = value) %>%
      mutate(nearest_sensor_heights = nearest_override_sensor_heights_colname %>% parse_number()) %>%
      group_by(nearest_sensor_heights) %>%
      mutate(count = n()) %>%
      mutate(l1 = (count == 1)) %>%
      mutate(l2 =  nearest_override_sensor_heights_colname %>% str_detect("_a_|_b_|_c_|_d_|_e_|_n_|_s_|_l_|_syn_|_ne_|_sd_|_nw_|_se_|_sw_|_e_|_w_|_nne_|_nnw_|_sse_|_ssw_|_ene_|_ese_|_wsw_|_wnw_")) %>%
      filter(l1 == T | l2 == F) %>%
      ungroup() %>%
      mutate(l3 = nearest_override_sensor_heights_colname %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>%
      filter(l3 == F) %>%
      filter(nearest_sensor_heights %in% df$nearest_sensor_heights) %>%
      dplyr::select("nearest_sensor_heights","nearest_override_sensor_heights_colname") -> new_col_df

    left_join(df,new_col_df,by = "nearest_sensor_heights") ->ohr
  })
  ts_predicted_power_law_timestamp <- reactive({
    print("ts_predicted_power_law")
    new_heights_timestamp() %>%
      map_dfc(predict_ts_ws, ts_winddata_mean_az(), optimal_heights_rec_timestamp()) %>%
      as_tibble()

  })
  momm_method_timestamp <- reactive({
    print("momm_method")
    ts_winddata_mean_az()  %>%
      cbind(ts_predicted_power_law_timestamp()) %>%
      mutate(time_window_id = row_number()) -> data_for_momm_ts

    data_for_momm_ts %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_ts

    get_tab_alldata_power_law(data_for_momm_ts, req(input$summary_ht)) -> tab_alldata

    get_method_momm(tab_alldata) -> timestamp_momm

    constant_winddata_mean_az() %>%
      select(c(ts,constant_alpha_pl,time_window_id)) -> constantz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(time_window_id= row_number())  -> timeseries_constant

    timeseries_constant %>%
      mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
      mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all

    new_heights_timestamp() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_constant_all,
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()),
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                parse_number(),
              "constant_alpha_pl") %>%
      mutate(time_window_id = row_number()) -> predicted_windspeed_constant1


    timeseries_constant_all %>%
      left_join(predicted_windspeed_constant1, by="time_window_id") -> data_for_momm_constant

    data_for_momm_constant %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht) ,"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_constant

    get_tab_alldata_power_law(data_for_momm_constant, req(input$summary_ht)) -> tab_alldata_constant

    get_method_momm(tab_alldata_constant) -> constant_momm
    bymonth_winddata_mean_az()  %>%
      select(c(ts,month,bymonth_alpha_pl))->monthz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(time_window_id= row_number())  -> timeseries_bymonth

    timeseries_bymonth %>%
      left_join(monthz, by="month") ->timeseries_bymonth_all

    new_heights_timestamp() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_bymonth_all,
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()),
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                parse_number(),
              "bymonth_alpha_pl") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_bymonth1

    timeseries_bymonth_all %>%
      left_join(predicted_windspeed_bymonth1, by="time_window_id") -> data_for_momm_bymonth

    data_for_momm_bymonth %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T)->simple_mean_bymonth

    get_tab_alldata_power_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth

    get_method_momm(tab_alldata_bymonth) -> bymonth_momm
    byhour_winddata_mean_az() %>%
      select(c(ts,hour,byhour_alpha_pl))->hourz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(hour = date_time %>% hour()) -> timeseries_byhour

    timeseries_byhour %>%
      left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all

    new_heights_timestamp() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_byhour_all,
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()),
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                parse_number(),
              "byhour_alpha_pl") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_byhour1


    timeseries_byhour_all %>%
      left_join(predicted_windspeed_byhour1, by="time_window_id") %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) -> data_for_momm_byhour

    data_for_momm_byhour %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht) %>% as.numeric(),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_byhour

    get_tab_alldata_power_law(data_for_momm_byhour, req(input$summary_ht)) -> tab_alldata_byhour

    get_method_momm(tab_alldata_byhour) -> byhour_momm
    by_month_hour_winddata_mean_az() %>%
      select(c(ts,hour,month,by_month_hour_alpha_pl)) -> month_hourz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(hour = date_time %>%
               hour()) %>%
      mutate(time_window_id= row_number())  -> timeseries_byhour

    timeseries_byhour %>%
      left_join(month_hourz, by=c("month","hour")) -> timeseries_byhour_all

    new_heights_timestamp() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_byhour_all,
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()),
              new_heights_timestamp() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                parse_number(),
              "by_month_hour_alpha_pl") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_by_month_hour1

    timeseries_byhour_all %>%
      left_join(predicted_windspeed_by_month_hour1, by="time_window_id") -> data_for_momm_by_month_hour

    data_for_momm_by_month_hour %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_bymonthhour

    get_tab_alldata_power_law(data_for_momm_by_month_hour, req(input$summary_ht)) -> tab_alldata_bymonthhour

    get_method_momm(tab_alldata_bymonthhour) -> bymonthhour_momm

    if(nrow(req(wdcheck())) != 0){
      bydirection_winddata_mean_az() %>%
        select(c(ts,direction,bydirection_alpha_pl)) -> directionz

      winddata_mean_download_tsv_2() %>%
        dplyr::select(-time_window_id) %>%
        rename("WD" = all_of(starts_with("WD"))) %>%
        mutate(
          direction = case_when(
            WD >= 0 & WD < 11.25 ~ "N",
            WD >= 11.25 & WD < 33.75 ~ "NNE",
            WD >= 33.75 & WD < 56.25 ~ "NE",
            WD >= 56.25 & WD < 78.75 ~ "ENE",
            WD >= 78.75 & WD < 101.25 ~ "E",
            WD >= 101.25 & WD < 123.75 ~ "ESE",
            WD >= 123.75 & WD < 146.25 ~ "SE",
            WD >= 146.25 & WD < 168.75 ~ "SSE",
            WD >= 168.75 & WD < 191.25 ~ "S",
            WD >= 191.25 & WD < 213.75 ~ "SSW",
            WD >= 213.75 & WD < 236.25 ~ "SW",
            WD >= 236.25 & WD < 258.75 ~ "WSW",
            WD >= 258.75 & WD < 281.25 ~ "W",
            WD >= 281.25 & WD < 303.75 ~ "WNW",
            WD >= 303.75 & WD < 326.25 ~ "NW",
            WD >= 326.25 & WD < 348.75 ~ "NNW",
            WD >= 348.75 & WD <= 360 ~ "N",
            WD %>% is.na() ~ "NA",
            TRUE     ~ "NA"
          )
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection

      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all

      new_heights_timestamp() %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_bydirection_all,
                new_heights_timestamp() %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec_timestamp()),
                new_heights_timestamp() %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                  parse_number(),
                "bydirection_alpha_pl") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bydirection1

      timeseries_bydirection_all %>%
        left_join(predicted_windspeed_bydirection1, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_bydirection

      data_for_momm_bydirection %>%
        select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_bydirection

      get_tab_alldata_power_law(data_for_momm_bydirection, req(input$summary_ht)) -> tab_alldata_bydirection

      get_method_momm(tab_alldata_bydirection) -> bydirection_momm

    } else {
      tibble() -> predicted_windspeed_bydirection1
      NA -> bydirection_momm
    }
    constant_winddata_mean_az() %>%
      select(c(ts,constant_z0_ll,time_window_id)) -> constantz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(time_window_id= row_number())  -> timeseries_constant

    timeseries_constant %>%
      mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
      mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all

    new_heights_timestamp() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df_log_law,
              timeseries_constant_all,
              new_heights_timestamp() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()),
              new_heights_timestamp() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                parse_number(),
              "constant_z0_ll") %>%
      mutate(time_window_id = row_number()) -> predicted_windspeed_constant

    timeseries_constant_all %>%
      left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant

    data_for_momm_constant %>%
      select(contains(paste0("ws_ll_",req(input$summary_ht) ,"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_constant

    get_tab_alldata_log_law(data_for_momm_constant, req(input$summary_ht)) -> tab_alldata_constant

    get_method_momm(tab_alldata_constant) -> constant_momm_ll

    bymonth_winddata_mean_az()  %>%
      select(c(ts,month,bymonth_z0_ll))->monthz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(time_window_id= row_number())  -> timeseries_bymonth

    timeseries_bymonth %>%
      left_join(monthz, by="month") ->timeseries_bymonth_all

    new_heights_timestamp() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df_log_law,
              timeseries_bymonth_all,
              new_heights_timestamp() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()),
              new_heights_timestamp() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                parse_number(),
              "bymonth_z0_ll") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_bymonth

    timeseries_bymonth_all %>%
      left_join(predicted_windspeed_bymonth, by="time_window_id") -> data_for_momm_bymonth

    data_for_momm_bymonth %>%
      select(contains(paste0("ws_ll_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T)->simple_mean_bymonth

    get_tab_alldata_log_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth

    get_method_momm(tab_alldata_bymonth) -> bymonth_momm_ll
    byhour_winddata_mean_az() %>%
      select(c(ts,hour,byhour_z0_ll))->hourz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(hour = date_time %>% hour()) -> timeseries_byhour

    timeseries_byhour %>%
      left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all

    new_heights_timestamp() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df_log_law,
              timeseries_byhour_all,
              new_heights_timestamp() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()),
              new_heights_timestamp() %>%
                lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                parse_number(),
              "byhour_z0_ll") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_byhour

    timeseries_byhour_all %>%
      left_join(predicted_windspeed_byhour, by="time_window_id") %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) -> data_for_momm_byhour

    data_for_momm_byhour %>%
      select(contains(paste0("ws_ll_",req(input$summary_ht) %>% as.numeric(),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_byhour

    get_tab_alldata_log_law(data_for_momm_byhour, req(input$summary_ht)) -> tab_alldata_byhour

    get_method_momm(tab_alldata_byhour) -> byhour_momm_ll

    if(nrow(req(wdcheck())) != 0){

      bydirection_winddata_mean_az() %>%
        select(c(ts,direction,bydirection_z0_ll)) -> directionz

      winddata_mean_download_tsv_2() %>%
        dplyr::select(-time_window_id) %>%
        rename("WD" = all_of(starts_with("WD"))) %>%
        mutate(
          direction = case_when(
            WD >= 0 & WD < 11.25 ~ "N",
            WD >= 11.25 & WD < 33.75 ~ "NNE",
            WD >= 33.75 & WD < 56.25 ~ "NE",
            WD >= 56.25 & WD < 78.75 ~ "ENE",
            WD >= 78.75 & WD < 101.25 ~ "E",
            WD >= 101.25 & WD < 123.75 ~ "ESE",
            WD >= 123.75 & WD < 146.25 ~ "SE",
            WD >= 146.25 & WD < 168.75 ~ "SSE",
            WD >= 168.75 & WD < 191.25 ~ "S",
            WD >= 191.25 & WD < 213.75 ~ "SSW",
            WD >= 213.75 & WD < 236.25 ~ "SW",
            WD >= 236.25 & WD < 258.75 ~ "WSW",
            WD >= 258.75 & WD < 281.25 ~ "W",
            WD >= 281.25 & WD < 303.75 ~ "WNW",
            WD >= 303.75 & WD < 326.25 ~ "NW",
            WD >= 326.25 & WD < 348.75 ~ "NNW",
            WD >= 348.75 & WD <= 360 ~ "N",
            WD %>% is.na() ~ "NA",
            TRUE     ~ "NA"
          )
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection

      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all

      new_heights_timestamp() %>%
        as.numeric() %>%
        map_dfc(add_col_to_df_log_law,
                timeseries_bydirection_all,
                new_heights_timestamp() %>%
                  lookup_sensor_colname(optimal_heights_rec_timestamp()),
                new_heights_timestamp() %>%
                  lookup_sensor_colname(optimal_heights_rec_timestamp()) %>%
                  parse_number(),
                "bydirection_z0_ll") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bydirection

      print("Direction done...")
      timeseries_bydirection_all %>%
        left_join(predicted_windspeed_bydirection, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_bydirection

      data_for_momm_bydirection %>%
        select(contains(paste0("ws_ll_",req(input$summary_ht),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_bydirection

      get_tab_alldata_log_law(data_for_momm_bydirection, req(input$summary_ht)) -> tab_alldata_bydirection

      get_method_momm(tab_alldata_bydirection) -> bydirection_momm_ll

    } else {
      NA -> simple_mean_bydirection
      NA -> bydirection_momm_ll
    }

    timestamp_pws <- data_for_momm_ts %>%select(contains("ws_pl"),time_window_id)


    list(
      timestamp_pws = timestamp_pws,
      timestamp_simple_mean = simple_mean_ts,
      timestamp_momm = timestamp_momm,
      constant_pws = predicted_windspeed_constant1,
      constant_simple_mean = simple_mean_constant,
      constant__momm = constant_momm,
      bymonth_pws = predicted_windspeed_bymonth1,
      bymonth_simple_mean = simple_mean_bymonth,
      bymonth_momm = bymonth_momm,
      byhour_pws = predicted_windspeed_byhour1,
      byhour_simple_mean = simple_mean_byhour,
      byhour_momm = byhour_momm,
      bymonthhour_pws = predicted_windspeed_by_month_hour1,
      bymonthhour_simple_mean = simple_mean_bymonthhour,
      bymonthhour_momm = bymonthhour_momm,
      bydirection_pws = predicted_windspeed_bydirection1,
      bydirection_simple_mean = simple_mean_bydirection,
      bydirection_momm = bydirection_momm,
      constant_momm_ll = constant_momm_ll,
      bymonth_momm_ll = bymonth_momm_ll,
      byhour_momm_ll = byhour_momm_ll,
      bydirection_momm_ll = bydirection_momm_ll
    ) -> momm_list_super
  })
  ws_bydirection_hour <- reactive({
    print("ws_bydirection_hour")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var
    
    winddata_mean() %>%
      mutate(hour = date_time %>% hour()) %>%
      dplyr::select(-c(date_time,time_window_id)) %>%
      rename("WD" = all_of(starts_with("WD"))) %>%
      mutate(
        direction = case_when(
          WD >= 0 & WD < 11.25 ~ "N",
          WD >= 11.25 & WD < 33.75 ~ "NNE",
          WD >= 33.75 & WD < 56.25 ~ "NE",
          WD >= 56.25 & WD < 78.75 ~ "ENE",
          WD >= 78.75 & WD < 101.25 ~ "E",
          WD >= 101.25 & WD < 123.75 ~ "ESE",
          WD >= 123.75 & WD < 146.25 ~ "SE",
          WD >= 146.25 & WD < 168.75 ~ "SSE",
          WD >= 168.75 & WD < 191.25 ~ "S",
          WD >= 191.25 & WD < 213.75 ~ "SSW",
          WD >= 213.75 & WD < 236.25 ~ "SW",
          WD >= 236.25 & WD < 258.75 ~ "WSW",
          WD >= 258.75 & WD < 281.25 ~ "W",
          WD >= 281.25 & WD < 303.75 ~ "WNW",
          WD >= 303.75 & WD < 326.25 ~ "NW",
          WD >= 326.25 & WD < 348.75 ~ "NNW",
          WD >= 348.75 & WD <= 360 ~ "N",
          WD %>% is.na() ~ "NA",
          TRUE     ~ "NA"
        )
      ) %>%
      group_by(direction,hour) %>%
      mutate(direction = as.factor(direction))%>%
      summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input),
                                                        mean, na.rm = TRUE), .groups = 'drop') %>%
      mutate(hour_direction_id = row_number())%>%
      pivot_longer(-c(ts,hour,direction,hour_direction_id),
                   names_to = "sensor",
                   values_to = "ws") %>%
      separate(sensor,
               into = c("c1","ht","stat","m","s"),
               sep = "_",
               convert = TRUE) %>%
      dplyr::select(-c(c1,stat,m,s)) %>%
      filter(ws > 0) %>%
      mutate(x = log(ht),
             yp = log(ws))

  })
  bydirection_hour_alpha_z0 <- reactive({
    print("bydirection_hour_alpha_z0")

    get_prsid() -> get_prsid
    windvista_con() -> con
    
    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
    
    alpha_num_db -> input.alpha
    z0_num_db -> input.z0

    tibble(bydirection_hour_alpha_pl = bydir_hour_alpha_pl())%>%
      mutate(
        bydirection_hour_alpha_pl_capped = case_when(
          bydirection_hour_alpha_pl < input.alpha[1] ~ input.alpha[1],
          bydirection_hour_alpha_pl > input.alpha[2] ~ input.alpha[2],
          TRUE ~ bydirection_hour_alpha_pl
        ),
        hour_direction_id = row_number())

  })
  bydir_hour_alpha_pl <- reactive({
    print("bydir_hour_alpha_pl")
    plyr::ldply(bydirection_hour_models_pl(), coef) %>% pull(x)
  })
  bydirection_hour_models_pl <- reactive({
    print("bydirection_hour_models_pl")
    ws_bydirection_hour() %>%
      plyr::dlply("hour_direction_id", function(df) lm(yp ~ x, data = df, na.action=na.omit))
  })
  byhour_ts_predicted_power_law <- reactive({
    print("byhour_ts_predicted_power_law")
    new_heights() %>%
      map_dfc(predict_hour_ws, winddata_mean0(),  byhour_winddata_mean_az() %>%
                dplyr::select(hour, byhour_alpha_pl_capped), optimal_heights_rec())

  })

  byhour_ts_predicted_log_law <- reactive({
    print("byhour_ts_predicted_log_law")
    new_heights() %>%
      map_dfc(predict_hour_ws_log_law, winddata_mean0(),  byhour_winddata_mean_az() %>%
                dplyr::select(hour, byhour_z0_ll_capped), optimal_heights_rec())

  })
  byhour_direction_alpha_lookup <- reactive({
    print("byhour_direction_alpha_lookup")
    ws_bydirection_hour() %>%
      left_join(bydirection_hour_alpha_z0(),
                by = "hour_direction_id") %>%
      select(direction,hour,bydirection_hour_alpha_pl)%>%unique()
  })
  byhour_alpha_lookup <- reactive({
    print("byhour_alpha_lookup")
    winddata_mean_byhour() %>%
      left_join(byhour_alpha_z0(),
                by = "time_window_id") %>%
      select(hour,byhour_alpha_pl)
  })

  momm_method2 <- reactive({
    print("momm_method2")
    
    get_prsid() -> get_prsid
    username_rec() -> receiver_email
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
    
    file_path <- file.path(dir_path, "new_heights.parquet")
    new_heights <- read_parquet(file_path)
    new_heights <- new_heights$new_heights
    
    momm_method_timestamp() -> momm_data
    momm_data ->> momm_data_super
    ###################### START: TIMESTAMP_POWER ##############################
    ts_winddata_mean_az()  %>%
      cbind(ts_predicted_power_law_timestamp()) %>%
      mutate(time_window_id = row_number()) -> data_for_momm_ts
    data_for_momm_ts ->> data_for_momm_ts_super

    data_for_momm_ts %>%
      as_tibble() %>%
      filter(is.na(ts_alpha_pl)) %>%
      dplyr::select(-ts_alpha_pl) -> ts_na_alpha_col_removed

    ##
    if (nrow(ts_na_alpha_col_removed) != 0) {
      data_for_momm_ts %>%
        dplyr::select(date_time, ts_alpha_pl,WD, contains("ws_pl")) %>%
        filter(is.na(ts_alpha_pl)) %>%
        mutate(hour = date_time %>% hour()) %>%
        mutate(
          direction = case_when(
            WD >= 0 & WD < 11.25 ~ "N",
            WD >= 11.25 & WD < 33.75 ~ "NNE",
            WD >= 33.75 & WD < 56.25 ~ "NE",
            WD >= 56.25 & WD < 78.75 ~ "ENE",
            WD >= 78.75 & WD < 101.25 ~ "E",
            WD >= 101.25 & WD < 123.75 ~ "ESE",
            WD >= 123.75 & WD < 146.25 ~ "SE",
            WD >= 146.25 & WD < 168.75 ~ "SSE",
            WD >= 168.75 & WD < 191.25 ~ "S",
            WD >= 191.25 & WD < 213.75 ~ "SSW",
            WD >= 213.75 & WD < 236.25 ~ "SW",
            WD >= 236.25 & WD < 258.75 ~ "WSW",
            WD >= 258.75 & WD < 281.25 ~ "W",
            WD >= 281.25 & WD < 303.75 ~ "WNW",
            WD >= 303.75 & WD < 326.25 ~ "NW",
            WD >= 326.25 & WD < 348.75 ~ "NNW",
            WD >= 348.75 & WD <= 360 ~ "N",
            WD %>% is.na() ~ "NA",
            TRUE     ~ "NA"
          )
        ) -> ts_na_data
      ##
      constant_winddata_mean_az() -> constant_alph

      ts_na_data %>%
        left_join(byhour_direction_alpha_lookup(), by = c("hour", "direction")) %>%
        left_join(byhour_alpha_lookup(), by = "hour") %>%
        mutate(contant_alpha = constant_alph$constant_alpha_pl) %>%
        mutate(ts_alpha_pl = coalesce(ts_alpha_pl, bydirection_hour_alpha_pl, byhour_alpha_pl, contant_alpha)) %>%
        dplyr::select(date_time, ts_alpha_pl) %>%
        as_tibble() -> ts_new_alpha
      ts_na_alpha_col_removed %>%
        left_join(ts_new_alpha, by = "date_time") -> ts_na_alpha_replaced

      ts_na_alpha_replaced %>%
        dplyr::select(-contains("ws_pl")) %>%
        dplyr::select(date_time, contains("ws"), WD, ts_alpha_pl) %>%
        mutate(time_window_id = 1:n()) -> ts_na_alpha_replaced_1

      ts_na_alpha_replaced_1 %>%
        pivot_longer(starts_with("ws")) %>%
        group_by(time_window_id) %>%
        filter(!is.na(value)) %>%
        ungroup() %>%
        mutate(senht = name %>% parse_number()) %>%
        group_by(time_window_id) %>%
        filter(senht == max(senht)) %>%
        ungroup() -> ts_na_ws_prediction

      1:nrow(ts_na_ws_prediction) %>%
        map_dfr(ts_na_impute_slicer,ts_na_ws_prediction, new_heights) -> na_ws_replaced

      ts_na_alpha_replaced_1 %>%
        left_join(na_ws_replaced, by = "date_time") -> ts_na_alpha_replaced_3


      data_for_momm_ts %>%
        as_tibble() %>%
        filter(is.na(ts_alpha_pl)) %>%
        dplyr::select(-contains("ws_pl"), -contains("ts_alpha_pl")) -> ts_na1

      ts_na_alpha_replaced_3 %>%
        dplyr::select(date_time, ts_alpha_pl, contains("ws_pl")) -> ts_na2


      ts_na1 %>%
        left_join(ts_na2, by = "date_time") -> ts_na3

      data_for_momm_ts %>%
        as_tibble() %>%
        filter(!is.na(ts_alpha_pl)) -> ts_na4

      ts_na4 %>%
        bind_rows(ts_na3) -> data_for_momm_ts

      #naend---
      timestamp_pws <- data_for_momm_ts %>%select(contains("ws_pl"),time_window_id)

      ###################### END TIMESTAMP_POWER #################################

      momm_data$timestamp_pws <- timestamp_pws

    }


    momm_data

  })

  # data_read_sensors<- reactive({
  #   print("data_read_sensors")
  #   infile <- paste0(session$token,"/raw_txt/loaded.txt")
  #   if (is.null(infile)){
  #     return(NULL)
  #   }
  #   infile %>%
  #     raw_txt_read_clean() %>%
  #     drop_na(date_time) ->reqdata
  # })
  winddata_mean1 <- reactive({

    print("winddata_mean1")

    data_read_sensors() -> mydata
    mydata%>%
      raw_with_mean() %>%
      dplyr::select(c(date_time,all_of(contains(c("WS","ws","WD","wd"))))) %>%
      add_all_cols_for_direction() -> df

    df %>%
      colnames() -> winddata_colnames

    df %>%
      select(date_time) %>% mutate(time_window = row_number()) -> df1

    df %>%
      select(-date_time) %>%
      mutate_if(is.character,as.numeric) %>%
      mutate_all(~ifelse(is.nan(.), NA, .)) %>%
      mutate(time_window = row_number()) -> df2
    df1 %>%
      left_join(df2) %>%
      select(-time_window) -> df

    df %>%
      pivot_longer(-1) %>%
      group_by(name) %>%
      summarise(total = n(),
                total_na = length(which(!is.na(value))), .groups = 'drop') %>%
      ungroup() %>%
      mutate(drr = ((total_na / total * 100) %>% round(2))) %>%
      pull(name) %>% unique() -> clean_column_names

    all_na <- function(x) any(!is.na(x))
    df %>%
      dplyr::select(date_time, clean_column_names) %>%
      select_if(all_na)

  })

  winddata_ts_master1 <- reactive({
    print("winddata_ts_master1")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    
    dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
    file_path <- file.path(dir_path, "ts_master.parquet")
    ts_master <- read_parquet(file_path)
    
    ts_master %>%
      dplyr::select("date_time", contains("pl")) -> ts_master_subset
    winddata_mean1() %>%
      left_join(ts_master_subset,by="date_time")
  })
  hour_threshold_rec <- reactive({
    print("hour threshold")
    data_from_cron()$winddata_mean0 %>%
      colnames() -> wscols
    print(1)
    wscols %>%
      enframe() %>%
      filter(value %in% windsensor_input()) -> check_data
    print(2)
    if(nrow(check_data) == length(windsensor_input())){

      data_from_cron()$winddata_mean0  -> df

      if(input$drop_na_check == T){
        df %>%
          drop_na(-c(contains("wd"))) -> df
      }

      df %>%
        get_hour_threshold_table(req(windsensor_input())) -> hour_threshold_table

      hour_threshold_table %>%
        get_hour_threshold(0) %>% as.vector()
    } else {
      NA
    }
  })
  byhour_momm <-  reactive({


    # list(byhour_winddata_mean_az(),
    #      winddata_mean_download_tsv_2(),
    #      new_heights(),
    #      by_month_hour_winddata_mean_az(),
    #      optimal_heights_rec())->mylist_super

    byhour_winddata_mean_az() %>%
      select(c(ts,hour,byhour_alpha_pl,byhour_z0_ll))->hourz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(hour = date_time %>% hour()) -> timeseries_byhour

    timeseries_byhour %>%
      left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all


    vector_mean_pl = c()
    vector_momm_pl = c()
    #get_tab_alldata_power_law(data_for_momm_byhour, req(new_heights())) -> tab_alldata_byhour
    new_heights()->target_heights
    for(i in 1:length(target_heights)){
      target_heights[i] %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_byhour_all,
                target_heights[i] %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                target_heights[i] %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "byhour_alpha_pl") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_byhour1

      timeseries_byhour_all %>%
        left_join(predicted_windspeed_byhour1, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_byhour

      data_for_momm_byhour %>%
        select(contains(paste0("ws_pl_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_byhour
      vector_mean_pl <- c(vector_mean_pl, simple_mean_byhour)

      get_tab_alldata_power_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
      get_method_momm(tab_alldata_byhour) -> byhour_momm
      vector_momm_pl <- c(vector_momm_pl, byhour_momm)
    }


    byhour_momm_vector_pl = tibble("Law" = "power",
                                   "Height [M]" = new_heights(),
                                   "Windspeed [m/s]" = vector_mean_pl,
                                   "MoMM [m/s]" = vector_momm_pl)


    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(hour = date_time %>% hour()) -> timeseries_byhour

    timeseries_byhour %>%
      left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all





    vector_mean_ll = c()
    vector_momm_ll = c()
    new_heights()->target_heights
    for(i in 1:length(target_heights)){

      target_heights[i] %>%
        as.numeric() %>%
        map_dfc(add_col_to_df_log_law,
                timeseries_byhour_all,
                target_heights[i] %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                target_heights[i] %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "byhour_z0_ll") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_byhour

      timeseries_byhour_all %>%
        left_join(predicted_windspeed_byhour, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_byhour

      data_for_momm_byhour %>%
        select(contains(paste0("ws_ll_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_byhour
      vector_mean_ll <- c(vector_mean_ll, simple_mean_byhour)

      get_tab_alldata_log_law(data_for_momm_byhour, target_heights[i]) -> tab_alldata_byhour
      get_method_momm(tab_alldata_byhour) -> byhour_momm
      vector_momm_ll <- c(vector_momm_ll, byhour_momm)
    }



    byhour_momm_vector_ll = tibble("Law" = "log",
                                   "Height [M]" = new_heights(),
                                   "Windspeed [m/s]" = vector_mean_ll,
                                   "MoMM [m/s]" = vector_momm_ll)


    # req(byhour_master()) -> byhour_master
    # byhour_master %>%
    #   create_value_box_ws(input.select_height ) -> df1

    rbind(byhour_momm_vector_pl, byhour_momm_vector_ll) -> byhour_momm_tibble


  })

  alpha_Table_Hour<-reactive({

    print("alpha_table")
    alpha_count_below_0_hour()-> alpha_count_below_0
    alpha_count_over_0.3_hour()-> alpha_count_over_0.3


    if(nrow(alpha_count_over_0.3) < nrow(alpha_count_below_0)){

      left_join(alpha_count_below_0,alpha_count_over_0.3) %>%
        rename(Hour=hour) %>% rename("Alpha Count Over 0.3"=alpha_count_over_0.3,
                                     "Alpha Count Below 0"=alpha_count_below_0) -> org_alpha_table

    } else {

      left_join(alpha_count_over_0.3,alpha_count_below_0) %>%
        rename(Hour=hour) %>% rename("Alpha Count Over 0.3"=alpha_count_over_0.3,
                                     "Alpha Count Below 0"=alpha_count_below_0) -> org_alpha_table

    }
    org_alpha_table <- org_alpha_table %>%
      mutate(across(everything(), ~replace(., is.na(.), 0)))
    if (nrow(org_alpha_table)==0){
      return(org_alpha_table)
    }
    else {
      transpose_alpha_table = org_alpha_table
      transpose_alpha_table1 = t(transpose_alpha_table)
      transpose_alpha_table2 = data.frame(transpose_alpha_table1)
      colnames(transpose_alpha_table2) = transpose_alpha_table$Hour
      transpose_alpha_table2 -> transpose_alpha_table2
      transpose_alpha_table2[!rownames(transpose_alpha_table2) %in% c("Month"),] -> transpose_alpha_table3
      transpose_alpha_table3 <-as.data.frame(transpose_alpha_table3)
      colnames(transpose_alpha_table3) <- transpose_alpha_table$Hour
      # rowname_column <- c("Alpha Count Below 0", "Alpha Count Over 0.3")
      print("running")

      transpose_alpha_table3 %>%
        rownames_to_column(var = 'X1') -> transpose_alpha_table3

      print("No Corner Case")
      # add_column(transpose_alpha_table3, X1 = rowname_column, .before = colnames(transpose_alpha_table3)[1]) -> transpose_alpha_table3
      data.frame(transpose_alpha_table3) -> transpose_alpha_table3
      return(transpose_alpha_table3)
    }

  })

  byhour_master <- reactive({
    print("byhour_master")
    byhour_winddata_mean_az() %>%
      left_join(left_join(byhour_predicted_power_law(),
                          byhour_predicted_log_law()))
  })

  # by month hour reactives ==========
  winddata_mean_by_month_hour <- reactive({
    print("winddata_mean_by_month_hour")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    file_path <- file.path(dir_path_extrapolation,"windsensor_input_var_df.parquet")
    windsensor_input_var_df <- read_parquet(file_path)
    windsensor_input <- windsensor_input_var_df$windsensor_input_var
    
    req(winddata_mean()) %>%
      mutate(hour = date_time %>% hour()) %>%
      mutate(month = date_time %>%
               lubridate::month(label=TRUE)) %>%
      dplyr::select(-c(date_time,time_window_id)) %>%
      group_by(month,hour) %>%
      summarise(ts = n() %>% as.numeric(),dplyr::across(all_of(windsensor_input), mean, na.rm = TRUE), .groups = 'drop') %>%
      ungroup() %>%
      mutate(time_window_id = row_number())
  })
  windsensor_filter_input <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    } 
    input$combination_select -> comb_selected
    dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
    
    file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
    data_from_cron_winddata_mean0 <- read_parquet(file_path)
    
    print("windsensor_filter_input")
    data_from_cron_winddata_mean0 %>%
      colnames() %>%
      get_ws_for_all_ht() -> filesensors

    if(!is_download$yes){
      req(input$combination_select) -> comb_sel
    }else{
      is_download$comb -> comb_sel
    }
    comb_sel %>% str_split("_") %>% unlist() %>% as.numeric() -> hts

    filesensors %>%
      enframe() %>%
      mutate(dig = value %>% parse_number() %>% round(4)) %>%
      filter(dig %in% hts) %>%
      mutate(l3 = value %>% str_detect("_ti_|_TI_|_sd_|_SD_")) %>%
      filter(l3 == F) %>%
      pull(value)
  })
  ws_by_month_hour <- reactive({
    print("ws_by_month_hour")
    input.windspeed_threshold <- 0
    winddata_mean_by_month_hour() %>%
      mutate(across(c(windsensor_filter_input()), custom_replace_na_function, input.windspeed_threshold)) %>%
      drop_na() %>%
      pivot_longer(-c(ts,hour,month,time_window_id),
                   names_to = "sensor",
                   values_to = "ws") %>%
      separate(sensor,
               into = c("c1","ht","stat","m","s"),
               sep = "_",
               convert = TRUE) %>%
      dplyr::select(-c(c1,stat,m,s)) %>%
      filter(ws > 0) %>%
      mutate(x = log(ht),
             yp = log(ws))
  })
  by_month_hour_models_pl <- reactive({
    print("by_month_hour_models_pl")
    ws_by_month_hour() %>%
      plyr::dlply("time_window_id", function(df) lm(yp ~ x, data = df, na.action=na.omit))
  })
  by_month_hour_models_ll <- reactive({
    print("by_month_hour_models_ll")
    ws_by_month_hour() %>%
      plyr::dlply("time_window_id",
                  function(df) lm(ws ~ x, data = df, na.action=na.omit))
  })
  by_month_hour_alpha_pl <- reactive({
    print("by_month_hour_alpha_pl")
    plyr::ldply(by_month_hour_models_pl(), coef) %>%
      select(time_window_id, x)
    #pull(x)
  })
  by_month_hour_slope_ll <- reactive({
    print("by_month_hour_slope_ll")
    plyr::ldply(by_month_hour_models_ll(), coef) %>% pull(x)

  })
  by_month_hour_intercept_ll <- reactive({
    print("by_month_hour_intercept_ll")
    plyr::ldply(by_month_hour_models_ll(), coef) %>% pull("(Intercept)")

  })
  by_month_hour_z0_ll <- reactive({
    print("by_month_hour_z0_ll")
    exp(-(by_month_hour_intercept_ll()/by_month_hour_slope_ll()))
  })
  by_month_hour_alpha_z0 <- reactive({
    print("by_month_hour_alpha_z0")

    get_prsid() -> get_prsid
    windvista_con() -> con
    
    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
    
    alpha_num_db -> input.alpha
    z0_num_db -> input.z0

    tibble(by_month_hour_alpha_pl = by_month_hour_alpha_pl()$x,
           by_month_hour_z0_ll = by_month_hour_z0_ll(),
           by_month_hour_slope_ll = by_month_hour_slope_ll()) %>%
      mutate(
        by_month_hour_alpha_pl_capped = case_when(
          by_month_hour_alpha_pl < input.alpha[1] ~ input.alpha[1],
          by_month_hour_alpha_pl > input.alpha[2] ~ input.alpha[2],
          TRUE ~ by_month_hour_alpha_pl
        ),
        by_month_hour_z0_ll_capped = case_when(
          by_month_hour_z0_ll < input.z0[1] ~ input.z0[1],
          by_month_hour_z0_ll > input.z0[2] ~ input.z0[2],
          TRUE ~ by_month_hour_z0_ll
        ),
        time_window_id = by_month_hour_alpha_pl()$time_window_id
      )
  })
  by_month_hour_winddata_mean_az <- reactive({
    print("by_month_hour_winddata_mean_az")
    winddata_mean_by_month_hour() %>%
      left_join(by_month_hour_alpha_z0(),
                by = "time_window_id")
  })
  by_month_hour_predicted_power_law <- reactive({
    print("by_month_hour_predicted_power_law")
    new_heights() %>%
      map_dfc(add_col_to_df,
              by_month_hour_winddata_mean_az(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "by_month_hour_alpha_pl") %>%
      mutate(time_window_id = row_number())
  })
  by_month_hour_predicted_log_law <- reactive({
    print("by_month_hour_predicted_log_law")

    new_heights() %>%
      map_dfc(add_col_to_df_log_law,
              by_month_hour_winddata_mean_az() %>% ungroup(),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "by_month_hour_z0_ll") %>%
      mutate(time_window_id = row_number())
  })
  by_month_hour_master <- reactive({
    print("by_month_hour_master")
    by_month_hour_winddata_mean_az() %>%
      left_join(left_join(by_month_hour_predicted_power_law(),
                          by_month_hour_predicted_log_law())) -> extract

    extract %>%
      select(all_of(starts_with(windsensor_filter_input()))) %>% max(na.rm = T) %>% floor()-> max_limit_windspeed_thres
    max_val_slider <- max_limit_windspeed_thres

    return(extract)
  })

  monthhour_momm_table_tab <- reactive({
    tryCatch({

      by_month_hour_winddata_mean_az() %>%
        select(c(ts,hour,month,by_month_hour_alpha_pl)) -> month_hourz
      winddata_mean_download_tsv_2()

      monthhour_mean_vector_pl = c()
      monthhour_momm_vector_pl = c()
      new_heights()->target_heights
      for(i in 1:length(target_heights)){

        by_month_hour_winddata_mean_az() %>%
          select(c(ts,hour,month,by_month_hour_alpha_pl)) -> month_hourz

        winddata_mean_download_tsv_2() %>%
          select(-contains("WD")) %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) %>%
          mutate(hour = date_time %>%
                   hour()) %>%
          mutate(time_window_id= row_number())  -> timeseries_byhour
        timeseries_byhour %>%
          left_join(month_hourz, by=c("month","hour")) -> timeseries_byhour_all

        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df,
                  timeseries_byhour_all,
                  target_heights[i] %>%
                    lookup_sensor_colname(optimal_heights_rec()),
                  target_heights[i] %>%
                    lookup_sensor_colname(optimal_heights_rec()) %>%
                    parse_number(),
                  "by_month_hour_alpha_pl") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_by_month_hour1

        timeseries_byhour_all %>%
          left_join(predicted_windspeed_by_month_hour1, by="time_window_id") -> data_for_momm_by_month_hour

        data_for_momm_by_month_hour %>%
          select(contains(paste0("ws_pl_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_byhour

        monthhour_mean_vector_pl <- c(monthhour_mean_vector_pl, simple_mean_byhour)
        get_tab_alldata_power_law(data_for_momm_by_month_hour, target_heights[i]) -> tab_alldata_bymonthhour

        get_method_momm(tab_alldata_bymonthhour) -> bymonthhour_momm
        monthhour_momm_vector_pl <- c(monthhour_momm_vector_pl, bymonthhour_momm)

      }
      bymonthhour_momm_vector_pl = tibble("Law" = "power",
                                          "Height [M]" = new_heights(),
                                          "Windspeed [m/s]" = monthhour_mean_vector_pl,
                                          "MoMM [m/s]" = monthhour_momm_vector_pl)

      monthhour_momm_vector_pl

      bymonthhour_momm_vector_pl


      monthhour_mean_vector_ll = c()
      monthhour_momm_vector_ll = c()
      new_heights()->target_heights
      for(i in 1:length(target_heights)){
        by_month_hour_winddata_mean_az() %>%
          select(c(ts,hour,month,by_month_hour_z0_ll)) -> month_hourz
        winddata_mean_download_tsv_2() %>%
          select(-contains("WD")) %>%
          mutate(month = date_time %>%
                   lubridate::month(label = TRUE)) %>%
          mutate(hour = date_time %>%
                   hour()) %>%
          mutate(time_window_id= row_number())  -> timeseries_byhour
        timeseries_byhour %>%
          left_join(month_hourz, by=c("month","hour")) -> timeseries_byhour_all

        target_heights[i] %>%
          as.numeric() %>%
          map_dfc(add_col_to_df_log_law,
                  timeseries_byhour_all,
                  target_heights[i] %>%
                    lookup_sensor_colname(optimal_heights_rec()),
                  target_heights[i] %>%
                    lookup_sensor_colname(optimal_heights_rec()) %>%
                    parse_number(),
                  "by_month_hour_z0_ll") %>%
          mutate(time_window_id = row_number())-> predicted_windspeed_by_month_hour1

        timeseries_byhour_all %>%
          left_join(predicted_windspeed_by_month_hour1, by="time_window_id") -> data_for_momm_by_month_hour

        data_for_momm_by_month_hour %>%
          select(contains(paste0("ws_ll_",target_heights[i] %>% as.numeric(),"_m_s"))) %>%
          pull() %>%
          mean(na.rm = T) -> simple_mean_byhour
        monthhour_mean_vector_ll <- c(monthhour_mean_vector_ll, simple_mean_byhour)
        get_tab_alldata_log_law(data_for_momm_by_month_hour, target_heights[i]) -> tab_alldata_bymonthhour
        get_method_momm(tab_alldata_bymonthhour) -> bymonthhour_momm
        monthhour_momm_vector_ll <- c(monthhour_momm_vector_ll, bymonthhour_momm)

      }
      bymonthhour_momm_vector_ll = tibble("Law" = "log",
                                          "Height [M]" = new_heights(),
                                          "Windspeed [m/s]" = monthhour_mean_vector_ll,
                                          "MoMM [m/s]" = monthhour_momm_vector_ll)


      rbind(bymonthhour_momm_vector_pl, bymonthhour_momm_vector_ll) -> byhour_momm_tibble
    },error=function(e) {
      print("monthhour_momm_table  Failed")
      cat("ERROR :",conditionMessage(e), "\n")

    })
  })


  # extrapolation reactives   =======

  bymonth_hour_ts_predicted_power_law_for_extrapolation <- reactive({
    print("bymonth_hour_ts_predicted_power_law")
    new_heights() %>%
      map_dfc(predict_monthhour_ws, data_from_cron()$winddata_mean0,  by_month_hour_winddata_mean_az() %>%
                dplyr::select(month, hour, by_month_hour_alpha_pl_capped), optimal_heights_rec()) -> mhdf

    data_from_cron()$winddata_mean0 %>%
      bind_cols(mhdf)

  })

  timestamp_momm_tab_1 <- reactive({
    timestamp_momm_vector_pl =c()
    timestamp_mean_vector_pl=c()
    new_heights()->target_heights
    for(i in 1:length(target_heights)){
      ts_winddata_mean_az()  %>%
        cbind(ts_predicted_power_law()) %>%
        mutate(time_window_id = row_number()) -> data_for_momm_ts
      data_for_momm_ts %>%
        select(contains(paste0("ws_pl_",req(new_heights()[i]),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_ts

      timestamp_mean_vector_pl <- c(timestamp_mean_vector_pl, simple_mean_ts)
      get_tab_alldata_power_law(data_for_momm_ts, target_heights[i]) -> tab_alldata
      get_method_momm(tab_alldata) -> timestamp_momm
      timestamp_momm_vector_pl <- c(timestamp_momm_vector_pl, timestamp_momm)
    }
    timestamp_momm_vector_pl
    bytimestamp_momm_vector_pl = tibble("Law" = "power",
                                        "Height [M]" = new_heights(),
                                        "Windspeed [m/s]" = timestamp_mean_vector_pl,
                                        "MoMM [m/s]" = timestamp_momm_vector_pl)





    timestamp_momm_vector_ll = c()
    timestamp_mean_vector_ll = c()
    new_heights()->target_heights
    for(i in 1:length(target_heights)){
      ts_winddata_mean_az()  %>%
        cbind(ts_predicted_log_law()) %>%
        mutate(time_window_id = row_number()) -> data_for_momm_ts
      data_for_momm_ts %>%
        select(contains(paste0("ws_ll_",req(new_heights()[i]),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_ts
      timestamp_mean_vector_ll<-c(timestamp_mean_vector_ll,simple_mean_ts)

      get_tab_alldata_log_law(data_for_momm_ts, target_heights[i]) -> tab_alldata
      get_method_momm(tab_alldata) -> timestamp_momm
      timestamp_momm_vector_ll <- c(timestamp_momm_vector_ll, timestamp_momm)
    }
    timestamp_momm_vector_ll

    bytimestamp_momm_vector_ll = tibble("Law" = "log",
                                        "Height [M]" = new_heights(),
                                        "Windspeed [m/s]" = timestamp_mean_vector_ll,
                                        "MoMM [m/s]" = timestamp_momm_vector_ll)
    rbind(bytimestamp_momm_vector_pl, bytimestamp_momm_vector_ll) -> timestamp_momm_table


  })

  observeEvent(input$logout, {
    if(exists("con")){
      con %>% dbDisconnect()
    }
    logout()
  })
  output$name <- renderText({
    tolower(session$userData$auth0_info$name)
  })

  # By direction =========
  Bydirection_wind_rose_reac <- reactive({
    
    # receiver_email <- "vishal@sirpi.io"
    # get_prsid <- 173
    # na_type <- "without"
    # comb_selected<-"82_85"
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "bydirection_master.parquet")
    bydirection_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "direction_threshold_rec_df.parquet")
    direction_threshold_rec_df <- read_parquet(file_path)
    direction_threshold_rec <- direction_threshold_rec_df$month
    
    file_path <- file.path(dir_path, "wdcheck.parquet")
    wdcheck <- read_parquet(file_path)
    
    if(nrow(wdcheck) != 0) {
      if(length(req(CheckboxGroupInput.windsensor()))>= 1){
        bydirection_master -> bydirection.master
        direction_threshold_rec -> direction.threshold
        system_name <- system_name_constant()
        bydirection.master %>%
          create_windrose_graph(direction.threshold,system_name,"Wind Shear Rose") -> wind_rose_bydirection_max_ht

        click_event$windrose <- wind_rose_bydirection_max_ht
        create_table_direction_vs_power_law_exponent(bydirection.master) -> click_event$powerlawtable
        wind_rose_bydirection_max_ht
      }
    } else {
      ggplot() +
        labs(title = "NO VALID WD SENSOR")
    }
  })

  {

    output$constant <- renderPlot({
      print("_____________output$constant_________________________")
      # username_rec<-"vishal@sirpi.io"
      # get_prsid<-173
      # input$drop_na_check<-T
      # comb_selected<-"82_85"
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
        input$combination_select -> comb_selected
        
        dir_path <- file.path("session", receiver_email, get_prsid, "constant_tab",na_type, comb_selected)
        
      file_path <- file.path(dir_path, "constant_predicted_transposed_ml.parquet")
      constant_predicted_transposed_ml <- read_parquet(file_path)
      file_path <- file.path(dir_path, "ws_constant.parquet")
      ws_constant <- read_parquet(file_path)
      file_path <- file.path(dir_path, "constant_predicted_transposed.parquet")
      constant_predicted_transposed <- read_parquet(file_path)
      #file_path <- file.path(dir_path, "system_name.parquet")
      #system_name <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "heights_rec.parquet")
      heights_rec <- read_parquet(file_path)
      
      #file_path <- file.path(dir_path, "subtitle_name.parquet")
      #subtitle_name <- read_parquet(file_path)
      file_path <- file.path(dir_path, "value_box_alpha_z0.parquet")
      value_box_alpha_z0 <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "new_heights.parquet")
      new_heights <- read_parquet(file_path)
      new_heights <- new_heights$new_heights
      
      
      system_name <- system_name_constant()
      
      create_constant_plot(ws_constant,
                           constant_predicted_transposed,
                           constant_predicted_transposed_ml,
                           heights_rec, as.numeric(strsplit(comb_selected, "_")[[1]]), new_heights,system_name, "Constant plot", value_box_alpha_z0 )
    })
    output$constant_table <- renderDT({
      print("_________________output$constant_table_______________")
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
     
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
        input$combination_select -> comb_selected
        dir_path <- file.path("session", receiver_email, get_prsid, "constant_tab",na_type, comb_selected)
        
      file_path <- file.path(dir_path, "value_box_alpha_z0.parquet")
      value_box_alpha_z0 <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "const_momm.parquet")
      const_momm <- read_parquet(file_path)
      

      value_box_alpha_z0 -> df2
      const_momm -> df1
      
      
      df2 %>%
        transpose() %>%
        rename("Alpha/Z0" = V1) -> df2
      df2["Law"]<-c("power","log")

      df2 <- df2 %>%
        mutate(Law = str_to_title(Law))
      df2 <- df2 %>%
        mutate(
          # Condition now checks for "Log" (capitalized)
          `Alpha/Z0` = if_else(
            Law == "Log" & abs(`Alpha/Z0`) < 0.001 & `Alpha/Z0` != 0,
            # Scientific format
            formatC(`Alpha/Z0`, format = "e", digits = 2),
            # Standard decimal format (fixed-point)
            formatC(`Alpha/Z0`, format = "f", digits = 6)
          )
        )
      df1<-df1 %>%
        mutate(Law = str_to_title(Law))

      df1 %>%
        left_join(df2)-> df_final
      df_final %>%
        mutate(Law = factor(Law, levels = c("Power", "Log"))) %>%
        arrange(Law, `Height [M]`)->df_final
      if(nrow(df_final)>14){
        dom_var <- 'tp'
      }else{
        dom_var <- 't'
      }
      df_final %>%
        select(c("Law",'Alpha/Z0','Height [M]','Windspeed [m/s]','MoMM [m/s]')) %>%
        DT::datatable(df1,
                      rownames = F,
                      colnames = c("Law",'Alpha/Z0','Height [m]','Mean [m/s]','MoMM [m/s]'),
                      options = list(dom = dom_var,
                                     pageLength = 15,
                                     lengthChange = FALSE,
                                     columnDefs = list(list(className = 'dt-center', targets = "_all")),
                                     autoWidth = FALSE)
        ) %>%
        formatRound(c(4), 3)%>%
        #formatRound(c(2), 4)%>%
        formatRound(c(5), 3)%>%
        formatStyle(fontSize = "10pt", "Law",
                    fontWeight = 'bold',
                    backgroundColor = styleEqual(c("power", "log"),
                                                 c("#FAEBEB", "#F38F8F"))) %>%
        formatStyle(fontSize = "10pt", "Height [M]",
                    `text-align` = 'center',
                    fontWeight = 'bold') %>%
        formatStyle(fontSize = "10pt", "Alpha/Z0",
                    `text-align` = 'center',
                    fontWeight = 'bold',
                    backgroundColor = "#FAEBEB")%>%
        formatStyle(fontSize = "10pt",
                    "Windspeed [m/s]",
                    `text-align` = 'center',
                    fontWeight = 'bold',

                    background = styleColorBar(stylecolorlimit(df_final$`Windspeed [m/s]`), 'lightblue', angle = -90),
                    backgroundSize = '98% 80%',
                    backgroundRepeat = 'no-repeat',
                    backgroundPosition = 'center') %>%
        formatStyle(fontSize = "10pt", "MoMM [m/s]",
                    `text-align` = 'center',
                    fontWeight = 'bold',
                    background = styleColorBar(stylecolorlimit(unlist(df_final$`MoMM [m/s]`)), 'lightblue', angle = -90),
                    backgroundSize = '98% 80%',
                    backgroundRepeat = 'no-repeat',
                    backgroundPosition = 'center'
        )

    }, server = FALSE)

    output$ui_input_bydirection <- renderUI({
      showNotification("Loading..", type = "error", duration = 10)
      # receiver_email <- "vishal@sirpi.io"
      # get_prsid <- 173
      # na_type <- "without"
      # comb_selected<-"82_85"
      
      username_rec()->receiver_email
      windvista_con() -> con
      get_prsid()->get_prsid
      system_id <- get_prsid
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      system_id <- get_prsid
      
      query <- glue::glue("
    SELECT by_direction_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
      
      result <- dbGetQuery(con, query)
      
      s3_path_db <- result$by_direction_tab
      con %>%
        dbDisconnect()
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      
      if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
      
      s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
      if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
      
      # S3 object path — built to match what you showed is saved on S3
      s3_path_usr  <- paste0(s3_path_db,na_type,"/",comb_selected)

      # Define S3 object path (customize as needed)
      s3_object <- file.path(s3_path_usr, 
                             paste0("bydirection_tab_",comb_selected, ".zip"))
      
      # Local path where the ZIP will be saved (inside dir_path)
      local_zip_path <- file.path(dir_path, basename(s3_object))
      
      message("Will download from: s3://", s3_bucket, "/", s3_object)
      message("Will save locally to: ", local_zip_path)
      
      # Download + unzip with error handling
      tryCatch({
        # download ZIP from S3 to local_zip_path
        save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
        message("✅ Downloaded ZIP: ", local_zip_path)
        
        # unzip into dir_path (will preserve internal ZIP folders)
        unzip(zipfile = local_zip_path, exdir = dir_path)
        message("✅ Unzipped into: ", dir_path)
        
        # list extracted files
        extracted <- list.files(dir_path, recursive = TRUE)
        message("Files extracted (showing up to 200):")
        # print(head(extracted, 200L))
        
        
        
      }, error = function(e) {
        message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
      })
      
      file_path <- file.path(dir_path, "direction_threshold_rec_df.parquet")
      direction_threshold_rec_df <- read_parquet(file_path)
      direction_threshold_rec_df$month -> direction_threshold_rec

      shinyWidgets::pickerInput(
        inputId = "bydirection_select", label = NULL,
        choices = direction_threshold_rec,
        selected = direction_threshold_rec[1],
        options = list(`actions-box` = TRUE, `selected-text-format` = "count > 2",
                       `count-selected-text` = "{0}/{1} Directions",
                       height = 5),
        inline = FALSE,
        multiple = TRUE
      )



    })
    output$Bydirection_plot <- renderPlot({
      #showNotification("Loading..", type = "error", duration = 10)
      print("++++++++++++++++++++++first+++++++++++++++++++++++++++")
      tryCatch(
        {
          # receiver_email <- "vishal@sirpi.io"
          # get_prsid <- 173
          # na_type <- "without"
          # comb_selected<-"82_85"
          
          username_rec()->receiver_email
          get_prsid()->get_prsid
          
          
          if(input$drop_na_check == T){
            na_type <- "without"
          }else{
            na_type <- "with"
          }
          
          input$combination_select -> comb_selected
          dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
          
          file_path <- file.path(dir_path, "ws_bydirection.parquet")
          ws_bydirection <- read_parquet(file_path)
          
          
          file_path <- file.path(dir_path, "heights_rec.parquet")
          heights_rec <- read_parquet(file_path)
          heights_rec$heights_rec -> heights_rec
          
          file_path <- file.path(dir_path, "bydirection_predicted_transposed.parquet")
          bydirection_predicted_transposed <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "bydirection_predicted_transposed_ml.parquet")
          bydirection_predicted_transposed_ml <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "new_heights.parquet")
          new_heights <- read_parquet(file_path)
          new_heights$new_heights -> new_heights
          
          file_path <- file.path(dir_path, "bydirection_master_filtered.parquet")
          bydirection_master_filtered <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "hts_for_computation.parquet")
          hts_for_computation <- read_parquet(file_path)
          hts_for_computation_reactive <- hts_for_computation$hts_for_computation
          
          if(!is.null(input$bydirection_select)){

            bydirection_select_input() ->> input.bydirection_select
            heights_rec -> heights

            ws_bydirection %>%
              filter(direction %in% input.bydirection_select) ->> ws_bydirection_filtered

            bydirection_predicted_transposed %>%
              left_join(ws_bydirection %>%
                          dplyr::select(direction,direction_id) %>%
                          unique(),
                        by = "direction_id") %>%
              mutate(law = law %>%
                       factor() %>%
                       fct_recode("Power Law" = "predicted_wind_speeds_pl",
                                  "Log Law" = "predicted_wind_speeds_ll")) %>%
              filter(direction %in% input.bydirection_select) ->> bydirection_predicted_transposed_filtered

            bydirection_predicted_transposed_ml %>%
              left_join(ws_bydirection %>%
                          select(direction,direction_id) %>%
                          unique(),
                        by = "direction_id") %>%
              filter(direction  %in% input.bydirection_select) ->> bydirection_predicted_transposed_filtered_ml
            if(is.na(new_heights)){
              new_height <- 0
            }else{
              new_height <- new_heights
            }

            if(nrow(bydirection_master_filtered) == 0){
              system_name <- system_name_constant()
              ws_bydirection_filtered %>%
                create_bydirection_plot(bydirection_predicted_transposed_filtered,
                                        bydirection_predicted_transposed_filtered_ml,
                                        heights,hts_for_computation_reactive,
                                        new_height,system_name,"") -> bydirection_plot
            }else{
              system_name <- system_name_constant()
              ws_bydirection_filtered %>%
                create_bydirection_plot_pl(bydirection_predicted_transposed_filtered,
                                           bydirection_predicted_transposed_filtered_ml,
                                           heights,hts_for_computation_reactive,
                                           new_height,system_name,"") -> bydirection_plot
            }

            bydirection_plot
          }else{
            ggplot() +
              labs(title = "Please select direction")
          }

        },
        error = function(e) {
          print("Bydirection_plot Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          ggplot()
        }
      )
    })
    output$bydirection_plot_alpha_value1 <- renderDataTable({
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      
      
      file_path <- file.path(dir_path, "new_heights.parquet")
      new_heights <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "bydirection_momm.parquet")
      bydirection_momm <- read_parquet(file_path)
      
      new_heights$new_heights -> input.select_height

      bydirection_momm -> data_tab
      data_tab %>%
        mutate(Law=Law %>% str_to_title()) %>%
        mutate(Law = factor(Law, levels = c("Power", "Log"))) %>%
        arrange(Law, `Height [M]`)->data_tab
      if(nrow(data_tab)>14){
        dom_var <- 'tp'
      }else{
        dom_var <- 't'
      }
      data_tab%>%
        datatable(
          rownames = F,
          colnames = c("Law",'Height [m]','Mean [m/s]','MoMM [m/s]'),
          options = list(dom = dom_var,pageLength = 15,
                         scrollX = TRUE,
                         lengthChange = FALSE,
                         columnDefs = list(list(className = 'dt-center', targets = "_all")),
                         autoWidth = FALSE)
        ) %>%
        formatStyle(fontSize = "8pt", "Law",
                    fontWeight = 'bold',
                    fontFamily="Verdana",
                    backgroundColor = styleEqual(c("Power", "Log"),
                                                 c("#FAEBEB", "#F38F8F"))) %>%
        formatRound(c(3), 3)%>%
        formatRound(c(4), 3)%>%

        formatStyle(fontSize = "8pt", "Height [M]",
                    `text-align` = 'center',
                    fontFamily="Verdana",
                    fontWeight = 'bold') %>%
        formatStyle(fontSize = "8pt",
                    "Windspeed [m/s]",
                    `text-align` = 'center',
                    fontFamily="Verdana",
                    fontWeight = 'bold',

                    background = styleColorBar(stylecolorlimit(data_tab$`Windspeed [m/s]`), 'lightblue', angle = -90),
                    backgroundSize = '98 80%',
                    backgroundRepeat = 'no-repeat',
                    backgroundPosition = 'center') %>%
        formatStyle(fontSize = "10pt", "MoMM [m/s]",
                    `text-align` = 'center',
                    fontWeight = 'bold',
                    background = styleColorBar(stylecolorlimit(data_tab$`MoMM [m/s]`), 'lightblue', angle = -90),
                    backgroundSize = '98% 80%',
                    backgroundRepeat = 'no-repeat',
                    backgroundPosition = 'center')
    },server = FALSE)

    output$bydirection_table <- renderUI({
      print("++++++++++++++fourth+++++++++++++++++++")
      if(!is.null(req(input$combination_select))){
        DTOutput("bydirection_plot_alpha_value1") %>% withSpinner()
      }
    })

    output$bydirection_plot_alpha_value2 <- renderDataTable({
      print("++++++++++++++++++second+++++++++++++++++++++")
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "bydirection_master.parquet")
      bydirection_master <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "direction_threshold_rec_df.parquet")
      direction_threshold_rec_df <- read_parquet(file_path)
      direction_threshold_rec <- direction_threshold_rec_df$month
      
      file_path <- file.path(dir_path, "new_heights.parquet")
      new_heights <- read_parquet(file_path)
      new_heights <- new_heights$new_heights
      select_height <- new_heights 
      
      
      bydirection_master %>%
        create_value_box_alpha_z0_bydirection_filtered(direction_threshold_rec,
                                                       length(select_height))
    }, server = FALSE)

    output$Bydirection_diurinal_plot <- renderPlot({
      print("+++++++++++++++fifth++++++++++++++")
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "bydirection_master.parquet")
      bydirection_master <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
      max_height_sensor_name_optimal_table_rec_df <- read_parquet(file_path)
      max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_df$value
      
      system_name <- system_name_constant()
      bydirection_master %>%
        filter(direction !="NA") %>%
        create_bydirection_diurnal_master(max_height_sensor_name_optimal_table_rec) -> bydirection_diurnal_master
      bydirection_diurnal_master %>%
        create_bydirection_diurnal_plot(system_name,"")
    })

    output$bydirection_grid_plot <- renderUI({
      
      # receiver_email <- "vishal@sirpi.io"
      # get_prsid <- 173
      # na_type <- "without"
      # comb_selected<-"82_85"
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      
      
      file_path <- file.path(dir_path, "direction_threshold_rec_df.parquet")
      direction_threshold_rec_df <- read_parquet(file_path)
      direction_threshold_rec_df$month -> direction_threshold_rec
      
      box(width= 12,
          fluidRow(
            column(3,
                   pickerInput(
                     inputId = "bydirection_select1", label = NULL,
                     choices = direction_threshold_rec,
                     selected = direction_threshold_rec[1],
                     options = list(`actions-box` = TRUE, `selected-text-format` = "count > 2",
                                    `count-selected-text` = "{0}/{1} Directions",
                                    height = 5,
                                    `live-search`=TRUE),
                     multiple = TRUE
                   )
            ),
            column(4,
                   sliderInput("bin3", "Select bin size",
                               min = 40,
                               max = 120,
                               value = 80)
            )
          ),

          plotOutput("Bydirection_grid_plot",height = 500) %>% withSpinner(),
          title = "Direction Histogram Plot",
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          height = "680px",
          collapsed = FALSE)
    })
    output$Bydirection_grid_plot <- renderPlot({
      print("+++++++++++++++++++sixth++++++++++++++++++")
      
      # receiver_email <- "vishal@sirpi.io"
      # get_prsid <- 173
      # na_type <- "without"
      # comb_selected<-"82_85"
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
      input_alpha_ridge_df <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "ts_master.parquet")
      ts_master <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "winddata_mean.parquet")
      winddata_mean <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
      max_height_sensor_name_optimal_table_rec_df <- read_parquet(file_path)
      max_height_sensor_name_optimal_table_rec_df$value -> max_height_sensor_name_optimal_table_rec
      
      file_path <- file.path(dir_path, "wdcheck.parquet")
      wdcheck <- read_parquet(file_path)
      
      
      if(nrow(wdcheck) != 0) {
        input.alpha <- input_alpha_ridge_df$value
        print("__________entered if loop___")
        ts_master -> ts_master
        system_name <- system_name_constant()
        req(input$bin3) -> input.bin3
        req(bydirection_select_freq_input()) -> input.bydirection_select1
        max_height_sensor_name_optimal_table_rec -> max_height_sensor_name_optimal_table

        ts_master %>%
          create_grid_plot_selected_bydirection_max_ht(winddata_mean,
                                                       input.alpha,
                                                       input.bin3,
                                                       input.bydirection_select1,
                                                       max_height_sensor_name_optimal_table,system_name,"") -> grid_plot_selected_bydirection_max_ht


        tryCatch(
          {
            if(!is.null(input$bydirection_select1)){
              grid_plot_selected_bydirection_max_ht

            }else{
              ggplot() +
                labs(title = "Please select direction")
            }

          },
          error = function(e) {
            print("Bydirection_grid_plot Failed")
            cat("ERROR :",conditionMessage(e), "\n")
            ggplot()
          }
        )
      } else {
        ggplot() +
          labs(title = "NO VALID WD SENSOR")
      }
    })

    # observeEvent({
      # list(input$bydirection_select1, input$bin3)},{
      #   # if(req(click_event$x) != 0 & length(req(windsensor_input()))> 1){
      #   
      #   print("+++++++++++++++++++sixth++++++++++++++++++")
      #   
      #   # receiver_email <- "vishal@sirpi.io"
      #   # get_prsid <- 173
      #   # na_type <- "without"
      #   # comb_selected<-"82_85"
      #   
      #   # receiver_email <- "vishal@sirpi.io"
      #   # get_prsid <- 173
      #   # na_type <- "without"
      #   # comb_selected<-"82_85"
      #   
      #   username_rec()->receiver_email
      #   get_prsid()->get_prsid
      #   system_id <- get_prsid
      #   
      #   if(input$drop_na_check == T){
      #     na_type <- "without"
      #   }else{
      #     na_type <- "with"
      #   }
      #   
      #   path_vals <- s3_path_rec()
      #   
      #   project_id        <- path_vals$project_id
      #   analysis_owner_id <- path_vals$analysis_owner_id
      #   org_id            <- path_vals$org_id
      #   project_owner_id  <- path_vals$project_owner_id
      #   analysis_id       <- path_vals$analysis_id    
      #   
      #   input$combination_select -> comb_selected
      #   dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      #   
      #   if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
      #   
      #   s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
      #   if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
      #   
      #   # S3 object path — built to match what you showed is saved on S3
      #   s3_path_usr  <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id, "/shear/","bydirection_tab/",na_type,"/",comb_selected)
      #   
      #   # Define S3 object path (customize as needed)
      #   s3_object <- file.path(s3_path_usr, 
      #                          paste0("bydirection_tab_",comb_selected, ".zip"))
      #   
      #   # Local path where the ZIP will be saved (inside dir_path)
      #   local_zip_path <- file.path(dir_path, basename(s3_object))
      #   
      #   message("Will download from: s3://", s3_bucket, "/", s3_object)
      #   message("Will save locally to: ", local_zip_path)
      #   
      #   # Download + unzip with error handling
      #   tryCatch({
      #     # download ZIP from S3 to local_zip_path
      #     save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
      #     message("✅ Downloaded ZIP: ", local_zip_path)
      #     
      #     # unzip into dir_path (will preserve internal ZIP folders)
      #     unzip(zipfile = local_zip_path, exdir = dir_path)
      #     message("✅ Unzipped into: ", dir_path)
      #     
      #     # list extracted files
      #     extracted <- list.files(dir_path, recursive = TRUE)
      #     message("Files extracted (showing up to 200):")
      #     # print(head(extracted, 200L))
      #     
      #   }, error = function(e) {
      #     message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
      #   })
      #   
      #   file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
      #   input_alpha_ridge_df <- read_parquet(file_path)
      #   
      #   file_path <- file.path(dir_path, "ts_master.parquet")
      #   ts_master <- read_parquet(file_path)
      #   
      #   file_path <- file.path(dir_path, "winddata_mean.parquet")
      #   winddata_mean <- read_parquet(file_path)
      #   
      #   file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
      #   max_height_sensor_name_optimal_table_rec_df <- read_parquet(file_path)
      #   max_height_sensor_name_optimal_table_rec_df$value -> max_height_sensor_name_optimal_table_rec
      #   
      #   file_path <- file.path(dir_path, "wdcheck.parquet")
      #   wdcheck <- read_parquet(file_path)
      # 
      #   if(nrow(wdcheck) != 0) {
      #     input.alpha <- input_alpha_ridge_df$value
      #     system_name <- system_name_constant()
      #     req(input$bin3) -> input.bin3
      #     req(bydirection_select_freq_input()) -> input.bydirection_select1
      #     max_height_sensor_name_optimal_table_rec -> max_height_sensor_name_optimal_table
      # 
      #     ts_master %>%
      #       create_grid_plot_selected_bydirection_max_ht(winddata_mean,
      #                                                    input.alpha,
      #                                                    input.bin3,
      #                                                    input.bydirection_select1,
      #                                                    max_height_sensor_name_optimal_table,system_name,"") -> grid_plot_selected_bydirection_max_ht
      # 
      #     if(length(input.bydirection_select1) == 16){
      #       plot_ht <- 600
      #     }
      #     if(0 < length(input.bydirection_select1) && length(input.bydirection_select1) <= 6){
      #       plot_ht <- 600
      #     }
      #     if(6 < length(input.bydirection_select1) && length(input.bydirection_select1) < 16){
      #       plot_ht <- 600
      #     }
      # 
      #     output$Bydirection_grid_plot <- renderPlot({
      #       tryCatch(
      #         {
      #           if(!is.null(input$bydirection_select1)){
      #             grid_plot_selected_bydirection_max_ht
      # 
      #           }else{
      #             ggplot() +
      #               labs(title = "Please select direction")
      #           }
      # 
      #         },
      #         error = function(e) {
      #           ggplot()
      #         }
      #       )
      #     },height = plot_ht)
      #   } else {
      #     output$Bydirection_grid_plot <- renderPlot({
      #       ggplot() +
      #         labs(title = "NO VALID WD SENSOR")
      # 
      #     })
      #   }
      #   # }
      # })

    output$alpha_table_direction <- renderDataTable({
      print("+++++++++++++++++++third++++++++++++++++++++")
      
      windvista_con() -> con
      get_prsid() -> get_prsid
      
      query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
      
      result <- dbGetQuery(con, query)
      
      alpha_limit <- result$alpha_limit
      
      input.alpha <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
      con %>%
        dbDisconnect()
      
      if(length(isolate(CheckboxGroupInput.windsensor()))>= 1){

        if(length(isolate(input$combination_select))!= 0) {
          alpha_Table_Direction() -> data_table
          dir_order <- c("N","NNE","NE","ENE","E","ESE","SE","SSE","S","SSW","SW","WSW","W","WNW","NW","NNW")
          
          data_table <- data_table[, c("X1", dir_order)]
          
          data_table %>% select(-c('X1')) -> data_table_brks
          # input.alpha <- req(vals$alpha) %>% as.numeric()
          data_table %>%
            filter(X1 == "Alpha Count Below 0") -> below_0

          # data_table_brks["Alpha Count Below 0",] -> below_0
          data.frame(t(below_0)) -> below_0_transpose
          as.numeric(levels(unlist(below_0_transpose))[unlist(below_0_transpose)]) -> brks_data_below_0

          data_table %>%
            filter(X1 == "Alpha Count Over 1.3") -> below_0.3

          # data_table_brks["Alpha Count Over 0.3",] -> below_0.3
          data.frame(t(below_0.3)) -> below_0.3_transpose
          as.numeric(levels(unlist(below_0.3_transpose))[unlist(below_0.3_transpose)]) -> brks_data_below_0.3

          brks <- quantile(c(brks_data_below_0,brks_data_below_0.3), probs = seq(0, 1, .20), na.rm = TRUE)
          pastelPalette <- c(
            "#b41e4e", 
            "#ef4c24", 
            "#f07423", 
            "#f3b01c", 
            "#f7d718", 
            "#c9c82c", 
            "#9cb33b",
            "#86ced3",
            "#48b9b8",
            "#0082a1",
            "#005679",
            "#04355e"
          )
          
          colfunc <- colorRampPalette(pastelPalette)
          col <- colfunc(length(brks) + 1)
          # data_table$X1[3]=paste0("Alpha Count Below",min(input.alpha))
          data_table$X1[2]=paste0("Alpha Count Over",input.alpha[2])
          data_table$X1[3]=paste0("Alpha Count Below",input.alpha[1])

          data_table <- data_table[-1, ]
          datatable(data_table,colnames = c(" ", colnames(data_table)[2:length(colnames(data_table))]) ,
                    rownames = FALSE, options = list(
                      dom = "t",
                      pageLength = 12,
                      lengthChange= FALSE,
                      scrollX = TRUE)
          )%>%

            formatStyle(colnames(data_table),
                        fontSize = '10pt',
                        `text-align` = 'center',
                        fontWeight = 'bold',
                        backgroundColor = styleInterval(brks,col))

        }

      }
    },server = FALSE)



    output$bydirection_proportion <- renderPlot({
      print("++++++++++++++++++++seventh++++++++++++++++")
      
      # receiver_email <- "vishal@sirpi.io"
      # get_prsid <- 173
      # na_type <- "without"
      # comb_selected<-"82_85"
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bydirection_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "ts_master.parquet")
      ts_master <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
      max_height_sensor_name_optimal_table_rec_df <- read_parquet(file_path)
      max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_df$value
      
      file_path <- file.path(dir_path, "wdcheck.parquet")
      wdcheck <- read_parquet(file_path)      
      
      if(nrow(wdcheck) != 0) {
        if(length(req(CheckboxGroupInput.windsensor()))>= 1){
          system_name <- system_name_constant()
          ts_master %>%
            create_proportion_graph_bydirection(max_height_sensor_name_optimal_table_rec,system_name,"") -> plot1
          plot1
        }
      } else {
        ggplot() +
          labs(title = "NO VALID WD SENSOR")
      }
    })

    output$Bydirection_wind_rose <- renderPlot({
      print("++++++++++++++++++eighth+++++++++++++++++")
      Bydirection_wind_rose_reac()
    })

  }

  # observe({
  #   
  #   library(later)
  #   
  #   later::later(function() {
  #     shinyalert::closeAlert()
  #     print(":;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;")
  #   }, delay = 3)
  #   
  #   
  #   # if(length(req(windsensor_input()))> 1){
  #   # 
  #   #   by_month_hour_master() %>%
  #   #     create_alpha_z0_master() -> alpha_z0_master
  #   # 
  #   #   alpha_z0_master %>%
  #   #     create_matrix_alpha_filtered_report(month_threshold_rec(),hour_threshold_rec()) -> matrix_alpha_filtered_report
  #   # 
  #   # 
  #   #   click_event$bymonthhourtable <- matrix_alpha_filtered_report
  #   #   shinyalert::closeAlert()
  #   # }else{
  #   #   shinyalert("Oops10!", "Please select atleast 2 anemometers", type= "info", closeOnEsc = TRUE, closeOnClickOutside = TRUE)
  #   # }
  # })
  
  
  {
    output$test1 <-renderUI({
      showNotification("Loading..", type = "error", duration = 10)
      username_rec()->receiver_email
      get_prsid()->get_prsid
      windvista_con() -> con
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
      
      if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
      
      s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
      if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
      
      system_id <- get_prsid
      
      query <- glue::glue("
    SELECT by_month_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
      
      result <- dbGetQuery(con, query)
      
      s3_path_db <- result$by_month_tab
      con %>%
        dbDisconnect()
      s3_path_usr  <- paste0(s3_path_db,na_type,"/",comb_selected)
      # Define S3 object path (customize as needed)
      s3_object <- file.path(s3_path_usr, 
                             paste0("bymonth_tab_",comb_selected, ".zip"))
      
      # S3 object path — built to match what you showed is saved on S3
      # s3_object <- file.path("session", receiver_email, get_prsid,
      #                        "byMonth_tab",na_type, comb_selected,
      #                        paste0("byMonth_plot_", comb_selected, ".zip"))
      
      # Local path where the ZIP will be saved (inside dir_path)
      local_zip_path <- file.path(dir_path, basename(s3_object))
      
      message("Will download from: s3://", s3_bucket, "/", s3_object)
      message("Will save locally to: ", local_zip_path)
      
      # Download + unzip with error handling
      tryCatch({
        # download ZIP from S3 to local_zip_path
        save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
        message("✅ Downloaded ZIP: ", local_zip_path)
        
        # unzip into dir_path (will preserve internal ZIP folders)
        unzip(zipfile = local_zip_path, exdir = dir_path)
        message("✅ Unzipped into: ", dir_path)
        
        # list extracted files
        extracted <- list.files(dir_path, recursive = TRUE)
        message("Files extracted (showing up to 200):")
        # print(head(extracted, 200L))
        
        
        
      }, error = function(e) {
        message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
      })
      
      file_path <- file.path(dir_path, "month_threshold_rec_df.parquet")
      month_threshold_rec_df <- read_parquet(file_path)
      month_threshold_rec_df$month->month_threshold_rec
      
      box(width =12,
          fluidRow(column(3,
                          pickerInput(
                            inputId = "bymonth_select", label = NULL,
                            choices = month_threshold_rec,
                            selected = month_threshold_rec[1],
                            options = list(`actions-box` = TRUE, `selected-text-format` = "count > 2",
                                           `count-selected-text` = "{0}/{1} Directions",
                                           height = 5,
                                           `live-search`=TRUE),
                            multiple = TRUE
                          )
          )
          ),
          tags$br(),
          plotOutput("bymonth_plot_display1", height = 500) %>% withSpinner(),
          title="By Month Plot",
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE)
    })

    output$bymonth_plot_display1 <- renderPlot({
      # showNotification("Loading..", type = "error", duration = 10)
      
      tryCatch(
        {
          # receiver_email <- "vishal@sirpi.io"
          # get_prsid <- 173
          # comb_selected <- "80_85"
          # na_type <- "without"
          
          
          username_rec()->receiver_email
          get_prsid()->get_prsid
          
          
          if(input$drop_na_check == T){
            na_type <- "without"
          }else{
            na_type <- "with"
          }
          
          input$combination_select -> comb_selected
          dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
          
          
          file_path <- file.path(dir_path, "bymonth_predicted_transposed_filtered_ml.parquet")
          bymonth_predicted_transposed_filtered_ml <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "bymonth_predicted_transposed_filtered.parquet")
          bymonth_predicted_transposed_filtered <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "heights_rec.parquet")
          heights_rec <- read_parquet(file_path)
          heights_rec$heights_rec->heights_rec
          
          file_path <- file.path(dir_path, "hts_for_computation.parquet")
          hts_for_computation <- read_parquet(file_path)
          hts_for_computation$hts_for_computation->hts_for_computation_reactive
          
          file_path <- file.path(dir_path, "new_heights.parquet")
          new_heights <- read_parquet(file_path)
          new_heights$new_heights->new_heights
          
          file_path <- file.path(dir_path, "bymonth_master_filtered.parquet")
          bymonth_master_filtered <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "ws_bymonth.parquet")
          ws_bymonth_sup<<- ws_bymonth <- read_parquet(file_path)
          
          if(!is.null(input$bymonth_select)){
            if(length(req(CheckboxGroupInput.windsensor())) >= 1){
              req(bymonth_select_input()) ->> input.bymonth_select
              heights_rec -> heights

              if(is.na(new_heights)){
                new_height <- 0
              }else{
                new_height <- new_heights
              }
              ws_bymonth %>%
                filter(month %in% input.bymonth_select) -> ws_bymonth_filtered
              bymonth_predicted_transposed_filtered %>% 
                filter(month %in% req(bymonth_select_input()))->bymonth_predicted_transposed_filtered
              
              bymonth_predicted_transposed_filtered_ml %>% 
                filter(month  %in% req(bymonth_select_input()))->bymonth_predicted_transposed_filtered_ml

              if(nrow(bymonth_master_filtered) == 0){
                system_name <- system_name_constant()
                ws_bymonth_filtered %>%
                  create_bymonth_plot(bymonth_predicted_transposed_filtered,
                                      bymonth_predicted_transposed_filtered_ml,
                                      heights,
                                      hts_for_computation_reactive,
                                      new_height,system_name,"")

              }else{
                system_name <- system_name_constant()
                ws_bymonth_filtered %>%
                  create_bymonth_plot_pl(bymonth_predicted_transposed_filtered,
                                         bymonth_predicted_transposed_filtered_ml,
                                         heights,
                                         hts_for_computation_reactive,
                                         new_height,system_name,"")
              }
            }
          }else{
            ggplot() +
              labs(title = "Please select Month")
          }

        },
        error = function(e) {
          print("bymonth_plot Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          ggplot()
        }
      )
    })

    output$bymonth_plot_alpha_value2 <- renderDataTable({
      
      # receiver_email <- "vishal@sirpi.io"
      # get_prsid <- 173
      # na_type <- "without"
      # comb_selected<-"82_85"
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
      
        # if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
        # 
        # s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
        # if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
        # 
        # # S3 object path — built to match what you showed is saved on S3
        # s3_object <- file.path("session", receiver_email, get_prsid,
        #                        "byMonth_tab",na_type, comb_selected,
        #                        paste0("byMonth_plot_", comb_selected, ".zip"))
        # 
        # # Local path where the ZIP will be saved (inside dir_path)
        # local_zip_path <- file.path(dir_path, basename(s3_object))
        # 
        # message("Will download from: s3://", s3_bucket, "/", s3_object)
        # message("Will save locally to: ", local_zip_path)
        # 
        # # Download + unzip with error handling
        # tryCatch({
        #   # download ZIP from S3 to local_zip_path
        #   save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
        #   message("✅ Downloaded ZIP: ", local_zip_path)
        #   
        #   # unzip into dir_path (will preserve internal ZIP folders)
        #   unzip(zipfile = local_zip_path, exdir = getwd())
        #   message("✅ Unzipped into: ", dir_path)
        #   
        #   # list extracted files
        #   extracted <- list.files(dir_path, recursive = TRUE)
        #   message("Files extracted (showing up to 200):")
        #   # print(head(extracted, 200L))
        #   
        #   
        #   
        # }, error = function(e) {
        #   message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
        # })
        
                                        
        file_path <- file.path(dir_path, "alpha_table.parquet")
        alpha_table <- read_parquet(file_path)
        
        
        file_path <- file.path(dir_path, "bymonth_master.parquet")
        bymonth_master <- read_parquet(file_path)
    
        file_path <- file.path(dir_path, "month_threshold_rec_df.parquet")
        month_threshold_rec_df <- read_parquet(file_path)
        month_threshold_rec_df$month->month_threshold_rec
        

        
       
        
      print("++++++++++++first loading table+++++++++++++++++++")
      if(length(req(CheckboxGroupInput.windsensor()))>= 1){
        month_threshold_rec -> month_threshold
        bymonth_master %>%
          create_value_box_alpha_z0_bymonth_filtered(month_threshold) -> value_box_alpha_z0_bymonth
        value_box_alpha_z0_bymonth
      }

    }, server = FALSE)

    output$bymonth_table <- renderUI({
      
      
      
      
      print("++++++++++++++++++++++++++++ bymonth_table  +++++++++++++++++++++++++")
      select_height <- new_heights
      print("++++++++++++++++++++++req(select)++++++++++++++++++++++++++++++")
      if(!is.null(select_height)){
        DTOutput("bymonth_plot_alpha_value1",width = "100%") %>% withSpinner()
      }
    })

    output$bymonth_plot_alpha_value1 <- renderDataTable({
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "bymonth_master_filtered.parquet")
      bymonth_master_filtered <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "bymonth_momm.parquet")
      bymonth_momm <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "bymonth_master.parquet")
      bymonth_master <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "new_heights.parquet")
      new_heights <- read_parquet(file_path)
      new_heights$new_heights->new_heights
      
      print("++++++++++++++bymonth_plot_alpha_value1+++++++++++++++++++++++++++++")
      new_heights -> input.select_height
      
      if(nrow(bymonth_master_filtered) == 0){

        # df1 %>%  arrange(desc(Law)) -> df1
        # df1$MoMM = bymonth_momm
        bymonth_momm -> df1
        df1 %>%
          mutate(Law=Law %>% str_to_title()) %>%
          mutate(Law = factor(Law, levels = c("Power", "Log"))) %>%
          arrange(Law, `Height [M]`)->df1
        if(nrow(df1)>14){
          dom_var <- 'tp'
        }else{
          dom_var <- 't'
        }
        df1 %>%
          rename(`Height [m]`=`Height [M]`) %>%
          datatable(
            rownames = F,
            colnames = c("Law",'Height [m]','Mean [m/s]','MoMM [m/s]'),
            options = list(dom = dom_var,pageLength = 15,
                           scrollX = TRUE,
                           lengthChange = FALSE,
                           columnDefs = list(list(className = 'dt-center', targets = "_all")),
                           autoWidth = FALSE)
          ) %>%

          formatStyle(fontSize = "8pt", "Law",
                      fontWeight = 'bold',
                      fontFamily="Verdana",
                      backgroundColor = styleEqual(c("Power", "Log"),
                                                   c("#FAEBEB", "#F38F8F"))) %>%
          formatStyle(fontSize = "8pt", "Height [m]",
                      `text-align` = 'center',
                      fontFamily="Verdana",
                      fontWeight = 'bold') %>%
          formatRound(c(3), 3) %>%
          formatRound(c(4), 3) %>%
          formatStyle(fontSize = "8pt",
                      "Windspeed [m/s]",
                      `text-align` = 'center',
                      fontFamily="Verdana",
                      fontWeight = 'bold',
                      background = styleColorBar(stylecolorlimit(df1$`Windspeed [m/s]`), 'lightblue', angle = -90),
                      backgroundSize = '98 80%',
                      backgroundRepeat = 'no-repeat',
                      backgroundPosition = 'center') %>%
          formatStyle(fontSize = "10pt", "MoMM [m/s]",
                      `text-align` = 'center',
                      fontWeight = 'bold',
                      background = styleColorBar(stylecolorlimit(unlist(df1$`MoMM [m/s]`)), 'lightblue', angle = -90),
                      backgroundSize = '98% 80%',
                      backgroundRepeat = 'no-repeat',
                      backgroundPosition = 'center')-> value_box_ws_bymonth
      }else{
        bymonth_master %>%
          create_value_box_ws_pl(input.select_height) -> value_box_ws_bymonth
      }
      value_box_ws_bymonth

    }, server = FALSE)

    output$bymonth_ridge_plot_all_month <- renderPlot({
      tryCatch(
        {
          if(length(req(CheckboxGroupInput.windsensor()))>= 1){
            req(ridge_plot_all_month())
          }
        },
        error = function(e) {
          print("ridge_plot_all_month Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          ggplot()
        }
      )
    })

    output$alpha_table_bymonth_ridge <- renderDataTable({
      
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
      input_alpha_ridge_df <- read_parquet(file_path)
      input_alpha_ridge_df$value -> input_alpha_ridge
      
      file_path <- file.path(dir_path, "alpha_table.parquet")
      alpha_table <- read_parquet(file_path)
      
      
      
      input.alpha <- input_alpha_ridge
      
      if(length(req(CheckboxGroupInput.windsensor()))>= 1){

        if(length(req(input$combination_select))!= 0) {
          alpha_table -> data_table
          data_table %>% select(-c('X1')) -> data_table_brks
          data_table %>%
            filter(X1 == "Alpha Count Below 0") -> below_0

          # data_table_brks["Alpha Count Below 0",] -> below_0
          data.frame(t(below_0)) -> below_0_transpose
          as.numeric(levels(unlist(below_0_transpose))[unlist(below_0_transpose)]) -> brks_data_below_0

          data_table %>%
            filter(X1 == "Alpha Count Over 1.3") -> below_0.3


          # data_table_brks["Alpha Count Over 0.3",] -> below_0.3
          data.frame(t(below_0.3)) -> below_0.3_transpose
          as.numeric(levels(unlist(below_0.3_transpose))[unlist(below_0.3_transpose)]) -> brks_data_below_0.3

          brks <- quantile(c(brks_data_below_0,brks_data_below_0.3), probs = seq(0, 1, .20), na.rm = TRUE)
          pastelPalette <- c(
            "#b41e4e",
            "#ef4c24",
            "#f07423",
            "#f3b01c",
            "#f7d718",
            "#c9c82c",
            "#9cb33b",
            "#86ced3",
            "#48b9b8",
            "#0082a1",
            "#005679",
            "#04355e"
          )
          
          colfunc <- colorRampPalette(pastelPalette)
          col <- colfunc(length(brks) + 1)
          data_table$X1[1]=paste0("Alpha Count Over",input.alpha[2])
          data_table$X1[2]=paste0("Alpha Count Below ",input.alpha[1])
          datatable(data_table,colnames = c(" ", colnames(data_table)[2:length(colnames(data_table))]) ,
                    rownames = FALSE, options = list(
                      dom = "t",
                      pageLength = 12,
                      lengthChange= FALSE)
          )%>%

            formatStyle(colnames(data_table),
                        fontSize = '10pt',
                        `text-align` = 'center',
                        fontWeight = 'bold',
                        backgroundColor = styleInterval(brks,col))

        }

      }
    },server = FALSE)

    output$alpha_bar_graph <- renderPlot({
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
      max_height_sensor_name_optimal_table_rec_df<-read_parquet(file_path)
      max_height_sensor_name_optimal_table_rec_df$value->max_height_sensor_name_optimal_table_rec
      
      file_path <- file.path(dir_path, "month_threshold_rec_df.parquet")
      month_threshold_rec_df <- read_parquet(file_path)
      month_threshold_rec_df$month->month_threshold_rec
      
      file_path <- file.path(dir_path, "bymonth_master.parquet")
      bymonth_master <- read_parquet(file_path)
      
      
      max_height_sensor_name_optimal_table <- max_height_sensor_name_optimal_table_rec
      
      if(length(req(CheckboxGroupInput.windsensor()))>= 1){
        print("bymonth_alpha_bar_graph")
        system_name <- system_name_constant()
        month_threshold_rec -> month_threshold
        create_bymonth_alpha_bar_graph(bymonth_master,
                                       max_height_sensor_name_optimal_table,
                                       month_threshold,system_name,"ByMonth alpha plot")
      }
    })

    output$Alpha_values_by_month <-renderUI({
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
      
      
      file_path <- file.path(dir_path, "month_threshold_rec_df.parquet")
      month_threshold_rec_df <- read_parquet(file_path)
      month_threshold_rec_df$month->month_threshold_rec
      
      tags$div(
        fluidRow(
          box(width= 12,
              fluidRow(
                column(3,
                       tags$br(),
                       pickerInput(
                         inputId = "bymonth_select_ridge", label = NULL,
                         choices = month_threshold_rec,
                         selected = month_threshold_rec[1],
                         options = list(`actions-box` = TRUE, `selected-text-format` = "count > 2",
                                        `count-selected-text` = "{0}/{1} Months",
                                        height = 5,
                                        `live-search`=TRUE),
                         multiple = TRUE
                       )
                ),
                column(3,
                       sliderInput(
                         "bin_frequency_bymonth",
                         label = "Select Bin Size",
                         min = 40,
                         max = 120,
                         value = 80
                       )
                )
              ),
              tags$br(),
              plotOutput("ridge_bymonth",height=600) %>% withSpinner(),
              title="Monthly Histogram Plot",
              status = "primary", solidHeader = TRUE, collapsible = TRUE,collapsed = FALSE)
        )
      )
    })

    output$ridge_bymonth <- renderPlot({
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "bymonth_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
      input_alpha_ridge_df <- read_parquet(file_path)
      input_alpha_ridge_df$value -> input_alpha_ridge
      
      file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
      max_height_sensor_name_optimal_table_rec_df<-read_parquet(file_path)
      max_height_sensor_name_optimal_table_rec_df$value->max_height_sensor_name_optimal_table_rec
      
      file_path <- file.path(dir_path, "ts_master.parquet")
      ts_master <- read_parquet(file_path)

      input.alpha <- input_alpha_ridge

      max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec
      
      tryCatch(
        {
          if(!is.null(input$bymonth_select_ridge)){
            if(length(req(CheckboxGroupInput.windsensor()))>= 1){
              system_name <- system_name_constant()
              ts_master  %>%
                create_grid_plot_selected_bymonth_max_ht(req(input$bin_frequency_bymonth),
                                                         input.alpha,
                                                         req(bymonth_select_ridge_input()),
                                                         max_height_sensor_name_optimal_table_rec,system_name,"")

            }
          }else{
            ggplot() +
              labs(title = "Please select Month")
          }

        },
        error = function(e) {
          print("ridge_bymonth Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          ggplot()
        }
      )

    })

  }

  #by hour plots and tables
  {

    output$ui_input_byhour <- renderUI({
      print("+++++++++++++++++output$ui_input_byhour+++++++++++++++++++++")
      showNotification("Loading..", type = "error", duration = 10)
      username_rec()->receiver_email
      get_prsid()->get_prsid
      system_id <- get_prsid
      windvista_con() -> con
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      system_id <- get_prsid
      
      query <- glue::glue("
    SELECT by_hour_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
      
      result <- dbGetQuery(con, query)
      
      s3_path_db <- result$by_hour_tab
      con %>%
        dbDisconnect()
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
      
      if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
      
      s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
      if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
      
      # S3 object path — built to match what you showed is saved on S3
      s3_path_usr  <- paste0(s3_path_db,na_type,"/",comb_selected)
      
      # Define S3 object path (customize as needed)
      s3_object <- file.path(s3_path_usr, 
                             paste0("byhour_tab_",comb_selected, ".zip"))
      
      # Local path where the ZIP will be saved (inside dir_path)
      local_zip_path <- file.path(dir_path, basename(s3_object))
      
      message("Will download from: s3://", s3_bucket, "/", s3_object)
      message("Will save locally to: ", local_zip_path)
      
      # Download + unzip with error handling
      tryCatch({
        # download ZIP from S3 to local_zip_path
        save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
        message("✅ Downloaded ZIP: ", local_zip_path)
        
        # unzip into dir_path (will preserve internal ZIP folders)
        unzip(zipfile = local_zip_path, exdir = dir_path)
        message("✅ Unzipped into: ", dir_path)
        
        # list extracted files
        extracted <- list.files(dir_path, recursive = TRUE)
        message("Files extracted (showing up to 200):")
        # print(head(extracted, 200L))
        
        
        
      }, error = function(e) {
        message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
      })
      
      file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
      hour_threshold_rec_df <- read_parquet(file_path)
      hour_threshold_rec <- hour_threshold_rec_df$hour
      
      pickerInput(
        inputId = "byhour_select", label = NULL,
        choices = hour_threshold_rec,
        selected = hour_threshold_rec[1],
        options = list(`actions-box` = TRUE, `selected-text-format` = "count > 2",
                       `count-selected-text` = "{0}/{1} Directions",
                       height = 5,
                       `live-search`=TRUE),
        multiple = TRUE
      )

    })


    output$alpha_table_hour <- renderDataTable({

    print("++++++++++++++++++++++output$alpha_table_hour++++++++++++++++++++++")
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
      input_alpha_ridge_df <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "alpha_Table_Hour.parquet")
      alpha_Table_Hour <- read_parquet(file_path)


      if(length(isolate(CheckboxGroupInput.windsensor()))>= 1){

        if(length(isolate(input$combination_select))!= 0) {

          alpha <- input_alpha_ridge_df$value

          alpha_Table_Hour -> data_table

          data_table %>% select(-c('X1')) -> data_table_brks

          input.alpha <- alpha

          data_table %>%
            filter(X1 == "Alpha Count Below 0") -> below_0

          # data_table_brks["Alpha Count Below 0",] -> below_0
          data.frame(t(below_0)) -> below_0_transpose
          as.numeric(levels(unlist(below_0_transpose))[unlist(below_0_transpose)]) -> brks_data_below_0

          data_table %>%
            filter(X1 == "Alpha Count Over 1.3") -> below_0.3

          # data_table_brks["Alpha Count Over 0.3",] -> below_0.3
          data.frame(t(below_0.3)) -> below_0.3_transpose
          as.numeric(levels(unlist(below_0.3_transpose))[unlist(below_0.3_transpose)]) -> brks_data_below_0.3

          brks <- quantile(c(brks_data_below_0,brks_data_below_0.3), probs = seq(0, 1, .20), na.rm = TRUE)
          # colfunc <- colorRampPalette(c("green", "red"))
          # col <- colfunc(7)
          # col <- paste(col,"88",sep ="")
          pastelPalette <- c(
              "#b41e4e",
              "#ef4c24",
              "#f07423",
              "#f3b01c",
              "#f7d718",
              "#c9c82c",
              "#9cb33b",
              "#86ced3",
              "#48b9b8",
              "#0082a1",
              "#005679",
              "#04355e"
          )
          
          colfunc <- colorRampPalette(pastelPalette)
          col <- colfunc(length(brks) + 1)
          data_table %>%
            mutate(X1 = as.character(X1)) %>%
            mutate(X1 = case_when(
              # row_number() == 2 ~ paste0("Alpha Count\nOver",max(input.alpha)),
              # row_number() == 3 ~ paste0("Alpha Count\nBelow 0"),
              row_number() == 2 ~ paste0("Alpha Count\nOver",input.alpha[2]),
              row_number() == 3 ~ paste0("Alpha Count\nBelow",input.alpha[1]),
              TRUE ~ X1
            )) -> data_table

          data_table %>%
            mutate(across(everything(), ~ as.character(.))) -> data_table
          colnames(data_table)<-data_table[1, ]
          data_table <- data_table[-1, ]
          datatable(data_table,colnames = c(colnames(data_table)[1:length(colnames(data_table))]) ,
                    rownames = FALSE, options = list(
                      dom = "t",
                      pageLength = 12,
                      lengthChange= FALSE,
                      scrollX = TRUE)
          )%>%

            formatStyle(colnames(data_table),
                        fontSize = '10pt',
                        `text-align` = 'center',
                        fontWeight = 'bold',
                        backgroundColor = styleInterval(brks,col))

        }

      }
    },server = FALSE)


    output$byhour_plot_home_tab <- renderPlot({
      #showNotification("Loading..", type = "error", duration = 10)
      print("++++++++++++++++output$byhour_plot_home_tab++++++++++++++++++++++")
      tryCatch(
        {
          
          # receiver_email <- "vishal@sirpi.io"
          # get_prsid <- 1350
          # na_type <- "without"
          # comb_selected <- "60_80_100_121"
          
          username_rec()->receiver_email
          get_prsid()->get_prsid
          
          
          if(input$drop_na_check == T){
            na_type <- "without"
          }else{
            na_type <- "with"
          }
          
          input$combination_select -> comb_selected
          dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
          
          file_path <- file.path(dir_path, "ws_byhour.parquet")
          ws_byhour <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "byhour_master_filtered_df.parquet")
          byhour_master_filtered_df <- read_parquet(file_path)
          byhour_master_filtered <- byhour_master_filtered_df
          
          file_path <- file.path(dir_path, "byhour_predicted_transposed.parquet")
          byhour_predicted_transposed <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "byhour_predicted_transposed_ml.parquet")
          byhour_predicted_transposed_ml <- read_parquet(file_path)
          
          file_path <- file.path(dir_path, "heights_rec.parquet")
          heights_rec <- read_parquet(file_path)
          heights_rec <- heights_rec$heights_rec
          
          file_path <- file.path(dir_path, "new_heights.parquet")
          new_heights <- read_parquet(file_path)
          new_heights <- new_heights$new_heights
          
          file_path <- file.path(dir_path, "hts_for_computation_reactive.parquet")
          hts_for_computation <- read_parquet(file_path)
          hts_for_computation_reactive <- hts_for_computation$hts_for_computation
          
          if(!is.null(input$byhour_select)){
            if(length(req(CheckboxGroupInput.windsensor()))>= 1){
              req(byhour_select_input()) -> input.byhour_select

              heights_rec -> heights

              ws_byhour %>%
                filter(hour %in% input.byhour_select) %>%
                mutate(hour = hour %>% factor()) -> ws_byhour_filtered

              byhour_predicted_transposed %>%
                left_join(ws_byhour %>%
                            select(hour,time_window_id) %>%
                            unique(),
                          by = "time_window_id") %>%
                mutate(law = law %>%
                         factor() %>%
                         fct_recode("Power Law" = "predicted_wind_speeds_pl",
                                    "Log Law" = "predicted_wind_speeds_ll")) %>%
                mutate(hour = hour %>% factor()) %>%
                filter(hour %in% input.byhour_select) -> byhour_predicted_transposed_filtered

              byhour_predicted_transposed_ml %>%
                left_join(ws_byhour %>%
                            select(hour,time_window_id) %>%
                            unique(),
                          by = "time_window_id") %>%
                mutate(law = law %>%
                         factor() %>%
                         fct_recode("Power Law" = "predicted_wind_speeds_pl",
                                    "Log Law" = "predicted_wind_speeds_ll")) %>%
                mutate(hour = hour %>% factor()) %>%
                filter(hour %in% input.byhour_select) -> byhour_predicted_transposed_ml_filtered


              if(is.na(new_heights)){
                new_height <- 0
              }else{
                new_height <- new_heights
              }

              if(nrow(byhour_master_filtered) == 0){
                system_name <- system_name_constant()
                ws_byhour_filtered %>%
                  create_byhour_plot(byhour_predicted_transposed_filtered,
                                     byhour_predicted_transposed_ml_filtered,heights,
                                     hts_for_computation_reactive,new_height,system_name,"")
              }else{
                system_name <- system_name_constant()
                ws_byhour_filtered %>%
                  create_byhour_plot_pl(byhour_predicted_transposed_filtered,
                                        byhour_predicted_transposed_ml_filtered,
                                        heights,hts_for_computation_reactive,
                                        new_height,system_name,"")
              }

            }
          }else{
            ggplot() +
              labs(title = "Please select Hour")
          }

        },
        error = function(e) {
          print("byhour_plot_home_tab Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          ggplot()
        }
      )
    })
  }
  {
    output$byhour_plot_alpha_value2 <- renderDataTable({
      print("++++++++++++++++++++++++output$byhour_plot_alpha_value2++++++++++++++++++++++++++")
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "byhour_master.parquet")
      byhour_master <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
      hour_threshold_rec_df <- read_parquet(file_path)
      hour_threshold_rec <- hour_threshold_rec_df$hour
      
      if(length(req(CheckboxGroupInput.windsensor()))>= 1){
        hour_threshold_rec -> hour_threshold

        byhour_master %>%
          create_value_box_alpha_z0_byhour_filtered(hour_threshold,length(req(input$combination_select)))
      }
    }, server = FALSE)

    output$byhour_table <- renderUI({
      print("++++++++++++++++output$byhour_table++++++++++++++++++++++++")
      if(!is.null(req(input$combination_select))){
        DTOutput("byhour_plot_alpha_value1") %>% withSpinner()
      }
    })

    output$byhour_plot_alpha_value1 <- renderDataTable({
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
      
      
      if(input$drop_na_check == T){
        na_type <- "without"
      }else{
        na_type <- "with"
      }
      
      input$combination_select -> comb_selected
      dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
      
      file_path <- file.path(dir_path, "byhour_master.parquet")
      byhour_master <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "byhour_momm.parquet")
      byhour_momm <- read_parquet(file_path)
      
      file_path <- file.path(dir_path, "new_heights.parquet")
      new_heights <- read_parquet(file_path)
      new_heights$new_heights -> new_heights
      
      file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
      hour_threshold_rec_df <- read_parquet(file_path)
      hour_threshold_rec <- hour_threshold_rec_df$hour
      
      file_path <- file.path(dir_path, "byhour_master_filtered_df.parquet")
      byhour_master_filtered_df <- read_parquet(file_path)
      byhour_master_filtered <- byhour_master_filtered_df 
      
      if(length(req(CheckboxGroupInput.windsensor()))>= 1){
        new_heights -> input.select_height
        hour_threshold_rec -> hour_threshold
        

        if(nrow(byhour_master_filtered) == 0 & (length(req(input$combination_select))!= 0)){
          byhour_momm->df1
          df1 %>%
            mutate(Law=Law %>% str_to_title()) %>%
            mutate(Law = factor(Law, levels = c("Power", "Log"))) %>%
            arrange(Law, `Height [M]`)->df1
          if(nrow(df1)>14){
            dom_var <- 'tp'
          }else{
            dom_var <- 't'
          }
          df1 %>%
            rename(`Height [m]`=`Height [M]`) %>%
            datatable(
              rownames = F,
              colnames = c("Law",'Height [m]','Mean [m/s]','MoMM [m/s]'),
              options = list(dom = dom_var,pageLength = 15,
                             scrollX = TRUE,
                             lengthChange = FALSE,
                             columnDefs = list(list(className = 'dt-center', targets = "_all")),
                             autoWidth = FALSE)
            ) %>%
            formatRound(c(4), 3)%>%
            formatStyle(fontSize = "8pt", "Law",
                        fontWeight = 'bold',
                        fontFamily="Verdana",
                        backgroundColor = styleEqual(c("power", "log"),
                                                     c("#FAEBEB", "#F38F8F"))) %>%
            formatStyle(fontSize = "8pt", "Height [m]",
                        `text-align` = 'center',
                        fontFamily="Verdana",
                        fontWeight = 'bold') %>%
            formatRound(c(3),3) %>%
            formatStyle(fontSize = "8pt",
                        "Windspeed [m/s]",
                        `text-align` = 'center',
                        fontFamily="Verdana",
                        fontWeight = 'bold',
                        background = styleColorBar(stylecolorlimit(df1$`Windspeed [m/s]`), 'lightblue', angle = -90),
                        backgroundSize = '98 80%',
                        backgroundRepeat = 'no-repeat',
                        backgroundPosition = 'center') %>%
            formatStyle(fontSize = "10pt", "MoMM [m/s]",
                        `text-align` = 'center',
                        fontWeight = 'bold',
                        background = styleColorBar(stylecolorlimit(df1$`MoMM [m/s]`), 'lightblue', angle = -90),
                        backgroundSize = '98% 80%',
                        backgroundRepeat = 'no-repeat',
                        backgroundPosition = 'center')
        }else{

          byhour_master %>%
            create_value_box_ws_pl(input.select_height )
        }


      }
    }, server = FALSE)

  }


  output$diurnal_plot_home_tab <- renderPlot({
    
    print("+++++++++++++++++output$diurnal_plot_home_tab+++++++++++++++++")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "byhour_master.parquet")
    byhour_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
    max_height_sensor_name_optimal_table_rec_df <- read_parquet(file_path)
    max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_df$value
    
    
    if(length(req(CheckboxGroupInput.windsensor()))>= 1){
      print("diurnal_master_plot")
      system_name <- system_name_constant()
      max_height_sensor_name_optimal_table_rec -> max_height_sensor_name_optimal_table
      byhour_master %>%
        create_diurnal_master(max_height_sensor_name_optimal_table) -> diurnal_master
      diurnal_master %>%
        create_diurnal_plot(system_name,"ByHour Diurnal Plot")
    }
  })

  powerlaw_exponent <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "byhour_winddata_mean_az.parquet")
    byhour_winddata_mean_az <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "by_month_hour_winddata_mean_az.parquet")
    by_month_hour_winddata_mean_az <- read_parquet(file_path)
    
    if(length(req(CheckboxGroupInput.windsensor()))>= 1){
      system_name <- system_name_constant()
      byhour_winddata_mean_az -> byhour_winddata_mean.az
      by_month_hour_winddata_mean_az -> by_month_hour_winddata_mean.az
      create_power_law_exponent_vs_hour(byhour_winddata_mean.az, by_month_hour_winddata_mean.az,system_name,"Wind Shear Profile")
    }
  })

  output$windshear_profile <- renderPlot({
    print("++++++++++++++++output$windshear_profile+++++++++++++++++++++++")
    powerlaw_exponent() -> Power_law_exponent_vs_hour
    Power_law_exponent_vs_hour
  })

  output$variation_alpha_byhour <- renderPlot({
    print("+++++++++++++++++++output$variation_alpha_byhour+++++++++++++++++++")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "ts_master.parquet")
    ts_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
    hour_threshold_rec_df <- read_parquet(file_path)
    hour_threshold_rec <- hour_threshold_rec_df$hour
    
    
    if(length(req(CheckboxGroupInput.windsensor()))>= 1){
      system_name <- system_name_constant()
      ts_master %>%
        create_variation_alpha_byhour( hour_threshold_rec,system_name,"")
    }
  })

  output$frequency_distribution_by_hour <-renderUI({
    print("+++++++++++++++++ output$frequency_distribution_by_hour++++++++++++++++++")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "byhour_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
    hour_threshold_rec_df <- read_parquet(file_path)
    hour_threshold_rec <- hour_threshold_rec_df$hour
    
    tags$div(
      fluidRow(
        box(width= 12,
            fluidRow(
              column(3,
                     pickerInput(
                       inputId = "byhour_select_freq", label = NULL,
                       choices = hour_threshold_rec,
                       selected = hour_threshold_rec[1],
                       options = list(`actions-box` = TRUE, `selected-text-format` = "count > 2",
                                      `count-selected-text` = "{0}/{1} Hours",
                                      height = 5,
                                      `live-search`=TRUE),
                       multiple = TRUE
                     )

              ),
              column(3,
                     sliderInput(
                       "bin_frequency_byhour",
                       label = "Select Bin Size",
                       min = 40,
                       max = 120,
                       value = 80
                     )
              )
            ),

            tags$br(),
            plotOutput("ridge_byhour3",height = "auto") %>% withSpinner(),
            title="Hour Histogram Plot",
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            collapsed = FALSE)
      )
    )
  })

  output$ridge_byhour2 <- renderPlot({

    tryCatch(
      {
        if(!is.null(input$byhour_select_freq)){
          req(ridge_plot_selected_byhour2())
        }else{
          ggplot() +
            labs(title = "Please select Hour")
        }

      },
      error = function(e) {
        print("ridge_byhour2 Failed")
        cat("ERROR :",conditionMessage(e), "\n")
        ggplot()
      }
    )

  })




  #by month and hour

  output$bymonthhour_plot_alpha_value1 <- renderDataTable({
    print("+++++++++++++++++++ 2nd ++++++++++++++++++")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    system_id <- get_prsid
    windvista_con() -> con
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    system_id <- get_prsid
    
    query <- glue::glue("
    SELECT by_month_hour_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
    
    result <- dbGetQuery(con, query)
    
    s3_path_db <- result$by_month_hour_tab
    con %>%
      dbDisconnect()
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "bymonthhour_tab",na_type, comb_selected)
    
    if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
    
    s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
    if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
    
    # S3 object path — built to match what you showed is saved on S3
    s3_path_usr  <- paste0(s3_path_db,na_type,"/",comb_selected)
    
    # Define S3 object path (customize as needed)
    s3_object <- file.path(s3_path_usr, 
                           paste0("bymonthhour_tab_",comb_selected, ".zip"))
    
    # Local path where the ZIP will be saved (inside dir_path)
    local_zip_path <- file.path(dir_path, basename(s3_object))
    
    message("Will download from: s3://", s3_bucket, "/", s3_object)
    message("Will save locally to: ", local_zip_path)
    
    # Download + unzip with error handling
    tryCatch({
      # download ZIP from S3 to local_zip_path
      save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
      message("✅ Downloaded ZIP: ", local_zip_path)
      
      # unzip into dir_path (will preserve internal ZIP folders)
      unzip(zipfile = local_zip_path, exdir = dir_path)
      message("✅ Unzipped into: ", dir_path)
      
      # list extracted files
      extracted <- list.files(dir_path, recursive = TRUE)
      message("Files extracted (showing up to 200):")
      # print(head(extracted, 200L))
      
      
      
    }, error = function(e) {
      message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
    })
    
    file_path <- file.path(dir_path, "by_month_hour_master.parquet")
    by_month_hour_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "new_heights.parquet")
    new_heights <- read_parquet(file_path)
    new_heights <- new_heights$new_heights
    
    file_path <- file.path(dir_path, "monthhour_momm_table_tab.parquet")
    monthhour_momm_table_tab <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
    hour_threshold_rec_df <- read_parquet(file_path)
    hour_threshold_rec <- hour_threshold_rec_df$hour
    
    file_path <- file.path(dir_path, "byhour_master_filtered_df.parquet")
    byhour_master_filtered_df <- read_parquet(file_path)
    byhour_master_filtered <- byhour_master_filtered_df
    
    if(length(req(CheckboxGroupInput.windsensor()))>= 1){
      by_month_hour_master -> byhour_master
      new_heights -> input.select_height
      # byhour_master() -> byhour_master
      monthhour_momm_table_tab -> byhour_momm
      hour_threshold_rec -> hour_threshold

      if(nrow(byhour_master_filtered) == 0 & (length(req(input$combination_select))!= 0)){
        byhour_momm->df1
        df1 %>%
          mutate(Law=Law %>% str_to_title()) %>%
          mutate(Law = factor(Law, levels = c("Power", "Log"))) %>%
          arrange(Law, `Height [M]`)->df1
        if(nrow(df1)>14){
          dom_var <- 'tp'
        }else{
          dom_var <- 't'
        }
        df1 %>%
          rename(`Height [m]`=`Height [M]`) %>%
          datatable(
            rownames = F,
            colnames = c("Law",'Height [m]','Mean [m/s]','MoMM [m/s]'),
            options = list(dom = dom_var,pageLength = 15,
                           scrollX = TRUE,
                           lengthChange = FALSE,
                           columnDefs = list(list(className = 'dt-center', targets = "_all")),
                           autoWidth = FALSE)
          ) %>%
          formatRound(c(4), 3)%>%
          formatStyle(fontSize = "8pt", "Law",
                      fontWeight = 'bold',
                      fontFamily="Verdana",
                      backgroundColor = styleEqual(c("power", "log"),
                                                   c("#FAEBEB", "#F38F8F"))) %>%
          formatStyle(fontSize = "8pt", "Height [m]",
                      `text-align` = 'center',
                      fontFamily="Verdana",
                      fontWeight = 'bold') %>%
          formatRound(c(3),3) %>%
          formatStyle(fontSize = "8pt",
                      "Windspeed [m/s]",
                      `text-align` = 'center',
                      fontFamily="Verdana",
                      fontWeight = 'bold',
                      background = styleColorBar(stylecolorlimit(df1$`Windspeed [m/s]`), 'lightblue', angle = -90),
                      backgroundSize = '98 80%',
                      backgroundRepeat = 'no-repeat',
                      backgroundPosition = 'center') %>%
          formatStyle(fontSize = "10pt", "MoMM [m/s]",
                      `text-align` = 'center',
                      fontWeight = 'bold',
                      background = styleColorBar(stylecolorlimit(df1$`MoMM [m/s]`), 'lightblue', angle = -90),
                      backgroundSize = '98% 80%',
                      backgroundRepeat = 'no-repeat',
                      backgroundPosition = 'center')
      }else{

        byhour_master %>%
          create_value_box_ws_pl(input.select_height )
      }


    }
  }, server = FALSE)

  output$matrix_alpha <- renderDataTable({
    print("++++++++++++  1st   +++++++++")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "bymonthhour_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "by_month_hour_master.parquet")
    by_month_hour_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
    hour_threshold_rec_df <- read_parquet(file_path)
    hour_threshold_rec <- hour_threshold_rec_df$hour
    
    file_path <- file.path(dir_path, "month_threshold_rec_df.parquet")
    month_threshold_rec_df <- read_parquet(file_path)
    month_threshold_rec_df$month->month_threshold_rec
    
    if(length(req(CheckboxGroupInput.windsensor()))>= 1){

      by_month_hour_master %>%
        create_alpha_z0_master() -> alpha_z0_master
      alpha_z0_master %>%
        create_matrix_alpha_filtered(month_threshold_rec,hour_threshold_rec)
    }
  }, server = FALSE)

  output$matrix_capped_alpha <- renderDataTable({
    print("+++++++++++++ 3rd ++++++++++++++++")
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "bymonthhour_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "by_month_hour_master.parquet")
    by_month_hour_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "hour_threshold_rec_df.parquet")
    hour_threshold_rec_df <- read_parquet(file_path)
    hour_threshold_rec <- hour_threshold_rec_df$hour
    
    file_path <- file.path(dir_path, "month_threshold_rec_df.parquet")
    month_threshold_rec_df <- read_parquet(file_path)
    month_threshold_rec_df$month->month_threshold_rec
    
    if(length(req(CheckboxGroupInput.windsensor()))>= 1){

      by_month_hour_master %>%
        create_alpha_z0_master() -> alpha_z0_master

      alpha_z0_master %>%
        create_matrix_alpha_capped_filtered(month_threshold_rec,hour_threshold_rec)
    }
  }, server = FALSE)


  #timestamp
  ts_overlay_freq_dist_plot <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "ts_master.parquet")
    ts_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
    input_alpha_ridge_df <- read_parquet(file_path)
    input_alpha_ridge_df$value -> input_alpha_ridge  
    
    file_path <- file.path(dir_path, "max_height_sensor_name_optimal_table_rec_df.parquet")
    max_height_sensor_name_optimal_table_rec_df <- read_parquet(file_path)
    max_height_sensor_name_optimal_table_rec <- max_height_sensor_name_optimal_table_rec_df$value
    
    print("ts_overlay_freq_dist_plot")
    input_alpha_ridge -> input.alpha
    system_name <- system_name_constant()
    ts_master %>%
      create_ts_overlay_freq_dist_plot(input$bin_frequency_timestamp,
                                       input.alpha,
                                       max_height_sensor_name_optimal_table_rec,system_name,"Timestamp Plot")
  })


  output$timestamp_plot_alpha_value1 <- renderDataTable({
    showNotification("Loading..", type = "error", duration = 10)
    username_rec()->receiver_email
    get_prsid()->get_prsid
    system_id <- get_prsid
    windvista_con() -> con
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    system_id <- get_prsid
    
    query <- glue::glue("
    SELECT timestamp_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
    
    result <- dbGetQuery(con, query)
    
    s3_path_db <- result$timestamp_tab
    con %>%
      dbDisconnect()
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
    
    if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
    
    s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
    if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
    
    # S3 object path — built to match what you showed is saved on S3
    s3_path_usr  <- paste0(s3_path_db,na_type,"/",comb_selected)
    
    # Define S3 object path (customize as needed)
    s3_object <- file.path(s3_path_usr, 
                           paste0("timestamp_tab_",comb_selected, ".zip"))
    
    # Local path where the ZIP will be saved (inside dir_path)
    local_zip_path <- file.path(dir_path, basename(s3_object))
    
    message("Will download from: s3://", s3_bucket, "/", s3_object)
    message("Will save locally to: ", local_zip_path)
    
    # Download + unzip with error handling
    tryCatch({
      # download ZIP from S3 to local_zip_path
      save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
      message("✅ Downloaded ZIP: ", local_zip_path)
      
      # unzip into dir_path (will preserve internal ZIP folders)
      unzip(zipfile = local_zip_path, exdir = dir_path)
      message("✅ Unzipped into: ", dir_path)
      
      # list extracted files
      extracted <- list.files(dir_path, recursive = TRUE)
      message("Files extracted (showing up to 200):")
      # print(head(extracted, 200L))
      
      
      
    }, error = function(e) {
      message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
    })
    
    file_path <- file.path(dir_path, "timestamp_momm_tab_1.parquet")
    timestamp_momm_tab_1 <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "new_heights.parquet")
    new_heights <- read_parquet(file_path)
    new_heights <- new_heights$new_heights
    
    file_path <- file.path(dir_path, "byhour_master_filtered.parquet")
    byhour_master_filtered <- read_parquet(file_path)
    
    
    print("+++++++++++++++22222222222+++++++++++++++")
    if(length(req(CheckboxGroupInput.windsensor()))>= 1){
      new_heights -> input.select_height

      timestamp_momm_tab_1-> timestamp_momm
      
      if(nrow(byhour_master_filtered) == 0 & (length(req(input$combination_select))!= 0)){
        timestamp_momm->df1
        df1 %>%
          mutate(Law=Law %>% str_to_title()) %>%
          mutate(Law = factor(Law, levels = c("Power", "Log"))) %>%
          arrange(Law, `Height [M]`)->df1
        if(nrow(df1)>14){
          dom_var <- 'tp'
        }else{
          dom_var <- 't'
        }
        df1 %>%
          rename(`Height [m]`=`Height [M]`) %>%
          datatable(
            rownames = F,
            colnames = c("Law",'Height [m]','Mean [m/s]','MoMM [m/s]'),
            options = list(dom = dom_var,pageLength = 15,
                           scrollX = TRUE,
                           lengthChange = FALSE,
                           columnDefs = list(list(className = 'dt-center', targets = "_all")),
                           autoWidth = FALSE)
          ) %>%
          formatRound(c(4), 3)%>%
          formatStyle(fontSize = "8pt", "Law",
                      fontWeight = 'bold',
                      fontFamily="Verdana",
                      backgroundColor = styleEqual(c("power", "log"),
                                                   c("#FAEBEB", "#F38F8F"))) %>%
          formatStyle(fontSize = "8pt", "Height [m]",
                      `text-align` = 'center',
                      fontFamily="Verdana",
                      fontWeight = 'bold') %>%
          formatRound(c(3),3) %>%
          formatStyle(fontSize = "8pt",
                      "Windspeed [m/s]",
                      `text-align` = 'center',
                      fontFamily="Verdana",
                      fontWeight = 'bold',
                      background = styleColorBar(stylecolorlimit(df1$`Windspeed [m/s]`), 'lightblue', angle = -90),
                      backgroundSize = '98 80%',
                      backgroundRepeat = 'no-repeat',
                      backgroundPosition = 'center') %>%
          formatStyle(fontSize = "10pt", "MoMM [m/s]",
                      `text-align` = 'center',
                      fontWeight = 'bold',
                      background = styleColorBar(stylecolorlimit(df1$`MoMM [m/s]`), 'lightblue', angle = -90),
                      backgroundSize = '98% 80%',
                      backgroundRepeat = 'no-repeat',
                      backgroundPosition = 'center')
      }else{

        file_path <- file.path(dir_path, "ts_master.parquet")
        ts_master <- read_parquet(file_path)
        
        ts_master %>%
          create_value_box_ws_pl(input.select_height )
      }


    }
  }, server = FALSE)


  output$timestamp_dygraph_display1 <- renderDygraph({
    print("+++++++++++++++11111111111++++++++++++++")
    tryCatch(
      {
        
        username_rec()->receiver_email
        get_prsid()->get_prsid
        
        
        if(input$drop_na_check == T){
          na_type <- "without"
        }else{
          na_type <- "with"
        }
        
        input$combination_select -> comb_selected
        dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
        
        file_path <- file.path(dir_path, "ts_master.parquet")
        ts_master <- read_parquet(file_path)
        
        ts_master_data <- ts_master

        ts_master_data %>%
          dplyr::select("date_time", contains("ws")) %>%
          dplyr::select(-contains("ll")) %>% # -> ts_dygraph_pl
          setnames(old = ts_master_data %>% colnames(),
                   new = ts_master_data %>% colnames() %>% str_replace_all("_pl_","_sheared_"),
                   skip_absent = T)-> ts_dygraph_pl

        xts(x = ts_dygraph_pl %>%
              pivot_longer(-date_time,
                           names_to = "sensor",
                           values_to = "ws") %>%
              mutate(sensor = sensor %>% str_remove("_m_s"),
                     sensor = sensor %>% str_remove("_mean")) %>%
              pivot_wider(names_from = sensor, values_from = ws, values_fill = 0) %>%
              dplyr::select(-date_time),
            order.by = ts_dygraph_pl$date_time, tz= "GMT") -> ts_pl_xts


        dygraph(ts_pl_xts,
                ylab = "Windspeed [m/s]",
                group = "ts_dygraph_group") %>%
          dyOptions(useDataTimezone = TRUE,digitsAfterDecimal = 3,maxNumberWidth = 5) %>%
          dyLegend(show = "always", hideOnMouseOut = TRUE,width = 1000) %>%
          dyAxis("y", label = HTML(paste0("<b>Windspeed [m/s]</b>")), labelWidth = 25, axisLabelFontSize = 13) %>%
          dyRangeSelector() -> ts_powerlaw_ws_dygraph

      },
      error = function(e) {
        print("ts_powerlaw_ws_graph failed")
        cat("ERROR :",conditionMessage(e), "\n")
        dygraph(tibble(x = 1),
                main = "")
      }
    )

  })

  output$timestamp_dygraph_display3 <- renderDygraph({
    tryCatch(
      {
        
        username_rec()->receiver_email
        get_prsid()->get_prsid
        
        
        if(input$drop_na_check == T){
          na_type <- "without"
        }else{
          na_type <- "with"
        }
        
        input$combination_select -> comb_selected
        dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
        
        file_path <- file.path(dir_path, "ts_master.parquet")
        ts_master <- read_parquet(file_path)
        
        file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
        input_alpha_ridge_df <- read_parquet(file_path)
        input_alpha_ridge_df$value -> input_alpha_ridge        
        
        input.alpha <- input_alpha_ridge
        ts_master_data <- ts_master
        ts_master_data %>%
          dplyr::select("date_time",
                        contains("ts_alpha_pl")) -> ts_dygraph_alpha
        xts(x = ts_dygraph_alpha %>%
              dplyr::select(-date_time),
            order.by = ts_dygraph_alpha$date_time, tz="GMT") -> ts_alpha_xts
        names(ts_alpha_xts) <- c("uncapped", "capped")

        dygraph(ts_alpha_xts,
                group = "ts_dygraph_group") %>%
          dyOptions(useDataTimezone = TRUE) %>%
          dyAxis("y", label = HTML(paste0("<b>Power Law Shear Alpha</b>")), labelWidth = 25, axisLabelFontSize = 13) %>%
          dyLimit(limit = max(input.alpha), color = "blue",strokePattern = "dashed") %>%
          dyLimit(limit = min(input.alpha), color = "red",strokePattern = "dashed") %>%
          dyRangeSelector() -> ts_powerlaw_alpha_dygraph
      },
      error = function(e) {
        print("ts_powerlaw_alpha_dygraph failed")
        cat("ERROR :",conditionMessage(e), "\n")
        dygraph(tibble(x = 1),
                main = "")
      }
    )

  })

  alpha_reac <- reactive({
    print("alpha_reac")

    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "ts_master.parquet")
    ts_master <- read_parquet(file_path)
    
    file_path <- file.path(dir_path, "input_alpha_ridge_df.parquet")
    input_alpha_ridge_df <- read_parquet(file_path)
    input_alpha_ridge_df$value -> input_alpha_ridge        
    
    paste0("Alpha and Capped Alpha (Alpha capped at minimum= ",min(input_alpha_ridge), " maximum= ",max(input_alpha_ridge),")") -> title
    return(title)
  })

  output$timestamp_dygraph_display_uioutput <- renderUI({
    print("++++++++++++++33333333333++++++++++++++++")

    tags$div(
      fluidRow(
        box(width= 12,
            dygraphOutput("timestamp_dygraph_display3") %>% withSpinner(),
            title = alpha_reac(),
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            collapsed = FALSE
        )
      )

    )
  })




  output$frequency_distribution_time_stamp <- renderUI({
    
    print("++++++++++++++++++4444444444444444+++++++++++")

    tags$div(
      fluidRow(
        box(width= 12,
            fluidRow(
              column(3,sliderInput(
                "bin_frequency_timestamp",
                label = "Select Bin Size",
                min = 40,
                max = 120,
                value = 80
              ))
            ),
            plotOutput("ts_overlay", height=600) %>% withSpinner(),
            title="Timestamp Method",
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            collapsed = FALSE)
      )

    )
  })

  output$ts_overlay<- renderPlot({
    ts_overlay_freq_dist_plot()
  })

  create_aplha_binning_plot <- reactive({
    print("create_aplha_binning_plot")
    system_text_url()->system_text_url
    # system_details_table1() %>%
    #   filter(`Project Details` == "Primary WS") %>%
    #   pull(`Client Details`) %>%
    #   janitor::make_clean_names() %>%
    #   str_replace_all("([0-9]+)_([0-9])", "\\1.\\2") %>% parse_number()-> primary_ws_ht
    
    #get priamry ws sensor
    # system_text_url$Anemo_name %>%
    #   make_clean_names() -> primary_ws_ht
    
    windvista_con() -> con

    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
    
    file_path <- file.path(dir_path, "ts_master.parquet")
    ts_master <- read_parquet(file_path)
    
    con %>% 
      tbl("shear_analysis") %>% 
      # filter(shear_report_cron_status == 'REQUEST_MADE') %>%
      filter(system_id==get_prsid) %>%
      collect() %>% 
      tail(1)->shear_analysis_table
    
    systems_table <- glue::glue("select * from systems where id = '{shear_analysis_table$system_id}'")
    users_table <- dbGetQuery(con,systems_table)
    users_table %>% 
      collect()->users_table
    users_table$primary_ws->primary_ws
    con %>%
      dbDisconnect()
    primary_ws %>%
      make_clean_names() %>%
      gsub("_+", "_", .) %>%         # Collapse multiple underscores
      gsub("^_|_$", "", .)-> primary_ws_ht
    gsub("_(a|n|s|e|w|ne|nw|se|sw|nne|nnw|ene|wnw|sse|ssw|ese|wsw)_", "_", primary_ws_ht, ignore.case = TRUE)->primary_ws_ht
    
    ts_master -> sheardf
    
    sheardf %>% select(contains("ws")) %>%
      select(!contains(c("pl","ll")))-> sheardf1
    colnames(sheardf1)[grep(primary_ws_ht, colnames(sheardf1))] -> primary_ws
    if(length(primary_ws)!=0){
      sheardf %>%
        dplyr::select(primary_ws,"ts_alpha_pl_capped","ts_z0_ll_capped") %>%
        rename(ws = primary_ws) %>%
        mutate(ws_bin = chop(ws, breaks=c(seq(0,25,0.5)))) %>%
        mutate(neg = ifelse(ts_alpha_pl_capped <0,"Negative Shear", "Positive Shear")) %>%
        group_by(ws_bin,neg) %>%
        summarise(count = n()) %>%
        drop_na() %>%
        ungroup() -> plot_df
      
      ceiling(plot_df$count %>% max(na.rm = T)/100)*100 -> y_max
      
      y_max/10 -> y_brk
      
      plot_df %>%
        ggplot(aes(ws_bin,count, fill = neg)) +
        geom_col()+
        labs(title = "",
             x = "WS bins",
             y = " Alpha count",
             fill = NULL) +
        theme_linedraw()+
        scale_fill_manual(values = c("#f57b42","#00008B")) +
        theme(axis.text.x = element_text(angle = 90,vjust = 0.5))+
        scale_y_continuous(breaks = seq(0,y_max,y_brk))+
        theme(panel.grid.major = element_line("gray",
                                              linetype = 1),
              plot.title = element_text(size = 17, face = "bold"),
              plot.subtitle = element_text(size = 13, face = "bold", colour = "#414141"),
              axis.title = element_text(size = 17, face = "bold"),
              axis.text = element_text(size = 13, face = "bold"),
              legend.text = element_text(face = "bold", size = 14),
              legend.title = element_text(face = "bold", size = 16),
        )
    }else{
      ggplot() +
        labs(title="Sensors not found")
    }
    
  })

  output$timestamp_aplha_binning_plot <- renderPlot({
    tryCatch(
      {
        create_aplha_binning_plot()
      },
      error = function(e) {
        print("create_aplha_binning_plot failed")
        cat("ERROR :",conditionMessage(e), "\n")
        dygraph(tibble(x = 1),
                main = "")
      }
    )
  })
  output$timestamp_aplha_binning_plot_uioutput <- renderUI({
    
print("++++++++++++55555555555555555+++++++++")    
    tags$div(
      fluidRow(
        box(width= 12,
            plotOutput("timestamp_aplha_binning_plot") %>% withSpinner(),
            title = 'Alpha-WS',
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            collapsed = FALSE
        )
      )
    )
  })


  output$summary_radio_btn <- renderUI({
    
    get_prsid() -> get_prsid
    username_rec() -> receiver_email
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    input$combination_select -> comb_selected
    dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
    
    file_path <- file.path(dir_path, "new_heights_str.parquet")
    new_heights_str <- read_parquet(file_path)
    new_heights_str <- new_heights_str$new_heights_str
    
    
    selectInput("summary_ht",
                label = "Select Target Height",
                choices = new_heights_str)
  })


  master_tab_new <- reactive({
    create_summary_ts(ts_master()) %>%
      mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) %>%
      mutate(Method = "Timestamp") %>% group_by(rowname)-> summary_ts

    summary_ts$name %>%
      map_dfc(momm_calculation, ts_master()) %>%
      pivot_longer(tidyselect::everything()) %>%
      rename(momm = value) -> mommts


    summary_ts %>%
      left_join(mommts) %>%
      mutate(`Height [M]` = name %>% parse_number()) %>%
      dplyr::select(-name) %>%
      rename(Law = rowname,
             `MoMM [m/s]` = momm,
             `Windspeed [m/s]` = mean_ws) %>%
      dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_ts_table


    create_summary_ts(bymonth_hour_ts_predicted_power_law_for_extrapolation() %>%
                        rename(ts = date_time)) %>%
      mutate(rowname = ifelse(name %>% str_detect("pl"), "Power", "Log")) -> summary_monthhour

    summary_monthhour$name %>%
      map_dfc(momm_calculation, bymonth_hour_ts_predicted_power_law_for_extrapolation()) %>%
      pivot_longer(tidyselect::everything()) %>%
      rename(momm = value) -> mommmonth_hour

    summary_monthhour %>%
      left_join(mommmonth_hour) %>%
      mutate(Method = "Month Hour") %>%
      mutate(`Height [M]` = name %>% parse_number()) %>%
      dplyr::select(-name) %>%
      rename(Law = rowname,
             `MoMM [m/s]` = momm,
             `Windspeed [m/s]` = mean_ws) %>%
      dplyr::select(c("Law","Height [M]", "Windspeed [m/s]", "MoMM [m/s]", "Method" )) -> final_monthhour_table

    const_momm() %>%
      mutate(Method = "Constant") -> final_constant_table
    bymonth_momm() %>%
      mutate(Method = "Month") -> final_month_table

    bydirection_momm() %>%
      mutate(Method = "Direction") %>%
      filter(Law == "power") -> final_direction_table
    byhour_momm() %>%
      mutate(Method = "Hour") -> final_hour_table

    list(final_constant_table,
         final_month_table,
         final_direction_table,
         final_hour_table,
         final_ts_table,
         final_monthhour_table) -> new_master_tab

    rbindlist(new_master_tab) %>%
      as_tibble() %>%
      mutate(Method = Method %>% factor(levels = c("Timestamp", "Constant", "Month",
                                                   "Hour","Month Hour", "Direction"))) %>%
      mutate(Law = ifelse(Law == "log", 'Log', Law)) %>%
      mutate(Law = ifelse(Law == "power", 'Power', Law)) %>%
      arrange(Method)
  })
  # download tables reactives ======
  client_mast_name_rec <- reactive({

    print("in client_name_rec ")



    browse_table_rec() %>%
      collect() -> selected_row

    ifelse(is.na(selected_row$report_alias), selected_row$title, selected_row$report_alias) -> clean_client_name_final

    return(clean_client_name_final)

  })
  report_summary_table <- reactive({
    print("report_summary_table")
    tryCatch({
      # res_2_filtered() -> summary_data
      # cbox() -> checkbox_data


      target_height <- new_heights()[1]



      # target_height<-140 target_height
      all_comb_extrapolation_comb -> summary_data
      input$allmethod_rows_selected -> checkbox_data

      summary_data %>% filter(`Height [M]` == target_height) %>%  slice(checkbox_data) %>%
        mutate(lawmethod = paste0(Law,Method)) %>% pull(lawmethod) -> law_methods

      summary_data %>%
        mutate(lawmethod = paste0(Law,Method)) %>%
        filter(lawmethod %in% law_methods) %>%
        mutate(`Windspeed [m/s]` = round(as.numeric(`Windspeed [m/s]`),3) ) %>%
        rename(`Mean [m/s]` = `Windspeed [m/s]`) %>%
        mutate(`MoMM [m/s]` =  round(as.numeric(`MoMM [m/s]`),3) ) %>%
        dplyr::select(-lawmethod)

      # summary_data[checkbox_data,]
    },error=function(e) {
      print("report_summary_table Failed")
      cat("ERROR :",conditionMessage(e), "\n")


    })
  })
  wind_comparison_table <- reactive({
    print("wind_comparison_table")
    req(master_tab_new()) -> master_tab

    if( "WD" %in% colnames(ts_master())){
      master_tab %>%
        rename(`Height[m]` = `Height [M]`) -> master_tab
      master_tab %>%
        filter(master_tab$`Height[m]` == req(input$summary_ht)) %>%
        select(-`Height[m]`)%>%
        pivot_wider(names_from =Method, values_from = `Windspeed [m/s]`) -> wind_comparision_tbl
      wind_comparision_tbl
    }else{
      master_tab %>%
        rename(`Height[m]` = `Height [M]`) -> master_tab
      master_tab %>%
        filter(master_tab$`Height[m]` == req(input$summary_ht)) %>%
        select(-`Height[m]`)%>%
        pivot_wider(names_from =Method, values_from = `Windspeed [m/s]`) -> wind_comparision_tbl
      wind_comparision_tbl
    }
  })
  bydirection_master_checked <- reactive({
    print("bydirection_master_checked")
    if(nrow(wdcheck())!=0){
      bydirection_master()
    }else{
      tibble(x="No WD sensor")
    }
  })
  configutation_selected <- reactive({
    print("configutation_selected")
    get_prsid()->get_prsid
    windvista_con() -> con
    
    con %>%
      tbl("systems") %>%
      filter(id == get_prsid) %>%
      collect()-> df

    query <- glue_sql("
    SELECT alpha_limit, z0_limit
    FROM systems
    WHERE id = {get_prsid}
  ", .con = con)
    
    result <- dbGetQuery(con, query)
    
    alpha_limit <- result$alpha_limit
    z0_limit    <- result$z0_limit
    
    dbDisconnect(con)
    
    alpha_limits_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
    z0_limits_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
    
    
    tibble(Param = c("File Name", "Windspeed Heights", "Alpha cutoff", "Z0 cutoff"),
           " " = c(df$title,
                   req(input$combination_select),
                   alpha_limits_db %>% glue_collapse(" to "),
                   z0_limits_db %>% glue_collapse(" to ")))
  })
  byhour_ts_predicted_power_law <- reactive({
    print("byhour_ts_predicted_power_law")
    new_heights() %>%
      map_dfc(predict_hour_ws, data_from_cron()$winddata_mean0,  byhour_winddata_mean_az() %>%
                dplyr::select(hour, byhour_alpha_pl_capped), optimal_heights_rec())

  })
  byhour_ts_predicted_log_law <- reactive({
    print("byhour_ts_predicted_log_law")
    new_heights() %>%
      map_dfc(predict_hour_ws_log_law, data_from_cron()$winddata_mean0,  byhour_winddata_mean_az() %>%
                dplyr::select(hour, byhour_z0_ll_capped), optimal_heights_rec())

  })
  bymonth_hour_ts_predicted_power_law <- reactive({
    print("bymonth_hour_ts_predicted_power_law")
    new_heights() %>%
      map_dfc(predict_monthhour_ws, data_from_cron()$winddata_mean0,  by_month_hour_winddata_mean_az() %>%
                dplyr::select(month, hour, by_month_hour_alpha_pl_capped), optimal_heights_rec())

  })
  bydirection_ts_predicted_power_law <- reactive({
    print("bydirection_ts_predicted_power_law")

    new_heights() %>%
      map_dfc(predict_direction_ws, data_from_cron()$winddata_mean0,  bydirection_winddata_mean_az() %>%
                dplyr::select(direction, bydirection_alpha_pl_capped), optimal_heights_rec())

  })
  master_tab <- reactive({

    req(master_tab_new())

    print("master_tab")
    if( "WD" %in% colnames(ts_master())){

      create_master_summary_wd_direction(ts_master(),constant_master(),
                                         bymonth_ts_predicted_log_law(),byhour_ts_predicted_log_law(),
                                         by_month_hour_master(),bydirection_master(),
                                         new_heights(),bymonth_master_filtered(),
                                         byhour_master_filtered(),
                                         bydirection_master_filtered(),
                                         bymonth_ts_predicted_power_law(),
                                         byhour_ts_predicted_power_law(),
                                         bymonth_hour_ts_predicted_power_law(),
                                         bydirection_ts_predicted_power_law())

    }else{


      create_master_summary(ts_master(),constant_master(),
                            bymonth_ts_predicted_log_law(),byhour_ts_predicted_log_law(),
                            by_month_hour_master(),new_heights(),
                            bymonth_master_filtered(),
                            byhour_master_filtered(),
                            bymonth_ts_predicted_power_law(),
                            byhour_ts_predicted_power_law(),
                            bymonth_hour_ts_predicted_power_law())

    }
  })
  momm_method <- reactive({
    print("momm_method")
    ts_winddata_mean_az()  %>%
      cbind(ts_predicted_power_law()) %>%
      mutate(time_window_id = row_number()) -> data_for_momm_ts

    data_for_momm_ts %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_ts

    get_tab_alldata_power_law(data_for_momm_ts, req(input$summary_ht)) -> tab_alldata

    get_method_momm(tab_alldata) -> timestamp_momm

    constant_winddata_mean_az() %>%
      select(c(ts,constant_alpha_pl,time_window_id)) -> constantz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(time_window_id= row_number())  -> timeseries_constant

    timeseries_constant %>%
      mutate(constant_alpha_pl = constantz$constant_alpha_pl) %>%
      mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all

    new_heights() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_constant_all,
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "constant_alpha_pl") %>%
      mutate(time_window_id = row_number()) -> predicted_windspeed_constant1


    timeseries_constant_all %>%
      left_join(predicted_windspeed_constant1, by="time_window_id") -> data_for_momm_constant

    data_for_momm_constant %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht) ,"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_constant

    get_tab_alldata_power_law(data_for_momm_constant, req(input$summary_ht)) -> tab_alldata_constant

    get_method_momm(tab_alldata_constant) -> constant_momm
    bymonth_winddata_mean_az()  %>%
      select(c(ts,month,bymonth_alpha_pl))->monthz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(time_window_id= row_number())  -> timeseries_bymonth

    timeseries_bymonth %>%
      left_join(monthz, by="month") ->timeseries_bymonth_all

    new_heights() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_bymonth_all,
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bymonth_alpha_pl") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_bymonth1

    timeseries_bymonth_all %>%
      left_join(predicted_windspeed_bymonth1, by="time_window_id") -> data_for_momm_bymonth

    data_for_momm_bymonth %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T)->simple_mean_bymonth

    get_tab_alldata_power_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth

    get_method_momm(tab_alldata_bymonth) -> bymonth_momm
    byhour_winddata_mean_az() %>%
      select(c(ts,hour,byhour_alpha_pl))->hourz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(hour = date_time %>% hour()) -> timeseries_byhour

    timeseries_byhour %>%
      left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all

    new_heights() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_byhour_all,
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "byhour_alpha_pl") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_byhour1


    timeseries_byhour_all %>%
      left_join(predicted_windspeed_byhour1, by="time_window_id") %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) -> data_for_momm_byhour

    data_for_momm_byhour %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht) %>% as.numeric(),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_byhour

    get_tab_alldata_power_law(data_for_momm_byhour, req(input$summary_ht)) -> tab_alldata_byhour

    get_method_momm(tab_alldata_byhour) -> byhour_momm
    by_month_hour_winddata_mean_az() %>%
      select(c(ts,hour,month,by_month_hour_alpha_pl)) -> month_hourz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(hour = date_time %>%
               hour()) %>%
      mutate(time_window_id= row_number())  -> timeseries_byhour

    timeseries_byhour %>%
      left_join(month_hourz, by=c("month","hour")) -> timeseries_byhour_all

    new_heights() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df,
              timeseries_byhour_all,
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>% as.numeric() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "by_month_hour_alpha_pl") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_by_month_hour1

    timeseries_byhour_all %>%
      left_join(predicted_windspeed_by_month_hour1, by="time_window_id") -> data_for_momm_by_month_hour

    data_for_momm_by_month_hour %>%
      select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_bymonthhour

    get_tab_alldata_power_law(data_for_momm_by_month_hour, req(input$summary_ht)) -> tab_alldata_bymonthhour

    get_method_momm(tab_alldata_bymonthhour) -> bymonthhour_momm

    if(nrow(req(wdcheck())) != 0){
      bydirection_winddata_mean_az() %>%
        select(c(ts,direction,bydirection_alpha_pl)) -> directionz

      winddata_mean_download_tsv_2() %>%
        dplyr::select(-time_window_id) %>%
        rename("WD" = all_of(starts_with("WD"))) %>%
        mutate(
          direction = case_when(
            WD >= 0 & WD < 11.25 ~ "N",
            WD >= 11.25 & WD < 33.75 ~ "NNE",
            WD >= 33.75 & WD < 56.25 ~ "NE",
            WD >= 56.25 & WD < 78.75 ~ "ENE",
            WD >= 78.75 & WD < 101.25 ~ "E",
            WD >= 101.25 & WD < 123.75 ~ "ESE",
            WD >= 123.75 & WD < 146.25 ~ "SE",
            WD >= 146.25 & WD < 168.75 ~ "SSE",
            WD >= 168.75 & WD < 191.25 ~ "S",
            WD >= 191.25 & WD < 213.75 ~ "SSW",
            WD >= 213.75 & WD < 236.25 ~ "SW",
            WD >= 236.25 & WD < 258.75 ~ "WSW",
            WD >= 258.75 & WD < 281.25 ~ "W",
            WD >= 281.25 & WD < 303.75 ~ "WNW",
            WD >= 303.75 & WD < 326.25 ~ "NW",
            WD >= 326.25 & WD < 348.75 ~ "NNW",
            WD >= 348.75 & WD <= 360 ~ "N",
            WD %>% is.na() ~ "NA",
            TRUE     ~ "NA"
          )
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection

      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all

      new_heights() %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_bydirection_all,
                new_heights() %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                new_heights() %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "bydirection_alpha_pl") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bydirection1

      timeseries_bydirection_all %>%
        left_join(predicted_windspeed_bydirection1, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_bydirection

      data_for_momm_bydirection %>%
        select(contains(paste0("ws_pl_",req(input$summary_ht),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_bydirection

      get_tab_alldata_power_law(data_for_momm_bydirection, req(input$summary_ht)) -> tab_alldata_bydirection

      get_method_momm(tab_alldata_bydirection) -> bydirection_momm

    } else {
      tibble() -> predicted_windspeed_bydirection1
      NA -> bydirection_momm
    }
    constant_winddata_mean_az() %>%
      select(c(ts,constant_z0_ll,time_window_id)) -> constantz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(time_window_id= row_number())  -> timeseries_constant

    timeseries_constant %>%
      mutate(constant_z0_ll = constantz$constant_z0_ll) %>%
      mutate(ts = n() %>% as.numeric()) -> timeseries_constant_all

    new_heights() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df_log_law,
              timeseries_constant_all,
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "constant_z0_ll") %>%
      mutate(time_window_id = row_number()) -> predicted_windspeed_constant

    timeseries_constant_all %>%
      left_join(predicted_windspeed_constant, by="time_window_id") -> data_for_momm_constant

    data_for_momm_constant %>%
      select(contains(paste0("ws_ll_",req(input$summary_ht) ,"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_constant

    get_tab_alldata_log_law(data_for_momm_constant, req(input$summary_ht)) -> tab_alldata_constant

    get_method_momm(tab_alldata_constant) -> constant_momm_ll

    bymonth_winddata_mean_az()  %>%
      select(c(ts,month,bymonth_z0_ll))->monthz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) %>%
      mutate(time_window_id= row_number())  -> timeseries_bymonth

    timeseries_bymonth %>%
      left_join(monthz, by="month") ->timeseries_bymonth_all

    new_heights() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df_log_law,
              timeseries_bymonth_all,
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "bymonth_z0_ll") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_bymonth

    timeseries_bymonth_all %>%
      left_join(predicted_windspeed_bymonth, by="time_window_id") -> data_for_momm_bymonth

    data_for_momm_bymonth %>%
      select(contains(paste0("ws_ll_",req(input$summary_ht),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T)->simple_mean_bymonth

    get_tab_alldata_log_law(data_for_momm_bymonth, req(input$summary_ht)) -> tab_alldata_bymonth

    get_method_momm(tab_alldata_bymonth) -> bymonth_momm_ll
    byhour_winddata_mean_az() %>%
      select(c(ts,hour,byhour_z0_ll))->hourz

    winddata_mean_download_tsv_2() %>%
      select(-contains("WD")) %>%
      mutate(hour = date_time %>% hour()) -> timeseries_byhour

    timeseries_byhour %>%
      left_join(hourz, by="hour") %>% mutate(time_window_id= row_number()) ->timeseries_byhour_all

    new_heights() %>%
      as.numeric() %>%
      map_dfc(add_col_to_df_log_law,
              timeseries_byhour_all,
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()),
              new_heights() %>%
                lookup_sensor_colname(optimal_heights_rec()) %>%
                parse_number(),
              "byhour_z0_ll") %>%
      mutate(time_window_id = row_number())-> predicted_windspeed_byhour

    timeseries_byhour_all %>%
      left_join(predicted_windspeed_byhour, by="time_window_id") %>%
      mutate(month = date_time %>%
               lubridate::month(label = TRUE)) -> data_for_momm_byhour

    data_for_momm_byhour %>%
      select(contains(paste0("ws_ll_",req(input$summary_ht) %>% as.numeric(),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_byhour

    get_tab_alldata_log_law(data_for_momm_byhour, req(input$summary_ht)) -> tab_alldata_byhour

    get_method_momm(tab_alldata_byhour) -> byhour_momm_ll

    if(nrow(req(wdcheck())) != 0){

      bydirection_winddata_mean_az() %>%
        select(c(ts,direction,bydirection_z0_ll)) -> directionz

      winddata_mean_download_tsv_2() %>%
        dplyr::select(-time_window_id) %>%
        rename("WD" = all_of(starts_with("WD"))) %>%
        mutate(
          direction = case_when(
            WD >= 0 & WD < 11.25 ~ "N",
            WD >= 11.25 & WD < 33.75 ~ "NNE",
            WD >= 33.75 & WD < 56.25 ~ "NE",
            WD >= 56.25 & WD < 78.75 ~ "ENE",
            WD >= 78.75 & WD < 101.25 ~ "E",
            WD >= 101.25 & WD < 123.75 ~ "ESE",
            WD >= 123.75 & WD < 146.25 ~ "SE",
            WD >= 146.25 & WD < 168.75 ~ "SSE",
            WD >= 168.75 & WD < 191.25 ~ "S",
            WD >= 191.25 & WD < 213.75 ~ "SSW",
            WD >= 213.75 & WD < 236.25 ~ "SW",
            WD >= 236.25 & WD < 258.75 ~ "WSW",
            WD >= 258.75 & WD < 281.25 ~ "W",
            WD >= 281.25 & WD < 303.75 ~ "WNW",
            WD >= 303.75 & WD < 326.25 ~ "NW",
            WD >= 326.25 & WD < 348.75 ~ "NNW",
            WD >= 348.75 & WD <= 360 ~ "N",
            WD %>% is.na() ~ "NA",
            TRUE     ~ "NA"
          )
        ) %>%
        mutate(time_window_id = row_number()) -> timeseries_bydirection

      timeseries_bydirection %>%
        left_join(directionz, by="direction")  -> timeseries_bydirection_all

      new_heights() %>%
        as.numeric() %>%
        map_dfc(add_col_to_df_log_law,
                timeseries_bydirection_all,
                new_heights() %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                new_heights() %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "bydirection_z0_ll") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_bydirection

      print("Direction done...")
      timeseries_bydirection_all %>%
        left_join(predicted_windspeed_bydirection, by="time_window_id") %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) -> data_for_momm_bydirection

      data_for_momm_bydirection %>%
        select(contains(paste0("ws_ll_",req(input$summary_ht),"_m_s"))) %>%
        pull() %>%
        mean(na.rm = T) -> simple_mean_bydirection

      get_tab_alldata_log_law(data_for_momm_bydirection, req(input$summary_ht)) -> tab_alldata_bydirection

      get_method_momm(tab_alldata_bydirection) -> bydirection_momm_ll

    } else {
      NA -> simple_mean_bydirection
      NA -> bydirection_momm_ll
    }

    timestamp_pws <- data_for_momm_ts %>%select(contains("ws_pl"),time_window_id)


    list(
      timestamp_pws = timestamp_pws,
      timestamp_simple_mean = simple_mean_ts,
      timestamp_momm = timestamp_momm,
      constant_pws = predicted_windspeed_constant1,
      constant_simple_mean = simple_mean_constant,
      constant__momm = constant_momm,
      bymonth_pws = predicted_windspeed_bymonth1,
      bymonth_simple_mean = simple_mean_bymonth,
      bymonth_momm = bymonth_momm,
      byhour_pws = predicted_windspeed_byhour1,
      byhour_simple_mean = simple_mean_byhour,
      byhour_momm = byhour_momm,
      bymonthhour_pws = predicted_windspeed_by_month_hour1,
      bymonthhour_simple_mean = simple_mean_bymonthhour,
      bymonthhour_momm = bymonthhour_momm,
      bydirection_pws = predicted_windspeed_bydirection1,
      bydirection_simple_mean = simple_mean_bydirection,
      bydirection_momm = bydirection_momm,
      constant_momm_ll = constant_momm_ll,
      bymonth_momm_ll = bymonth_momm_ll,
      byhour_momm_ll = byhour_momm_ll,
      bydirection_momm_ll = bydirection_momm_ll
    ) -> momm_list_super
  })

  res_2_filtered <- reactive({
    print("res_2_filtered")

    req(master_tab()) %>%
      as_tibble() %>%
      filter(`Height[m]` %in% req(input$summary_ht)) %>%
      mutate_if(is.numeric, round,6) -> df_2

    df_2 %>%
      mutate(Checkbox = '') %>%
      select(Checkbox, everything()) -> new_df
    # df_2 -> new_df

    # momm <- c(momm_with_cf_timestamp, NA,momm_with_cf_constant,
    #           NA, momm_with_cf_bymonth,NA
    #           ,momm_with_cf_byhour,momm_with_cf_by_monthhour,
    #           NA,momm_with_cf_direction)

    new_df %>% add_column(MoMM = 1) -> new_df_2


    if(nrow(new_df) != 0){

      momm_method() -> momm_method_value_list

      if(nrow(wdcheck())!=0){
        momm_power_law <- c(momm_method_value_list$timestamp_momm,
                            momm_method_value_list$constant__momm,
                            momm_method_value_list$bymonth_momm,
                            momm_method_value_list$byhour_momm,
                            momm_method_value_list$bymonthhour_momm,
                            momm_method_value_list$bydirection_momm)
      } else {
        momm_power_law <- c(momm_method_value_list$timestamp_momm,
                            momm_method_value_list$constant__momm,
                            momm_method_value_list$bymonth_momm,
                            momm_method_value_list$byhour_momm,
                            momm_method_value_list$bymonthhour_momm)
      }
      momm_log_law <- data.frame("Constant" = momm_method_value_list$constant_momm_ll,
                                 "Month" = momm_method_value_list$bymonth_momm_ll,
                                 "Hour" = momm_method_value_list$byhour_momm_ll,
                                 "Direction" = momm_method_value_list$bydirection_momm_ll)
      new_df %>%
        filter(Law == "Power") %>%
        add_column(MoMM = momm_power_law) %>%
        mutate_if(is.numeric, round, digits = 5) %>%
        select(- "Windspeed [m/s]")-> momm_value_table

      new_df %>%
        left_join(momm_value_table,  by = c("Law" = "Law", "Method" = "Method", "Height[m]" = "Height[m]" , "Checkbox" = "Checkbox")) -> new_df_2
      check_Law_log <- new_df_2$Law == "Log"

      momm_log_law %>%
        mutate_if(is.numeric, round, digits = 5) -> momm_log_law

      check_Method_constant <- c(new_df_2$Method == "Constant")
      constant_log_index <- which(c(check_Law_log & check_Method_constant))
      new_df_2$MoMM[constant_log_index] <- momm_log_law$Constant

      check_Method_month <- c(new_df_2$Method == "Month")
      month_log_index <- which(c(check_Law_log & check_Method_month))
      new_df_2$MoMM[month_log_index] <- momm_log_law$Month

      check_Method_hour <- c(new_df_2$Method == "Hour")
      hour_log_index <- which(c(check_Law_log & check_Method_hour))
      new_df_2$MoMM[hour_log_index] <- momm_log_law$Hour

      check_Method_direction <- c(new_df_2$Method == "Direction")
      direction_log_index <- which(c(check_Law_log & check_Method_direction))
      new_df_2$MoMM[direction_log_index] <- momm_log_law$Direction
      new_df_2$MoMM[new_df_2$`Windspeed [m/s]` < 0] <- NA
      new_df_2

    } else {

      new_df %>%
        add_column(MoMM = NA) -> new_df_2

      new_df_2
    }

    new_df_2
  })
  sum_selected <- reactive({
    print("Selected Summary")
    tryCatch({
      input$allmethod_rows_selected -> checkbox_data
      req(master_tab_new())
      checkbox_data[-1] -> checkbox_data
      req(master_tab_new()) %>%
        dplyr::select(c("Law","Method")) %>%
        unique() %>%
        slice(checkbox_data) %>%
        mutate(var = paste0(Law,"-",Method)) %>% pull(var) -> methods_selected

      req(master_tab_new()) %>%
        mutate(var = paste0(Law,"-",Method)) %>%
        filter(var %in% methods_selected) %>%
        dplyr::select("Law","Method",`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`) %>% # -> a1
        arrange(`Height [M]`) -> a1
    },error=function(e) {
      print("Selected Summary Failed")
      cat("ERROR :",conditionMessage(e), "\n")


    })
  })
  latlong_data <- reactive({
    print("latlong_data")
    tryCatch({
      load_txt_file() %>%
        read_tsv(col_names = F) %>%
        slice(1:15) %>%
        mutate(X1 = X1 %>% tolower()) %>%
        mutate(x = X1 %>% str_detect("latitude|longitude")) %>%
        filter(x == T) %>%
        separate(X1, into = c("x", "y"), sep = " = ") %>%
        mutate(y = y %>% parse_number())
    },error=function(e) {
      print("latlong_data Failed")
      cat("ERROR :",conditionMessage(e), "\n")
    })
  })
  location_rec <- reactive({
    latlong_data() -> data

    data %>% select(1,2) %>% t() -> data
    data[1,] -> colnames(data)
    data <- data %>% tail(1) %>% as_tibble() %>% mutate_if(is.character,as.numeric)
    country <- tryCatch({
      revgeo(longitude=data$longitude, latitude=data$latitude, provider='google', API=Sys.getenv("GOOGLE_API_KEY"))
    },error=function(cond) {
      "Unknown"
    }
    )
    if(!(country == "Unknown")) {
      country %>% unlist() %>%
        str_replace_all("Unnamed Road, ","") %>%
        str_replace_all("[0-9&+_-]+","") %>%
        trimws() -> location_data
      location_data
      if(!(location_data == "RHHHH")) {
        location_data %>% str_split(",") %>% unlist() %>% as_tibble() -> location_data
        if(nrow(location_data)>1){
          location_data %>% tail(1) %>% unlist()  -> location_data #%>%  glue_collapse(sep = ",")
        } else {
          location_data
        }
      } else {"Unknown"}
    } else {"Unknown"}
  })
  # download report reactives =======
  constant_plot <- reactive({

    print("constant_plot")
    if(is.na(new_heights())){
      new_height <- 0
    }else{
      new_height <- new_heights()
    }

    ws_constant() %>%
      create_constant_plot(constant_predicted_transposed(),
                           constant_predicted_transposed_ml(),
                           heights_rec(),hts_for_computation_reactive() %>% as.numeric(),new_height,client_mast_name_rec(),"Constant Plot", req(value_box_alpha_z0()))

  })
  bymonth_alpha_bar_graph <- reactive({
    print("bymonth_alpha_bar_graph")
    bymonth_master() -> bymonth_master
    max_height_sensor_name_optimal_table_rec() -> max_height_sensor_name_optimal_table
    month_threshold_rec() -> month_threshold
    create_bymonth_alpha_bar_graph(bymonth_master,
                                   max_height_sensor_name_optimal_table,
                                   month_threshold,client_mast_name_rec(),"ByMonth Alpha Plot")
  })
  diurnal_master_plot <- reactive({
    print("diurnal_master_plot")
    max_height_sensor_name_optimal_table_rec() -> max_height_sensor_name_optimal_table
    byhour_master() %>%
      create_diurnal_master(max_height_sensor_name_optimal_table) -> diurnal_master
    diurnal_master %>%
      create_diurnal_plot(client_mast_name_rec(),"ByHour Diurnal Plot")
  })

  wind_comparison_plot_power <- reactive({
    print("wind_comparison_plot_power")
    req(input$summary_ht) -> xxx2
    if(xxx2 == "NA"){
      ggplot() +
        theme(plot.caption = element_text(hjust=1,size=10,face="bold",color="red"))+
        theme(panel.background = element_rect(fill="white",color="black",size=1),
              panel.grid.major = element_line(color="#f1f1f1",size=0.3),
              panel.grid.minor = element_line(color="#f1f1f1",size=0.05))+
        annotate("text", x ='', y ='', label = "No Target Height Selected",size=13)+
        theme(axis.text = element_blank(),
              axis.ticks = element_blank(),
              axis.title = element_blank(),)-> plot_empty1
      plot_empty1
    }else{
      master_tab() %>%
        create_wind_comparision_graph_power(xxx2)
    }

  })

  wind_comparison_plot_log <- reactive({

    print("wind_comparison_plot_log")
    req(input$summary_ht) -> xxx2
    if(xxx2 == "NA"){
      ggplot() +
        theme(plot.caption = element_text(hjust=1,size=10,face="bold",color="red"))+
        theme(panel.background = element_rect(fill="white",color="black",size=1),
              panel.grid.major = element_line(color="#f1f1f1",size=0.3),
              panel.grid.minor = element_line(color="#f1f1f1",size=0.05))+
        annotate("text", x ='', y ='', label = "No Target Height Selected",size=13)+
        theme(axis.text = element_blank(),
              axis.ticks = element_blank(),
              axis.title = element_blank(),)-> plot_empty1
      plot_empty1
    }else{
      master_tab() %>%
        create_wind_comparision_graph_log(xxx2)
    }

  })
  written_by <- reactive({
    print("written_by")
    #session$userData$auth0_info$nickname <- NULL
    if(is_empty(session$userData$auth0_info$name)){
      ""
    }else{
      con <- renderwind_db_connect()
      con %>%
        tbl("users") %>%
        collect() -> users

      con %>%
        dbDisconnect()

      users %>%
        filter(email == session$userData$auth0_info$name) -> data
      # users %>%
      #   filter(email == "abhijith@sirpi.io") -> data

      if (nrow(data)>0) {
        data %>% pull(first_name) -> first_name
        data %>% pull(last_name) -> last_name

        if(is.na(first_name)) {
          paste0(last_name)
        } else if (is.na(last_name)) {
          paste0(first_name)
        } else if (is.na(last_name) & is.na(first_name)) {
          ""
        } else {
          paste(first_name,last_name,sep = " ")
        }

      } else {
        ""
      }
      # filter(email == "sirpiwv4@sirpi.io") %>%

    }
  })
  shear_report_data <- reactive({
    print("shear_report_data")

    client_mast_name_rec() -> clean_name

    con <- renderwind_db_connect()
    con %>%
      tbl("mast_sheet") %>%
      filter(title_name == clean_name) %>%
      collect() %>%
      slice(1) -> mast_sheet_data

    if(nrow(mast_sheet_data)>0){

      mast_sheet_data$mast_name -> mast_name
      mast_sheet_data$client -> client_name
      mast_sheet_data$site_name -> site_name

    }else{
      clean_name[1] -> mast_name
      clean_name[1] -> client_name
      clean_name[1] -> site_name
    }

    list(
      mastname = mast_name,
      sitename = site_name,
      advanced = list(threshold = 0,alpha = vals$alpha,z0 = vals$z0)
    )
  })
  timestamp_momm_table <- reactive({
    ts_winddata_mean_az()  %>%
      cbind(ts_predicted_power_law()) %>%
      mutate(time_window_id = row_number()) -> data_for_momm_ts

    data_for_momm_ts %>%
      select(contains(paste0("ws_pl_",req(new_heights()),"_m_s"))) %>%
      pull() %>%
      mean(na.rm = T) -> simple_mean_ts

    timestamp_momm_vector_pl = c()

    new_heights()->target_heights
    for(i in 1:length(target_heights)){
      get_tab_alldata_power_law(data_for_momm_ts, target_heights[i]) -> tab_alldata
      get_method_momm(tab_alldata) -> timestamp_momm
      timestamp_momm_vector_pl <- c(timestamp_momm_vector_pl, timestamp_momm)
    }
    timestamp_momm_vector_pl
  })
  monthhour_momm_table <- reactive({
    tryCatch({
      by_month_hour_winddata_mean_az() %>%
        select(c(ts,hour,month,by_month_hour_alpha_pl)) -> month_hourz
      winddata_mean_download_tsv_2() %>%
        select(-contains("WD")) %>%
        mutate(month = date_time %>%
                 lubridate::month(label = TRUE)) %>%
        mutate(hour = date_time %>%
                 hour()) %>%
        mutate(time_window_id= row_number())  -> timeseries_byhour
      timeseries_byhour %>%
        left_join(month_hourz, by=c("month","hour")) -> timeseries_byhour_all

      new_heights() %>%
        as.numeric() %>%
        map_dfc(add_col_to_df,
                timeseries_byhour_all,
                new_heights() %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()),
                new_heights() %>% as.numeric() %>%
                  lookup_sensor_colname(optimal_heights_rec()) %>%
                  parse_number(),
                "by_month_hour_alpha_pl") %>%
        mutate(time_window_id = row_number())-> predicted_windspeed_by_month_hour1

      timeseries_byhour_all %>%
        left_join(predicted_windspeed_by_month_hour1, by="time_window_id") -> data_for_momm_by_month_hour
      monthhour_momm_vector_pl = c()
      new_heights()->target_heights
      for(i in 1:length(target_heights)){
        get_tab_alldata_power_law(data_for_momm_by_month_hour, target_heights[i]) -> tab_alldata_bymonthhour

        get_method_momm(tab_alldata_bymonthhour) -> bymonthhour_momm
        monthhour_momm_vector_pl <- c(monthhour_momm_vector_pl, bymonthhour_momm)

      }
      monthhour_momm_vector_pl
    },error=function(e) {
      print("monthhour_momm_table  Failed")
      cat("ERROR :",conditionMessage(e), "\n")

    })
  })
  bymonth_predicted_transposed_filtered_plot <- function() {
    bymonth_predicted_transposed() %>%
      left_join(ws_bymonth() %>%
                  dplyr::select(month,time_window_id) %>%
                  unique(),
                by = "time_window_id") %>%
      mutate(law = law %>%
               factor() %>%
               fct_recode("Power Law" = "predicted_wind_speeds_pl",
                          "Log Law" = "predicted_wind_speeds_ll"))

  }
  bymonth_predicted_transposed_filtered_ml_plot <- function(){
    bymonth_predicted_transposed_ml() %>%
      left_join(ws_bymonth() %>%
                  select(month,time_window_id) %>%
                  unique(),
                by = "time_window_id")
  }
  plot_all_month_funcX <- function() {
    if(is.na(new_heights())){
      new_height <- 0
    }else{
      new_height <- new_heights()
    }

    month_threshold <- month_threshold_rec()

    plotsx <- c()
    i <- 1
    for (m in month_threshold){
      plotsx[[i]] <- local({
        bymonth_predicted_transposed_filtered_plot() %>%
          filter(month %in% m) -> bymonth_predicted_transposed_filtered
        bymonth_predicted_transposed_filtered_ml_plot() %>%
          filter(month %in% m) -> bymonth_predicted_transposed_filtered_ml

        ws_bymonth() %>%
          filter(month %in% m) %>%
          create_bymonth_plot(bymonth_predicted_transposed_filtered,
                              bymonth_predicted_transposed_filtered_ml,
                              heights_rec(),
                              hts_for_computation_reactive() %>% as.numeric(),
                              new_height,client_mast_name_rec(),"ByMonth Plots")

      })

      i <- i + 1

    }
    return(plotsx)

  }
  plot_all_month_funcY <- function() {
    if(is.na(new_heights())){
      new_height <- 0
    }else{
      new_height <- new_heights()
    }
    plotsy <- c()
    plotsy[[1]] <- local({

      ws_bymonth() %>%
        create_bymonth_plot(bymonth_predicted_transposed_filtered_plot(),
                            bymonth_predicted_transposed_filtered_ml_plot(),
                            heights_rec(),
                            hts_for_computation_reactive() %>% as.numeric(),
                            new_height,client_mast_name_rec(),"ByMonth Plots")
    })


    return(plotsy)

  }
  bydirection_predicted_transposed_filtered_plot <- function() {
    bydirection_predicted_transposed() %>%
      left_join(ws_bydirection() %>%
                  dplyr::select(direction,direction_id) %>%
                  unique(),
                by = "direction_id") %>%
      mutate(law = law %>%
               factor() %>%
               fct_recode("Power Law" = "predicted_wind_speeds_pl",
                          "Log Law" = "predicted_wind_speeds_ll"))

  }

  byhour_predicted_transposed_filtered_plot <- function() {
    byhour_predicted_transposed() %>%
      left_join(ws_byhour() %>%
                  select(hour,time_window_id) %>%
                  unique(),
                by = "time_window_id") %>%
      mutate(law = law %>%
               factor() %>%
               fct_recode("Power Law" = "predicted_wind_speeds_pl",
                          "Log Law" = "predicted_wind_speeds_ll"))

  }
  bydirection_predicted_transposed_filtered_ml_plot <- function(){
    bydirection_predicted_transposed_ml() %>%
      left_join(ws_bydirection() %>%
                  select(direction,direction_id) %>%
                  unique(),
                by = "direction_id")
  }

  byhour_predicted_transposed_filtered_ml_plot <- function(){
    byhour_predicted_transposed_ml() %>%
      left_join(ws_byhour() %>%
                  select(hour,time_window_id) %>%
                  unique(),
                by = "time_window_id") %>%
      mutate(law = law %>%
               factor() %>%
               fct_recode("Power Law" = "predicted_wind_speeds_pl",
                          "Log Law" = "predicted_wind_speeds_ll"))
  }
  plot_all_direction_funcX <- function() {
    if(is.na(new_heights())){
      new_height <- 0
    }else{
      new_height <- new_heights()
    }

    direction_threshold <- direction_threshold_rec()

    plotsx <- c()

    i <- 1
    for (d in direction_threshold){
      plotsx[[i]] <- local({
        bydirection_predicted_transposed_filtered_plot() %>%
          filter(direction %in% d) -> bydirection_predicted_transposed_filtered
        bydirection_predicted_transposed_filtered_ml_plot() %>%
          filter(direction %in% d) -> bydirection_predicted_transposed_filtered_ml

        ws_bydirection() %>%
          filter(direction %in% d) %>%
          create_bydirection_plot(bydirection_predicted_transposed_filtered,
                                  bydirection_predicted_transposed_filtered_ml,
                                  heights_rec(),hts_for_computation_reactive() %>% as.numeric(),
                                  new_height,client_mast_name_rec(),"ByDirection Plots")

      })

      i <- i + 1

    }
    return(plotsx)

  }


  plot_all_direction_funcY <- function() {
    if(is.na(new_heights())){
      new_height <- 0
    }else{
      new_height <- new_heights()
    }
    plotsy <- c()
    plotsy[[1]] <- local({

      ws_bydirection() %>%
        create_bydirection_plot(bydirection_predicted_transposed_filtered_plot(),
                                bydirection_predicted_transposed_filtered_ml_plot(),
                                heights_rec(),hts_for_computation_reactive() %>% as.numeric(),
                                new_height,client_mast_name_rec(),"ByDirection Plots")
    })


    return(plotsy)

  }
  plot_all_hour_funcX <- function() {
    if(is.na(new_heights())){
      new_height <- 0
    }else{
      new_height <- new_heights()
    }

    hour_threshold <- hour_threshold_rec()

    plotsx <- c()

    i <- 1
    for (h in hour_threshold){
      plotsx[[i]] <- local({
        byhour_predicted_transposed_filtered_plot() %>%
          mutate(hour = hour %>% factor()) %>%
          filter(hour %in% h) -> byhour_predicted_transposed_filtered
        byhour_predicted_transposed_filtered_ml_plot() %>%
          mutate(hour = hour %>% factor()) %>%
          filter(hour %in% h) -> byhour_predicted_transposed_ml_filtered

        ws_byhour() %>%
          filter(hour %in% h) %>%
          mutate(hour = hour %>% factor()) %>%
          create_byhour_plot(byhour_predicted_transposed_filtered,
                             byhour_predicted_transposed_ml_filtered,
                             heights_rec(),hts_for_computation_reactive() %>% as.numeric(),
                             new_height,client_mast_name_rec(),"ByHour Plots")

      })

      i <- i + 1

    }
    return(plotsx)

  }


  plot_all_hour_funcY <- function() {
    if(is.na(new_heights())){
      new_height <- 0
    }else{
      new_height <- new_heights()
    }
    plotsy <- c()
    plotsy[[1]] <- local({

      ws_byhour() %>%
        mutate(hour = hour %>% factor()) %>%
        create_byhour_plot(byhour_predicted_transposed_filtered_plot(),
                           byhour_predicted_transposed_filtered_ml_plot(),
                           heights_rec(),hts_for_computation_reactive() %>% as.numeric(),
                           new_height,client_mast_name_rec(),"ByHour Plots")
    })


    return(plotsy)

  }
  grid_plot_all_month_funcX <- function() {
    month_threshold <- month_threshold_rec()
    plotsx <- c()
    i <- 1
    for (m in month_threshold){
      plotsx[[i]] <- local({
        ts_master()  %>%
          create_grid_plot_selected_bymonth_max_ht(input$bin_frequency_bymonth,
                                                   vals$alpha,
                                                   input.bymonth_select=m,
                                                   max_height_sensor_name_optimal_table_rec(),client_mast_name_rec(),"ByMonth Distribution Plots")
      })

      i <- i + 1
    }
    return(plotsx)

  }


  grid_plot_all_month_funcY <- function() {
    month_threshold <- month_threshold_rec()
    plotsy <- c()
    plotsy[[1]] <- local({ts_master()  %>%
        create_grid_plot_selected_bymonth_max_ht(input$bin_frequency_bymonth,
                                                 vals$alpha,
                                                 month_threshold,
                                                 max_height_sensor_name_optimal_table_rec(),client_mast_name_rec(),"ByMonth Distribution Plots")
    })


    return(plotsy)

  }
  grid_plot_all_hour_funcX <- function() {
    hour_threshold <- hour_threshold_rec()
    plotsx <- c()
    i <- 1
    for (h in hour_threshold){
      plotsx[[i]] <- local({
        ts_master()  %>%
          create_grid_plot_selected_byhour_max_ht(input$bin_frequency_byhour,
                                                  vals$alpha,
                                                  h,
                                                  max_height_sensor_name_optimal_table_rec(),client_mast_name_rec(),"ByHour Distribution Plots")
      })

      i <- i + 1

    }
    return(plotsx)

  }

  grid_plot_all_hour_funcY <- function() {
    hour_threshold <- hour_threshold_rec()
    plotsy <- c()
    plotsy[[1]] <- local({ts_master()  %>%
        create_grid_plot_selected_byhour_max_ht(input$bin_frequency_byhour,
                                                vals$alpha,
                                                hour_threshold,
                                                max_height_sensor_name_optimal_table_rec(),client_mast_name_rec(),"ByHour Distribution Plots")
    })

    return(plotsy)

  }

  grid_plot_all_direction_funcX <- function() {
    direction_threshold <- direction_threshold_rec()
    plotsx <- c()
    i <- 1
    for (d in direction_threshold){
      plotsx[[i]] <- local({
        ts_master()  %>%
          create_grid_plot_selected_bydirection_max_ht(req(winddata_mean()),
                                                       vals$alpha,
                                                       input$bin3,
                                                       d,
                                                       max_height_sensor_name_optimal_table_rec(),client_mast_name_rec(),"ByDirection Distribution Plots")

      })

      i <- i + 1

    }
    return(plotsx)

  }

  grid_plot_all_direction_funcY <- function() {
    direction_threshold <- direction_threshold_rec()
    plotsy <- c()
    plotsy[[1]] <- local({ts_master()  %>%
        create_grid_plot_selected_bydirection_max_ht(req(winddata_mean()),
                                                     vals$alpha,
                                                     input$bin3,
                                                     direction_threshold,
                                                     max_height_sensor_name_optimal_table_rec(),client_mast_name_rec(),"ByDirection Distribution Plots")

    })

    return(plotsy)

  }
  plotdirection_diurnal <-  reactive({
    print("plotdirection_diurnal")
    tryCatch({
      if(nrow(req(wdcheck())) != 0){
        if(length(req(windsensor_input()))> 1){
          req(bydirection_master()) %>%
            filter(direction !="NA") %>%
            create_bydirection_diurnal_master(req(max_height_sensor_name_optimal_table_rec())) -> bydirection_diurnal_master
          bydirection_diurnal_master %>%
            create_bydirection_diurnal_plot(client_mast_name_rec(),"ByDirection Diurnal Plot") -> bydirection_diurnal_plot


          return(bydirection_diurnal_plot)

        }
      } else {
        return(
          ggplot() +
            labs(title = "NO VALID WD SENSOR")
        )
      }
    },error=function(e) {
      print("plotdirection_diurnal Failed")
      cat("ERROR :",conditionMessage(e), "\n")


    })


  })
  plot_direction_grid <- reactive({

    print("plot_direction_grid")

    if(req(click_event$x) != 0 & length(req(windsensor_input()))> 1){

      if(nrow(req(wdcheck())) != 0) {
        req(ts_master()) -> ts_master
        req(winddata_mean()) -> winddata_mean
        req(input$bin3) -> input.bin3
        req(bydirection_select_freq_input()) -> input.bydirection_select1
        req(max_height_sensor_name_optimal_table_rec()) -> max_height_sensor_name_optimal_table

        ts_master %>%
          create_grid_plot_selected_bydirection_max_ht(winddata_mean,
                                                       vals$alpha,
                                                       input.bin3,
                                                       input.bydirection_select1,
                                                       req(max_height_sensor_name_optimal_table_rec()),client_mast_name_rec(),"") -> grid_plot_selected_bydirection_max_ht

        if(length(input.bydirection_select1) == 16){
          plot_ht <- 600
        }
        if(0 < length(input.bydirection_select1) && length(input.bydirection_select1) <= 6){
          plot_ht <- 600
        }
        if(6 < length(input.bydirection_select1) && length(input.bydirection_select1) < 16){
          plot_ht <- 600
        }
        tryCatch(
          {
            if(!is.null(input$bydirection_select1)){
              return( grid_plot_selected_bydirection_max_ht)

            }else{
              return(
                ggplot() +
                  labs(title = "Please select direction")
              )
            }

          },
          error = function(e) {
            print("grid_plot_selected_bydirection_max_ht Failed")
            cat("ERROR :",conditionMessage(e), "\n")
            return(ggplot())
          }
        )

      } else {
        return(
          ggplot() +
            labs(title = "NO VALID WD SENSOR"))

      }
    }



  })

  plot_direction_propotional <- reactive({

    print("plot_direction_propotional")

    if(nrow(req(wdcheck())) != 0) {
      if(length(req(windsensor_input()))> 1){
        req(ts_master()) %>%
          create_proportion_graph_bydirection(req(max_height_sensor_name_optimal_table_rec()),client_mast_name_rec(),"ByDirection Propotional Plot") -> proportion_graph_bydirection

        return(proportion_graph_bydirection)


      }
    } else {
      return(ggplot() +
               labs(title = "NO VALID WD SENSOR")
      )
    }

  })

  plot_by_hour <- reactive({
    print("plot_by_hour")

    if(req(click_event$x) != 0 & length(req(windsensor_input()))> 1){
      req(ws_byhour()) -> ws_byhour
      req(byhour_select_input()) -> input.byhour_select
      req(byhour_predicted_transposed()) -> byhour_predicted_transposed
      req(byhour_predicted_transposed_ml()) -> byhour_predicted_transposed_ml
      req(heights_rec()) -> heights

      ws_byhour %>%
        filter(hour %in% input.byhour_select) %>%
        mutate(hour = hour %>% factor()) -> ws_byhour_filtered

      byhour_predicted_transposed %>%
        left_join(ws_byhour %>%
                    select(hour,time_window_id) %>%
                    unique(),
                  by = "time_window_id") %>%
        mutate(law = law %>%
                 factor() %>%
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll")) %>%
        mutate(hour = hour %>% factor()) %>%
        filter(hour %in% input.byhour_select) -> byhour_predicted_transposed_filtered

      byhour_predicted_transposed_ml %>%
        left_join(ws_byhour %>%
                    select(hour,time_window_id) %>%
                    unique(),
                  by = "time_window_id") %>%
        mutate(law = law %>%
                 factor() %>%
                 fct_recode("Power Law" = "predicted_wind_speeds_pl",
                            "Log Law" = "predicted_wind_speeds_ll")) %>%
        mutate(hour = hour %>% factor()) %>%
        filter(hour %in% input.byhour_select) -> byhour_predicted_transposed_ml_filtered


      if(is.na(req(new_heights()))){
        new_height <- 0
      }else{
        new_height <- req(new_heights())
      }

      if(nrow(req(byhour_master_filtered())) == 0){
        ws_byhour_filtered %>%
          create_byhour_plot(byhour_predicted_transposed_filtered,
                             byhour_predicted_transposed_ml_filtered,heights,
                             hts_for_computation_reactive() %>% as.numeric(),new_height,client_mast_name_rec(),"") -> byhour_plot
      }else{
        ws_byhour_filtered %>%
          create_byhour_plot_pl(byhour_predicted_transposed_filtered,
                                byhour_predicted_transposed_ml_filtered,
                                heights,hts_for_computation_reactive() %>% as.numeric(),
                                new_height, client_mast_name_rec(),"") -> byhour_plot
      }




      tryCatch(
        {
          if(!is.null(input$byhour_select)){
            return(byhour_plot)
          }else{
            return(
              ggplot() +
                labs(title = "Please select Hour")
            )
          }

        },
        error = function(e) {
          print("byhour_plot Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          return(ggplot())
        }
      )

    }



  })

  plot_hour_propotional <- reactive({
    print("plot_hour_propotional")
    if(nrow(req(wdcheck())) != 0) {
      if(length(req(windsensor_input()))> 1){
        req(ts_master()) %>%
          create_variation_alpha_byhour(req(hour_threshold_rec()),client_mast_name_rec(),"ByHour Propotional Plot") -> proportion_graph_byhour

        return(
          proportion_graph_byhour)

      }
    } else {
      return(
        ggplot() +
          labs(title = "NO VALID WD SENSOR")
      )
    }



  })

  plot_hour_method <- reactive({
    print("plot_hour_method")
    if(req(click_event$x) != 0 & length(req(windsensor_input()))> 1){
      tryCatch(
        {
          if(!is.null(input$byhour_select_freq)){
            return(req(ridge_plot_selected_byhour2()))
          }else{
            return(
              ggplot() +
                labs(title = "Please select Hour")
            )
          }

        },
        error = function(e) {
          print("ridge_plot_selected_byhour2 Failed")
          cat("ERROR :",conditionMessage(e), "\n")
          return(ggplot())
        }
      )


    }


  })

  ts_alpha_static_plot <- function() {
    alpha_min <- min(req(vals$alpha)) %>% as.numeric()
    alpha_max <- max(req(vals$alpha)) %>% as.numeric()

    # Cap alpha values between -0.3 and 1.3
    capped_min_alpha <- max(alpha_min, -0.3)
    capped_max_alpha <- min(alpha_max, 1.3)

    subtitle_text <- paste0("Alpha capped at ", capped_min_alpha, " to ", capped_max_alpha)

    req(ts_master()) %>%
      ggplot(aes(x = date_time, y = ts_alpha_pl)) +
      geom_line() +
      labs(
        x = " ",
        y = "Power Law Shear Alpha",
        title = client_mast_name_rec(),
        subtitle = subtitle_text
      ) +
      scale_x_datetime(date_labels = "%b %Y") +
      geom_hline(yintercept = c(1.3, -1), colour = c("blue", "red"), linetype = 2)
  }
  wind_comparison_plot_report <- function(input.summary_ht){
    print("wind_comparison_plot")

    input.summary_ht -> xxx2
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    
    if(input$drop_na_check == T){
      na_type <- "without"
    }else{
      na_type <- "with"
    }
    
    dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
    
    file_path <- file.path(dir_path, "get_extrapolation_data_ui.parquet")
    get_extrapolation_data_ui <- read_parquet(file_path)

    if(xxx2 == "NA"){
      ggplot() +
        theme(plot.caption = element_text(hjust=1,size=10,face="bold",color="red"))+
        theme(panel.background = element_rect(fill="white",color="black",size=1),
              panel.grid.major = element_line(color="#f1f1f1",size=0.3),
              panel.grid.minor = element_line(color="#f1f1f1",size=0.05))+
        annotate("text", x ='', y ='', label = "No Target Height Selected",size=13)+
        theme(axis.text = element_blank(),
              axis.ticks = element_blank(),
              axis.title = element_blank(),)-> plot_empty1
      plot_empty1
    }else{

      get_extrapolation_data_ui  %>%
        filter(`Height [M]` == input.summary_ht) %>%
        rename("Height[m]" = `Height [M]`,
               "MoMM" = `MoMM [m/s]`) -> allheights_means

      allheights_means %>%
        create_wind_comparision_graph(xxx2,client_mast_name_rec(),paste0("Wind Comparison Plot at ",xxx2,"m"))

    }

  }
  shinyValue = function(id, len) {
    unlist(lapply(seq_len(len), function(i) {
      value = input[[paste0(id, i)]]
      if (is.null(value)) NA else value
    }))
  }
  report_plots_table_download <- reactive({
    {
      client_mast_name_rec() %>%
        str_replace_all(" - ","_") %>%
        str_replace_all("-","_") %>%
        str_replace_all(" ","_") %>%
        str_split("_") %>% unlist() -> systems_name
      loc <- systems_name %>% str_detect("Exported") %>% which()
      if(is_empty(loc)){
        systems_name %>% glue_collapse(sep = " ") -> systems_name
      } else {
        systems_name[1:loc-1] %>% glue_collapse(sep = " ") -> systems_name
      }
      withProgress(message = "Generating Tables. Please wait...", {

        print("report_plots_table_download")
        if(is.null(report_summary_table())){
          print("in if report summary table")
          tibble(data = "No Data Available") %>%
            write_csv(paste0(session$token,"/Shear Analysis/03 Tables/Extrapolation-Outputs/",systems_name,"-ShearByExtrapolation-Summary-Table.csv"))
        }else{

          report_summary_table() -> tables[[1]]

          wb <- createWorkbook("Summarized Workbook")
          addWorksheet(wb,'Summary Table')
          table_name_style <- createStyle(
            fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
            textDecoration = "bold", wrapText = T
          )
          table_header_style <- createStyle(
            textDecoration = "bold", fontSize = 12, fontColour = "#FFFFFF",
            halign = "center", wrapText = T, fgFill = "#3c1759",valign = "center"
          )

          table_data_style <- createStyle(
            fontSize = 12, fontColour = "black",
            halign = "center", wrapText = T,valign = "center"
          )

          curr_row <- 4
          curr_col <- 2
          new_heights()->new_heights

          for(i in 1:length(new_heights)){
            tables[[1]] %>%
              filter(`Height [M]` == new_heights[i]) %>%
              rename(`Height  [m]` = `Height [M]`) %>%
              rename(`Mean   [m/s]`=`Mean [m/s]`)%>%
              rename(`MoMM   [m/s]`= `MoMM [m/s]`)-> df
            mergeCells(wb, "Summary Table", curr_col:(curr_col+ncol(df)-1), curr_row)
            writeData(wb, "Summary Table", paste0("For height ",new_heights[i],"m"), startCol = curr_col,
                      startRow = curr_row)
            addStyle(wb,"Summary Table",table_name_style,curr_row,curr_col, gridExpand = T)

            writeData(wb, "Summary Table", df, startCol = curr_col,
                      startRow = curr_row + 2, headerStyle = table_header_style)
            addStyle(wb,"Summary Table",table_data_style,((curr_row + 3):((curr_row + 3) + nrow(df)- 1)),
                     curr_col:curr_col + ncol(df), gridExpand = T)

            curr_row <- curr_row + nrow(df) + 4
            setColWidths(wb,1, cols = curr_col:(curr_col+ncol(df)), widths = 16)
            setRowHeights(wb,"Summary Table", rows = curr_row + 2, heights = 18)

          }

          # saveWorkbook(wb, file = paste0(session$token,"/Shear Analysis/Tables/Extrapolation-Outputs/",systems_name,"-ShearByExtrapolation-Summary-Table.xlsx"),
          #              overwrite = TRUE)

          # select(-Checkbox) -> tables[[1]]
          # tables[[1]] %>% write_csv(paste0(session$token,"/Shear Analysis/Tables/Extrapolation-Outputs/",systems_name,"-ShearByExtrapolation-Summary-Table.csv"))
        }

        # if(is.null(click_event$bymonthhourtable)){
        #   print("in report bymonthhourtable")
        #   tibble(data = "No Data Available") %>%
        #     write_csv(paste0(session$token,"/Shear Analysis/Tables/Month-Hour/",systems_name,"-ShearByMonth-Hour-VariationInAlpha-Table.csv"))
        # }else{
        #   click_event$bymonthhourtable -> tables[[4]]
        #   tables[[4]] %>% write_csv(paste0(session$token,"/Shear Analysis/Tables/Month-Hour/",systems_name,"-ShearByMonth-Hour-VariationInAlpha-Table.csv"))
        # }

        # if(is.null(click_event$powerlawtable)){
        #   tibble(data = "No Data Available") %>%
        #     # write_csv(paste0(session$token,"/Shear Analysis/Tables/Direction/",systems_name,"-ShearByDirection-VariationInAlpha-Table.csv"))
        # }else{
        #   click_event$powerlawtable  -> tables[[3]]
        #   # tables[[3]] %>% write_csv(paste0(session$token,"/Shear Analysis/Tables/Direction/",systems_name,"-ShearByDirection-VariationInAlpha-Table.csv"))
        # }

        if(is.null(wind_comparison_table())){
          tibble(data = "No Data Available") %>%
            write_csv(paste0(session$token,"/Shear Analysis/03 Tables/Extrapolation-Outputs/",systems_name,"-ShearByExtrapolation-WindComparison-Table.csv"))
        }else{
          master_tab_new()-> master_tab
          master_tab %>%
            rename(`Height[m]` = `Height [M]`) -> master_tab
          master_tab %>%
            pivot_wider(names_from =Method, values_from = c(`Windspeed [m/s]`,`MoMM [m/s]`)) -> req_data

          colnames(req_data)  <- req_data %>%
            colnames() %>%
            gsub(pattern = "Windspeed [m/s]_",replacement = "",fixed = T) %>%
            gsub(pattern = "MoMM [m/s]_",replacement = "",fixed = T)

          req_data %>%
            select(c(1:8)) -> mean_data

          mean_data %>%

            mutate(Timestamp=Timestamp %>% round(3)) %>%
            mutate(Constant=Constant %>% round(3) ) %>%
            mutate(Month=Month %>% round(3) ) %>%
            mutate(Hour=Hour %>% round(3)) %>%
            mutate(`Month Hour`=`Month Hour` %>% round(3)) %>%
            mutate(Direction=Direction %>% round(3) ) %>%
            filter(Law != "Log") %>%
            select(-Law) -> power_mean_data

          mean_data %>%
            mutate(Constant=Constant %>% round(3) ) %>%
            mutate(Month=Month %>% round(3) ) %>%
            mutate(Hour=Hour %>% round(3)) %>%
            filter(Law == "Log") %>%
            janitor::remove_empty() %>%
            select(-Law) -> log_mean_data
          req_data %>%
            select(c(1:2),c(9:14)) -> momm_data

          momm_data %>%
            mutate(Timestamp=Timestamp %>% round(3)) %>%
            mutate(Constant=Constant %>% round(3) ) %>%
            mutate(Month=Month %>% round(3)  ) %>%
            mutate(Hour=Hour %>% round(3)) %>%
            mutate(`Month Hour`=`Month Hour` %>% round(3) ) %>%
            mutate(Direction=Direction %>% round(3) ) %>%
            filter(Law != "Log") %>%
            select(-Law) -> power_momm_data


          momm_data %>%
            mutate(Constant=Constant %>% round(3) ) %>%
            mutate(Month=Month %>% round(3)) %>%
            mutate(Hour=Hour %>% round(3)) %>%
            filter(Law == "Log") %>%
            janitor::remove_empty() %>%
            select(-Law) -> log_momm_data



          wb <- createWorkbook("Summarized Workbook")
          addWorksheet(wb,'Mean')

          addWorksheet(wb,'MoMM')
          table_name_style <- createStyle(
            fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
            textDecoration = "bold", wrapText = T
          )
          table_header_style <- createStyle(
            textDecoration = "bold", fontSize = 12, fontColour = "#FFFFFF",
            halign = "center", wrapText = T, fgFill = "#3c1759"
          )


          table_data_style <- createStyle(
            fontSize = 12, fontColour = "black",
            halign = "center", wrapText = T,
          )

          curr_row <- 4

          curr_col <- 2

          mergeCells(wb, "Mean", curr_col:(curr_col+ncol(power_mean_data)-1), curr_row)
          writeData(wb, "Mean", paste0("Power Law Methods"), startCol = curr_col,
                    startRow = curr_row)
          addStyle(wb,"Mean",table_name_style,curr_row,curr_col, gridExpand = T)
          writeData(wb, "Mean",power_mean_data, startCol = curr_col,
                    startRow = curr_row + 2,headerStyle = table_header_style)
          setColWidths(wb,1, cols = curr_col:(curr_col+ncol(power_mean_data)), widths = 12)

          curr_col <- curr_col+ncol(power_mean_data) + 1

          mergeCells(wb, "Mean", curr_col:(curr_col+ncol(log_mean_data)), curr_row)
          writeData(wb, "Mean", paste0("Log Law Methods"), startCol = curr_col,
                    startRow = curr_row)
          addStyle(wb,"Mean",table_name_style,curr_row,curr_col, gridExpand = T)
          writeData(wb, "Mean",log_mean_data, startCol = curr_col,
                    startRow = curr_row + 2,headerStyle = table_header_style)
          setColWidths(wb,1, cols = curr_col:(curr_col+ncol(log_mean_data)), widths = 12)

          curr_row <- 4



          curr_col <- 2



          mergeCells(wb, "MoMM", curr_col:(curr_col+ncol(power_momm_data)-1), curr_row)
          writeData(wb, "MoMM", paste0("Power Law Methods"), startCol = curr_col,
                    startRow = curr_row)
          addStyle(wb,"MoMM",table_name_style,curr_row,curr_col, gridExpand = T)
          writeData(wb, "MoMM",power_momm_data, startCol = curr_col,
                    startRow = curr_row + 2,headerStyle = table_header_style)


          setColWidths(wb,2, cols = curr_col:(curr_col+ncol(power_momm_data)), widths = 12)

          curr_col <- curr_col+ncol(power_momm_data) + 1


          mergeCells(wb, "MoMM", curr_col:(curr_col+ncol(log_momm_data)), curr_row)

          writeData(wb, "MoMM", paste0("Log Law Methods"), startCol = curr_col,
                    startRow = curr_row)
          addStyle(wb,"MoMM",table_name_style,curr_row,curr_col, gridExpand = T)
          writeData(wb, "MoMM",log_momm_data, startCol = curr_col,
                    startRow = curr_row + 2,headerStyle = table_header_style)
          setColWidths(wb,2, cols = curr_col:(curr_col+ncol(log_momm_data)), widths = 12)



          # saveWorkbook(wb, file =paste0(session$token,"/Shear Analysis/Tables/Extrapolation-Outputs/",systems_name,"-ShearByExtrapolation-WindComparison-Table.xlsx"),
          #              overwrite = TRUE)



          #wind_comparison_table() -> tables[[2]]
          #tables[[2]] %>% write_csv(paste0(session$token,"/Shear Analysis/Tables/Extrapolation-Outputs/",systems_name,"-ShearByExtrapolation-WindComparison-Table.csv"))
        }
        # if(is.null(final_wind_estimate())){
        #   tibble(data = "No Data Available") %>%
        #     write_csv(paste0(session$token,"/Plots_Tables/Extrapolation-Outputs/Tables/Final_wind_estimate_table.csv"))
        # } else {
        #   final_wind_estimate() -> tables[[5]]
        #   names(tables)[[5]] = "Final Wind Estimate"
        #   tables[[5]] %>% write_csv(paste0(session$token,"/Plots_Tables/Extrapolation-Outputs/Tables/Final_wind_estimate_table.csv"))
        # }
        {
          time_stamp_method <- ts_master()%>% select(date_time,ts_alpha_pl,ts_z0_ll) %>% mutate(ts_alpha_pl = round(ts_alpha_pl,4))
          colnames(time_stamp_method) <- c("Date Time","Alpha","Z0")
          wb <- createWorkbook("Summarized Workbook")
          addWorksheet(wb,'Configuration')
          addWorksheet(wb,'Summary')
          addWorksheet(wb,'Alpha Z0 Timestamp Method')
          addWorksheet(wb,'Alpha Other Methods')
          addWorksheet(wb,'Z0 Other Methods')
          table_name_style <- createStyle(
            fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
            textDecoration = "bold", wrapText = T
          )
          table_header_style <- createStyle(
            textDecoration = "bold", fontSize = 12, fontColour = "#FFFFFF",
            halign = "center", wrapText = T, fgFill = "#3c1759"
          )

          curr_row <- 4
          curr_col <- 2
          if (!is.null(time_stamp_method)) {

            mergeCells(wb, "Alpha Z0 Timestamp Method", curr_col:(curr_col+ncol(time_stamp_method)-1), curr_row)
            writeData(wb, "Alpha Z0 Timestamp Method", 'Timeseries Alpha', startCol = curr_col,
                      startRow = curr_row)
            writeData(wb, "Alpha Z0 Timestamp Method", time_stamp_method, startCol = curr_col,
                      startRow = curr_row + 2, headerStyle = table_header_style)

            curr_col <- curr_col + ncol(time_stamp_method) + 1
            addStyle(wb,"Alpha Z0 Timestamp Method",table_name_style,curr_row,2:(curr_col-2), gridExpand = T)
            setColWidths(wb,3, cols = 1:curr_col, widths = 11)

          }

          table_alpha <- list()

          table_alpha[['constant']] = constant_master() %>% select(constant_alpha_pl) %>% rename( Alpha = constant_alpha_pl)%>% mutate_if(is.numeric, round, digits=4)
          table_alpha[['month']] = bymonth_master() %>% select(month , bymonth_alpha_pl) %>% rename (Alpha = bymonth_alpha_pl,Month = month) %>% mutate_if(is.numeric, round, digits=4)
          table_alpha[['hour']] = byhour_master() %>% select(hour,byhour_alpha_pl) %>% rename(Alpha = byhour_alpha_pl,Hour = hour) %>% mutate_if(is.numeric, round, digits=4)
          table_alpha[['direction']] = bydirection_master_checked() %>% na.omit() %>% select(direction,bydirection_alpha_pl)%>% rename(Alpha = bydirection_alpha_pl,Direction = direction) %>% mutate_if(is.numeric, round, digits=4)
          table_alpha[['month hour']] = by_month_hour_master() %>% select(month,hour,by_month_hour_alpha_pl) %>% rename(Alpha = by_month_hour_alpha_pl,Hour = hour,Month = month)%>% pivot_wider(names_from = Month,values_from = Alpha) %>% mutate_if(is.numeric, round, digits=4)

          for (i in seq_along(table_alpha)) {
            if (is.null(table_alpha[[i]])) {
              print("Not printing a table since it's NULL")
            }
            else {
              mergeCells(wb, "Alpha Other Methods", curr_col:(curr_col+ncol(table_alpha[[i]])-1), curr_row)
              writeData(wb, "Alpha Other Methods", toupper(names(table_alpha)[i]), startCol = curr_col,
                        startRow = curr_row)
              writeData(wb, "Alpha Other Methods", table_alpha[[i]], startCol = curr_col,
                        startRow = curr_row + 2, headerStyle = table_header_style)


              curr_col <- curr_col + ncol(table_alpha[[i]]) + 1
            }
          }

          addStyle(wb,"Alpha Other Methods",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
          setColWidths(wb,4, cols = 1:curr_col, widths = 11)



          config <- configutation_selected() %>% rename(`Parameters:` = Param)


          curr_row <- 4
          curr_col <- 2
          if (!is.null(config)) {

            mergeCells(wb, "Configuration", curr_col:(curr_col+ncol(config)-1), curr_row)
            writeData(wb, "Configuration", 'Configuration', startCol = curr_col,
                      startRow = curr_row)
            writeData(wb, "Configuration", config, startCol = curr_col,
                      startRow = curr_row + 2, headerStyle = table_header_style)

            curr_col <- curr_col + ncol(config) + 1
            addStyle(wb,"Configuration",table_name_style,curr_row,2:(curr_col-2), gridExpand = T)
            setColWidths(wb,1, cols = 1:curr_col, widths = 11)

          }

          curr_row <- 4
          curr_col <- 2

          table_z0 <- list()


          table_z0[['constant']] = constant_master() %>% select(constant_z0_ll) %>% rename( Z0 = constant_z0_ll)
          table_z0[['month']] = bymonth_master() %>% select(month , bymonth_z0_ll) %>% rename (Z0 = bymonth_z0_ll,Month = month)
          table_z0[['hour']] = byhour_master() %>% select(hour,byhour_z0_ll ) %>% rename(Z0 = byhour_z0_ll ,Hour = hour)
          table_z0[['direction']] = bydirection_master_checked() %>% na.omit() %>% select(direction,bydirection_z0_ll )%>% rename(Z0 = bydirection_z0_ll,Direction = direction)
          table_z0[['month hour']] = by_month_hour_master() %>% select(month,hour,by_month_hour_z0_ll) %>% rename(Z0 = by_month_hour_z0_ll,Hour = hour,Month = month)%>% pivot_wider(names_from = Month,values_from = Z0)




          for (i in seq_along(table_z0)) {
            if (is.null(table_z0[[i]])) {
              print("Not printing a table since it's NULL")
            }
            else {
              mergeCells(wb, "Z0 Other Methods", curr_col:(curr_col+ncol(table_z0[[i]])-1), curr_row)
              writeData(wb, "Z0 Other Methods", toupper(names(table_z0)[i]), startCol = curr_col,
                        startRow = curr_row)
              writeData(wb, "Z0 Other Methods", table_z0[[i]], startCol = curr_col,
                        startRow = curr_row + 2, headerStyle = table_header_style)

              curr_col <- curr_col + ncol(table_z0[[i]]) + 1
            }
          }

          addStyle(wb,"Z0 Other Methods",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
          setColWidths(wb,5, cols = 1:curr_col, widths = 11)



          req(res_2_filtered()) -> res2_data_1

          as.logical(shinyValue(paste0("x", as.character(req(click_event$x)), "y", as.character(req(click_event$y)),
                                       "z", as.character(req(click_event$z))), nrow(req(res2_data_1)))) -> cbox_data_1



          curr_row <- 4
          curr_col <- 2

          summary_table <- list()

          summary_table[['Summary']] <- master_tab_new() %>% select(Law,Method,`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`)%>% rename(`Height [m]` = `Height [M]`,`Mean Wind Speed [m/s]` = `Windspeed [m/s]`) %>% arrange(`Height [m]`) %>% mutate_if(is.numeric,round,4)

          summary_table[['Selected Summary']] <- sum_selected() %>% mutate_if(is.numeric,round,4) %>% rename(`Height [m]` = `Height [M]`,`Mean Wind Speed [m/s]` = `Windspeed [m/s]`)
          # summary_table[['Selected Summary']] <- res2_data_1[cbox_data_1,] %>% select(Law,Method,`Height[m]`,`Windspeed [m/s]`,MoMM)%>% rename(`MoMM [m/s]` = MoMM) %>% mutate_if(is.numeric,round,4)




          for (i in seq_along(summary_table)) {
            if (is.null(summary_table[[i]])) {
              print("Not printing a table since it's NULL")
            }
            else {
              mergeCells(wb, "Summary", curr_col:(curr_col+ncol(summary_table[[i]])-1), curr_row)
              writeData(wb, "Summary", toupper(names(summary_table)[i]), startCol = curr_col,
                        startRow = curr_row)
              writeData(wb, "Summary", summary_table[[i]], startCol = curr_col,
                        startRow = curr_row + 2, headerStyle = table_header_style)


              curr_col <- curr_col + ncol(summary_table[[i]]) + 1
            }
          }
          new_heights() -> target_heights
          length(target_heights)->row_size
          print("Line #8200")
          addStyle(wb,"Summary",table_name_style,curr_row,1:(curr_col-2), gridExpand = T)
          addStyle(wb,"Summary",table_data_style,((curr_row+3):(row_size*20)) ,1:(curr_col-2), gridExpand = T)
          setColWidths(wb,2, cols = 1:curr_col, widths = "18")
          saveWorkbook(wb, file = paste0(session$token,"/Shear Analysis/03 Tables/",systems_name,"-Shear-Summary-Alpha-Z0.xlsx"),
                       overwrite = TRUE)
        }

        ts_master() %>%
          select(-(c('time_window_id.x','ts_slope_ll','time_window_id.y','ts','time_window_id','ts_alpha_pl','ts_z0_ll'))) %>%
          rename(Alpha = ts_alpha_pl_capped,Z0 = ts_z0_ll_capped, `Date/Time` = date_time) %>%
          mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
          mutate(Alpha = Alpha %>%  round(4)) %>%
          mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
          mutate(WD = WD %>%  round(1)) %>%
          rename("WD[\u00b0]" = WD) %>%
          mutate_at( vars( starts_with("ws_") ),
                     funs( if_else( is.na(.), 0, .) ) )-> sheet1

        colnames(sheet1) <- gsub("_m_s"," [m/s]",colnames(sheet1))

        constant_master() %>%
          select(-(c('ts','time_window_id','constant_slope_ll','constant_alpha_pl','constant_z0_ll'))) %>%
          rename(Alpha = constant_alpha_pl_capped,Z0 = constant_z0_ll_capped) %>%
          mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
          mutate(Alpha = Alpha %>%  round(4)) %>%
          mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
          mutate_at( vars( starts_with("ws_") ),
                     funs( if_else( is.na(.), 0, .) ) )-> sheet2

        colnames(sheet2) <- gsub("_m_s"," [m/s]",colnames(sheet2))
        print("Line #8225")
        bymonth_master() %>%
          select(-(c('ts','time_window_id','bymonth_slope_ll','bymonth_alpha_pl','bymonth_z0_ll'))) %>%
          rename(Alpha = bymonth_alpha_pl_capped, Z0 = bymonth_z0_ll_capped) %>%
          mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
          mutate(Alpha = Alpha %>%  round(4)) %>%
          mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
          mutate_at( vars( starts_with("ws_") ),
                     funs( if_else( is.na(.), 0, .) ) )-> sheet3

        colnames(sheet3) <- gsub("_m_s"," [m/s]",colnames(sheet3))

        byhour_master()%>%
          select(-(c('ts','time_window_id','byhour_slope_ll','byhour_alpha_pl','byhour_z0_ll'))) %>%
          rename(Alpha = byhour_alpha_pl_capped , Z0 = byhour_z0_ll_capped) %>%
          mutate_at(vars(starts_with('ws')),funs(round(.,3))) %>%
          mutate(Alpha = Alpha %>%  round(4)) %>%
          mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
          mutate_at( vars( starts_with("ws_") ),
                     funs( if_else( is.na(.), 0, .) ) )-> sheet4

        colnames(sheet4) <- gsub("_m_s"," [m/s]",colnames(sheet4))

        by_month_hour_master() %>%
          select(-(c('ts','time_window_id','by_month_hour_slope_ll','by_month_hour_alpha_pl','by_month_hour_z0_ll'))) %>%
          rename(Alpha = by_month_hour_alpha_pl_capped , Z0 = by_month_hour_z0_ll_capped) %>%
          mutate_at(vars(starts_with('ws')),funs(round(.,3)))%>%
          mutate(Alpha = Alpha %>%  round(4)) %>%
          mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
          mutate_at( vars( starts_with("ws_") ),
                     funs( if_else( is.na(.), 0, .) ) )-> sheet5
        print("Line #8250")
        colnames(sheet5) <- gsub("_m_s"," [m/s]",colnames(sheet5))

        bydirection_master_checked() %>%
          select(-(c('ts','direction_id','bydirection_slope_ll','bydirection_alpha_pl','bydirection_z0_ll'))) %>%
          rename(Alpha = bydirection_alpha_pl_capped , Z0 = bydirection_z0_ll_capped) %>%
          mutate_at(vars(starts_with('ws')),funs(round(.,3)))%>%
          mutate(Alpha = Alpha %>%  round(4)) %>%
          mutate(Z0 =if_else(Z0<0.0001,Z0,Z0 %>% round(4))) %>%
          drop_na(direction) %>%
          mutate_at( vars( starts_with("ws_") ),
                     funs( if_else( is.na(.), 0, .) ) )-> sheet6
        colnames(sheet6) <- gsub("_m_s"," [m/s]",colnames(sheet6))

        sheet6[!grepl("NA",sheet6$direction),] -> sheet6
        # sheet1 %>%
        #   mutate(across(everything(), as.character)) -> sheet1
        # sheet2 %>%
        #   mutate(across(everything(), as.character) ) -> sheet2
        # sheet3 %>%
        #   mutate(across(everything(), as.character)) -> sheet3
        # sheet4 %>%
        #   mutate(across(everything(), as.character)) -> sheet4
        # sheet5 %>%
        #   mutate(across(everything(), as.character)) -> sheet5
        # sheet6 %>%
        #   mutate(across(everything(), as.character)) -> sheet6
        print("Line #8275")
        # sheet1 %>% replace(is.na(sheet1),"") -> sheet1
        # sheet2 %>%  replace(is.na(sheet2),"") -> sheet2
        # sheet3 %>%  replace(is.na(sheet3),"") -> sheet3
        # sheet4 %>%  replace(is.na(sheet4),"") -> sheet4
        # sheet5 %>%  replace(is.na(sheet5),"") -> sheet5
        # sheet6 %>%  replace(is.na(sheet6),"") -> sheet6
        print("Line #8282")
        wb <- createWorkbook(paste0("Summary Table"))

        headerStyle <- createStyle(fontSize = 12,
                                   fontColour = "#FFFFFF",
                                   halign = "center",
                                   fgFill = "#361752",
                                   border="TopBottom",
                                   borderColour = "#000000")

        addWorksheet(wb, "Time Series", gridLines = FALSE)
        writeData(wb, sheet = 1, sheet1, rowNames = TRUE)
        setColWidths(wb, 1, cols = 2:(ncol(sheet1)+1), widths = 20)
        addStyle(wb, sheet = 1, headerStyle, rows = 1, cols = 1:(ncol(sheet1)+1), gridExpand = TRUE)

        addWorksheet(wb, "Constant", gridLines = FALSE)
        writeData(wb, sheet = 2, sheet2, rowNames = TRUE)
        setColWidths(wb, 2, cols = 2:(ncol(sheet2)+1), widths = 20)
        addStyle(wb, sheet = 2, headerStyle, rows = 1, cols = 1:(ncol(sheet2)+1), gridExpand = TRUE)

        addWorksheet(wb, "By Month", gridLines = FALSE)
        writeData(wb, sheet = 3, sheet3, rowNames = TRUE)
        setColWidths(wb, 3, cols = 3:(ncol(sheet3)+1), widths = 20)
        addStyle(wb, sheet = 3, headerStyle, rows = 1, cols = 1:(ncol(sheet3)+1), gridExpand = TRUE)

        addWorksheet(wb, "By Hour", gridLines = FALSE)
        writeData(wb, sheet = 4, sheet4, rowNames = TRUE)
        setColWidths(wb, 4, cols = 3:(ncol(sheet4)+1), widths = 20)
        addStyle(wb, sheet = 4, headerStyle, rows = 1, cols = 1:(ncol(sheet4)+1), gridExpand = TRUE)

        addWorksheet(wb, "By Hour and Month", gridLines = FALSE)
        writeData(wb, sheet = 5, sheet5, rowNames = TRUE)
        setColWidths(wb, 5, cols = 4:(ncol(sheet5)+1), widths = 20)
        addStyle(wb, sheet = 5, headerStyle, rows = 1, cols = 1:(ncol(sheet5)+1), gridExpand = TRUE)

        addWorksheet(wb, "By Direction", gridLines = FALSE)
        writeData(wb, sheet = 6, sheet6, rowNames = TRUE)
        setColWidths(wb, 6, cols = 4:(ncol(sheet6)+1), widths = 20)
        addStyle(wb, sheet = 6, headerStyle, rows = 1, cols = 1:(ncol(sheet6)+1), gridExpand = TRUE)

        saveWorkbook(wb, file = paste0(session$token,"/Shear Analysis/03 Tables/",systems_name,"-Shear-All-Method-Data.xlsx"),
                     overwrite = TRUE)
        print("Line #8324")
      })
      i <- theme(panel.background = element_rect(fill = "white",
                                                 color = "white",
                                                 size = 1),
                 plot.background = element_rect(fill = "white",
                                                color = "white",
                                                size = 1),
                 panel.grid.major = element_line(color = "#F1F1F1", size = 0.3),
                 panel.grid.minor = element_line(color = "#F1F1F1", size = 0.05),
                 plot.title = element_text(face = "bold", size = 33),
                 plot.subtitle = element_text(face = "bold", size = 20),
                 axis.title = element_text(face = "bold", size = 25),
                 axis.text = element_text(face = "bold", size = 20),
                 legend.text = element_text(face = "bold", size = 20),
                 legend.title = element_text(face = "bold", size = 25),
                 legend.position = "right" ,  legend.key.size = unit(1, "cm"),
                 legend.key.width = unit(1, "cm"),
                 legend.key.height = unit(0.8, "cm"),
                 axis.ticks = element_blank())




      print(1)

      tryCatch({
        CheckboxGroupInput.windsensor() -> array
        list() -> constant_plot_list
        array %>%
          str_replace_all("_", " ") -> array

        if(is.na(new_heights())){
          new_height <- 0
        }else{
          new_height <- new_heights()
        }

        for(x in 1:length(array)){
          array[x] %>%
            str_split(" ") %>%
            unlist() %>%
            as.numeric() -> array_to_use

          winddata_mean_for_diff_combs(array_to_use,data_from_cron()$winddata_mean0) -> winddata_mean_fordiffcombs
          winddata_mean_constant_for_diff_combs(winddata_mean_fordiffcombs) -> winddata_mean_constantfordiffcombs
          ws_constant_for_diff_combs(winddata_mean_constantfordiffcombs) -> ws_constantfordiffcombs


          ws_constantfordiffcombs %>%
            create_constant_plot(constant_predicted_transposed(),
                                 constant_predicted_transposed_ml(),
                                 heights_rec(),array[x] %>% unlist()  %>% as.numeric(),new_height,client_mast_name_rec(),"Constant Plot", req(value_box_alpha_z0())) -> constant_plot_list[[x]]
          constant_plot_location <- paste0("constantcomb",x,".png")
          ggsave(constant_plot_location,plot =constant_plot_list[[x]],width = 20,height = 10,units = "in",dpi = 100)
          add_logo(constant_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(constant_plot_location)
        }
      },error = function(e){
        cat("ERROR :",conditionMessage(e), "\n")
        constant_plot_location <- paste0("constantcomb",x,".png")
        ggsave(constant_plot_location, plot = no_data_plot(),
               width = 20,height = 10,units = "in",dpi = 100)
      })
      print(2)
      CheckboxGroupInput.windsensor() -> array
      for(x in 1:length(array)){
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Constant/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Month/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Shear-Profile-Plots/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Distribution plots/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Direction/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Shear-Profile-Plots/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Distribution-Plots/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Hour/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Shear-Profile-Plots/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Distribution-plots/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Timestamp/",array[x]))
        dir.create(paste0(session$token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",array[x]))
      }
      is_download$yes <- TRUE
      for(x in 1:length(array)){
        is_download$comb <- array[x]
        tryCatch({
          constant_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Constant/",array[x],"/Constant-Shear-Profile-Plot.png")
          ggsave(constant_plot_location,plot = constant_plot() + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(constant_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(constant_plot_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          constant_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Constant/",array[x],"/Constant-Shear-Profile-Plot.png")
          ggsave(constant_plot_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })
        tryCatch({
          timestamp_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Timestamp/",array[x],"/ByTimestamp-Histogram-Plot.png")
          ggsave(timestamp_plot_location,plot = req(ts_overlay_freq_dist_plot()) + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(timestamp_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(timestamp_plot_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          timestamp_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Timestamp/",array[x],"/ByTimestamp-Histogram-Plot.png")
          ggsave(timestamp_plot_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })

        print(3)
        tryCatch({
          month_alpha_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Month/",array[x],"/ByMonth-Bar-Graph.png")
          ggsave(month_alpha_plot_location,plot = bymonth_alpha_bar_graph() + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(month_alpha_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(month_alpha_plot_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          month_alpha_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Month/",array[x],"/ByMonth-Bar-Graph.png")
          ggsave(month_alpha_plot_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


        print(4)
        tryCatch({
          hour_diurnal_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/",array[x],"/ByHour-Diurnal-Shear-Plot.png")
          ggsave(hour_diurnal_plot_location,plot = diurnal_master_plot() + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(hour_diurnal_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(hour_diurnal_plot_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          hour_diurnal_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/",array[x],"/ByHour-Diurnal-Shear-Plot.png")
          ggsave(hour_diurnal_plot_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


        print(5)
        tryCatch({
          hour_shear_profile_location <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/",array[x],"/ByHour-Monthly-Diurnal-Profiles.png")
          ggsave(hour_shear_profile_location,plot = powerlaw_exponent() + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(hour_shear_profile_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(hour_shear_profile_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          hour_shear_profile_location <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/",array[x],"/ByHour-Monthly-Diurnal-Profiles.png")
          ggsave(hour_shear_profile_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


        print(6)
        tryCatch({
          direction_windrose_location <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/",array[x],"/ByDirection-Shear-WindRose.png")
          ggsave(direction_windrose_location,plot = Bydirection_wind_rose_reac() + i,width = 15,height = 15,units = "in",dpi = 100)
          add_logo(direction_windrose_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(direction_windrose_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          direction_windrose_location <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/",array[x],"/ByDirection-Shear-WindRose.png")
          ggsave(direction_windrose_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })

        print(7)
        tryCatch({
          month_ridge_location <- paste0(session$token,"/Shear Analysis/01 Plots/Month/",array[x],"/ByMonth-Ridgeline-Plot.png")
          ggsave(month_ridge_location,plot = ridge_plot_all_month() + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(month_ridge_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(month_ridge_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          month_ridge_location <- paste0(session$token,"/Shear Analysis/01 Plots/Month/",array[x],"/ByMonth-Ridgeline-Plot.png")
          ggsave(month_ridge_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


        print(8)
        tryCatch({
          direction_diurnal_location <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/",array[x],"/ByDirection-Diurnal-Plot.png")
          ggsave(direction_diurnal_location,plot = plotdirection_diurnal() + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(direction_diurnal_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(direction_diurnal_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          direction_diurnal_location <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/",array[x],"/ByDirection-Diurnal-Plot.png")
          ggsave(direction_diurnal_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


        print(9)
        tryCatch({
          direction_proportional_location <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/",array[x],"/ByDirection-Diurnal-Proportional-Plot.png")
          ggsave(direction_proportional_location,plot = plot_direction_propotional() + i,width = 20,height = 10,units = "in",dpi = 100)
          add_logo(direction_proportional_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(direction_proportional_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          direction_proportional_location <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/",array[x],"/ByDirection-Diurnal-Proportional-Plot.png")
          ggsave(direction_proportional_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


        print(10)
        tryCatch({
          hour_proportional_location <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/",array[x],"/ByHour-Proportional-Plot.png")
          ggsave(hour_proportional_location,plot = plot_hour_propotional() + i,height = 10,width = 20,units = "in",dpi = 100)
          add_logo(hour_proportional_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(hour_proportional_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          hour_proportional_location <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/",array[x],"/ByHour-Proportional-Plot.png")
          ggsave(hour_proportional_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


        print(11)
        tryCatch({
          ts_alpha_static_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Timestamp/",array[x],"/ByTimestamp-Alpha-TimeSeries-Plot.png")
          ggsave(ts_alpha_static_plot_location,plot = ts_alpha_static_plot() + i,
                 width = 20,height = 10,units = "in",dpi = 100)
          add_logo(ts_alpha_static_plot_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
            image_write(ts_alpha_static_plot_location)
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          ts_alpha_static_plot_location <- paste0(session$token,"/Shear Analysis/01 Plots/Timestamp/",array[x],"/ByTimestamp-Alpha-TimeSeries-Plot.png")
          ggsave(ts_alpha_static_plot_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })

        MonthplotsX <- plot_all_month_funcX()
        MonthplotsY <- plot_all_month_funcY()

        DirectionplotsX <- plot_all_direction_funcX()
        DirectionplotsY <- plot_all_direction_funcY()

        HourplotsX <- plot_all_hour_funcX()
        HourplotsY <- plot_all_hour_funcY()

        GridMonthplotsX <- grid_plot_all_month_funcX()
        GridMonthplotsY <- grid_plot_all_month_funcY()

        GridHourplotsX <- grid_plot_all_hour_funcX()
        GridHourplotsY <- grid_plot_all_hour_funcY()

        GridDirectionplotsX <- grid_plot_all_direction_funcX()
        GridDirectionplotsY <- grid_plot_all_direction_funcY()

        month_threshold <- month_threshold_rec()
        hour_threshold <- hour_threshold_rec()
        direction_threshold <- direction_threshold_rec()

        print(12)
        # tryCatch({
        #   j <- 1
        #   for (m in month_threshold){
        #     print(m)
        #     month_plot_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Shear-Profile-Plots/",array[x],"/ByMonth-",month.name[match(m,month.abb)],"-Profile-Plot.png")
        #     ggsave(filename = month_plot_location1, plot = MonthplotsX[[j]] + i,
        #            width = 20,height = 10,units = "in",dpi = 100)
        #     add_logo(month_plot_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        #       image_write(month_plot_location1)
        #
        #     month_plot_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Distribution plots/",array[x],"/ByMonth-Distribution-plot-",month.name[match(m,month.abb)],".png")
        #
        #     ggsave(month_plot_location2, plot = GridMonthplotsX[[j]] + i,
        #            width = 20,height = 10,units = "in",dpi = 100)
        #     add_logo(month_plot_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        #       image_write(month_plot_location2)
        #     j <- j + 1
        #   }
        # },error = function(e){
        #   cat("ERROR :",conditionMessage(e), "\n")
        #   month_plot_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Shear-Profile-Plots/",array[x],"/ByMonth-",month.name[match(m,month.abb)],"-Profile-Plot.png")
        #   ggsave(month_plot_location1, plot = no_data_plot(),
        #          width = 20,height = 10,units = "in",dpi = 100)
        #   month_plot_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Distribution plots/",array[x],"/ByMonth-Distribution-plot-",month.name[match(m,month.abb)],".png")
        #   ggsave(month_plot_location2, plot = no_data_plot(),
        #          width = 20,height = 10,units = "in",dpi = 100)
        # })
        #
        # print(13)
        # tryCatch({
        #   j <- 1
        #   for (h in hour_threshold){
        #     print(h)
        #     hour_plot_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Shear-Profile-Plots/",array[x],"/ByHour-",toOrdinal::toOrdinal(as.numeric(h)),"-Hour-Profile-Plot.png")
        #     ggsave(hour_plot_location1, plot = HourplotsX[[j]] + i,
        #            width = 20,height = 10,units = "in",dpi = 100)
        #     add_logo(hour_plot_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        #       image_write(hour_plot_location1)
        #
        #     hour_plot_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Distribution-plots/",array[x],"/ByHour-Distribution-",toOrdinal::toOrdinal(as.numeric(h)),"-Hour.png")
        #
        #     ggsave(hour_plot_location2, plot = GridHourplotsX[[j]] + i,
        #            width = 20,height = 10,units = "in",dpi = 100)
        #     add_logo(hour_plot_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        #       image_write(hour_plot_location2)
        #
        #     j <- j + 1
        #   }
        # },error = function(e){
        #   cat("ERROR :",conditionMessage(e), "\n")
        #   hour_plot_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Shear-Profile-Plots/",array[x],"/ByHour-",toOrdinal::toOrdinal(as.numeric(h)),"-Hour-Profile-Plot.png")
        #   ggsave(hour_plot_location1, plot = no_data_plot(),
        #          width = 20,height = 10,units = "in",dpi = 100)
        #   hour_plot_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Distribution-plots/",array[x],"/ByHour-Distribution-",toOrdinal::toOrdinal(as.numeric(h)),"-Hour.png")
        #   ggsave(hour_plot_location2, plot = no_data_plot(),
        #          width = 20,height = 10,units = "in",dpi = 100)
        # })
        #
        # print(14)
        # tryCatch({
        #   j <- 1
        #   for (d in direction_threshold){
        #     print(d)
        #
        #     direction_plot_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Shear-Profile-Plots/",array[x],"/ByDirection-Profile-Plot-",d,".png")
        #     ggsave(direction_plot_location1, plot = DirectionplotsX[[j]] + i,
        #            width = 20,height = 10,units = "in",dpi = 100)
        #     add_logo(direction_plot_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        #       image_write(direction_plot_location1)
        #
        #
        #     direction_plot_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Distribution-Plots/",array[x],"/ByDirection-Distribution-Plot-",d,".png")
        #     ggsave(direction_plot_location2, plot = GridDirectionplotsX[[j]] + i,
        #            width = 20,height = 10,units = "in",dpi = 100)
        #     add_logo(direction_plot_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
        #       image_write(direction_plot_location2)
        #     j <- j + 1
        #   }
        # },error = function(e){
        #   cat("ERROR :",conditionMessage(e), "\n")
        #   direction_plot_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Shear-Profile-Plots/",array[x],"/ByDirection-Profile-Plot-",d,".png")
        #   ggsave(direction_plot_location1, plot = no_data_plot(),
        #          width = 20,height = 10,units = "in",dpi = 100)
        #   direction_plot_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Distribution-Plots/",array[x],"/ByDirection-Distribution-Plot-",d,".png")
        #   ggsave(direction_plot_location2, plot = no_data_plot(),
        #          width = 20,height = 10,units = "in",dpi = 100)
        # })

        if (length(month_threshold) > 1){
          print(15)
          tryCatch({
            print("Month (All Data)")

            month_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Shear-Profile-Plots/",array[x],"/ByMonth-Shear-Profile-Plots.png")
            ggsave(month_location1, plot = MonthplotsY[[1]] + i,
                   width = 20,height = 10,units = "in",dpi = 100)
            add_logo(month_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(month_location1)

            month_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Distribution plots/",array[x],"/ByMonth-Distribution-plots.png")
            ggsave(month_location2, plot = GridMonthplotsY[[1]] + i,
                   width = 20,height = 10,units = "in",dpi = 100)
            add_logo(month_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(month_location2)
          },error = function(e){
            cat("ERROR :",conditionMessage(e), "\n")
            month_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Shear-Profile-Plots/",array[x],"/ByMonth-Shear-Profile-Plots.png")
            ggsave(month_location1, plot = no_data_plot(),
                   width = 20,height = 10,units = "in",dpi = 100)
            month_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Month/ByMonth-Distribution plots/",array[x],"/ByMonth-Distribution-plots.png")
            ggsave(month_location2, plot = no_data_plot(),
                   width = 20,height = 10,units = "in",dpi = 100)
          })
        }

        if (length(direction_threshold) > 1){
          print(16)
          tryCatch({
            print("Direction (All Data)")

            direction_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Shear-Profile-Plots/",array[x],"/ByDirection-Profile-Plots.png")
            ggsave(direction_location1, plot = DirectionplotsY[[1]] + i,
                   width = 20,height = 10,units = "in",dpi = 100)
            add_logo(direction_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(direction_location1)
          },error = function(e){
            cat("ERROR :",conditionMessage(e), "\n")
            direction_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Shear-Profile-Plots/",array[x],"/ByDirection-Profile-Plots.png")
            ggsave(direction_location1, plot = no_data_plot(),
                   width = 20,height = 10,units = "in",dpi = 100)
          })

          print(19)
          print("Grid Direction (All Data)")
          tryCatch({
            direction_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Distribution-Plots/",array[x],"/ByDirection-Distribution-plots.png")
            ggsave(direction_location2, plot = GridDirectionplotsY[[1]] + i,
                   width = 20,height = 10,units = "in",dpi = 100)
            add_logo(direction_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(direction_location2)
          },error = function(e){
            cat("ERROR :",conditionMessage(e), "\n")
            direction_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Direction/ByDirection-Distribution-Plots/",array[x],"/ByDirection-Distribution-plots.png")
            ggsave(direction_location2, plot = no_data_plot(),
                   width = 20,height = 10,units = "in",dpi = 100)
          })
        }
        if (length(hour_threshold) > 1){
          print(17)
          tryCatch({
            print("Hour (All Data)")

            hour_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Shear-Profile-Plots/",array[x],"/ByHour-Shear-Profile-Plots.png")
            ggsave(hour_location1, plot = HourplotsY[[1]] + i,
                   width = 20,height = 10,units = "in",dpi = 100)
            add_logo(hour_location1, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(hour_location1)
          },error = function(e){
            cat("ERROR :",conditionMessage(e), "\n")
            hour_location1 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Shear-Profile-Plots/",array[x],"/ByHour-Shear-Profile-Plots.png")
            ggsave(hour_location1, plot = no_data_plot(),
                   width = 20,height = 10,units = "in",dpi = 100)
          })

          print(18)
          tryCatch({
            print("Grid Hour (All Data)")

            hour_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Distribution-plots/",array[x],"/ByHour-Distribution-Plots.png")
            ggsave(hour_location2, plot = GridHourplotsY[[1]] + i,
                   width = 30,height = 20,units = "in",dpi = 200)
            add_logo(hour_location2, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(hour_location2)
          },error = function(e){
            cat("ERROR :",conditionMessage(e), "\n")
            hour_location2 <- paste0(session$token,"/Shear Analysis/01 Plots/Hour/ByHour-Distribution-plots/",array[x],"/ByHour-Distribution-Plots.png")
            ggsave(hour_location2, plot = no_data_plot(),
                   width = 30,height = 20,units = "in",dpi = 200)
          })
        }
        tryCatch({
          for (height in req(new_heights())){
            new_heights() -> target_heights
            # for(j in 1:length(target_heights)){
            wind_comparison_location <- paste0(session$token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",array[x],"/",systems_name,"-TargetHeightWindSpeed-Plot-",height,".png")
            wind_comparison_plot_report(height)+
              theme(panel.background = element_rect(fill = "white",
                                                    color = "white",
                                                    size = 1),
                    plot.background = element_rect(fill = "white",
                                                   color = "white",
                                                   size = 1),
                    panel.grid.major = element_line(color = "#F1F1F1", size = 0.3),
                    panel.grid.minor = element_line(color = "#F1F1F1", size = 0.05),
                    plot.title = element_text(face = "bold", size = 33),
                    plot.subtitle = element_text(face = "bold", size = 20),
                    axis.title = element_text(face = "bold", size = 25),
                    axis.text = element_text(face = "bold", size = 20),
                    legend.text = element_text(face = "bold", size = 20),
                    legend.title = element_text(face = "bold", size = 25),
                    legend.position = "bottom" ,  legend.key.size = unit(1, "cm"),
                    legend.key.width = unit(1, "cm"),
                    legend.key.height = unit(0.8, "cm"),
                    axis.ticks = element_blank()) ->wc_plot

            ggsave(wind_comparison_location,plot = wc_plot,
                   width = 20,height = 10,units = "in",dpi = 100)
            add_logo(wind_comparison_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(wind_comparison_location)


          }
        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          wind_comparison_location <- paste0(session$token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",array[x],"/",systems_name,"-TargetHeightWindSpeed-Plot-",height,".png")
          ggsave(wind_comparison_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })
      }
      is_download$yes <- FALSE
      if(!is.null(input$select_height)){
        print(11)
        tryCatch({

          create_wind_comp_plot<-list()
          new_heights() -> target_heights

          for(x in (1:length(target_heights))){
            get_extrapolation_data_rec()  %>%
              filter(`Height [M]` == target_heights[x]) %>%
              rename("Height[m]" = `Height [M]`,
                     "MoMM" = `MoMM [m/s]`) -> allheights_means1

            allheights_means1 %>%
              create_wind_comparision_graph(target_heights[x], client_mast_name_rec() ,paste0("Wind Comparison Plot at ",target_heights[x],"m")) ->create_wind_comp_plot[[x]]
            wind_comparison_location <- paste0("windcompcomb",x,".png")
            ggsave(wind_comparison_location,plot = create_wind_comp_plot[[x]] ,
                   width = 20,height = 10,units = "in",dpi = 100)
            add_logo(wind_comparison_location, logo_path = "www/wp_logo1.png", logo_position = "top right", logo_scale = 22) %>%
              image_write(wind_comparison_location)
          }


        },error = function(e){
          cat("ERROR :",conditionMessage(e), "\n")
          wind_comparison_location <- paste0(session$token,"/Shear Analysis/01 Plots/Extrapolation-Outputs/",systems_name,"-TargetHeightWindSpeed-Plot-",height,".png")
          ggsave(wind_comparison_location, plot = no_data_plot(),
                 width = 20,height = 10,units = "in",dpi = 100)
        })


      }

    }
    {
      #report thingy ====
      logged_user <- reactive({
        con <- dbConnect(
          drv=RMariaDB::MariaDB(),
          dbname = Sys.getenv("WS_DBNAME2"),
          host = Sys.getenv("WS_DBHOST2"),
          username = Sys.getenv("WS_DBUSERNAME2"),
          password = Sys.getenv("WS_DBPASSWORD2"))

        con %>%
          dbReadTable("users") -> users


        con %>%
          dbDisconnect()

        users %>%
          mutate(l1 = email %>% str_detect("sirpi.io|wind-pioneers.com|sirpi.in")) %>%
          filter(l1 == TRUE) %>%
          mutate(first = email %>% str_remove("@sirpi.io|@wind-pioneers.com|[:digit:]|sirpi.in")) %>%
          mutate(first = first %>% camel()) %>%
          mutate(last_name = replace_na(last_name, "")) %>%
          mutate(first_name = ifelse(first_name %>% is.na(),first,first_name)) %>%
          filter(email == session$userData$auth0_info$name) %>%
            # filter(email == "abhijith@sirpi.io") %>%
          mutate(last_name = ifelse(last_name %>% is.na(),"",last_name)) %>%
          mutate(name = paste(first_name,last_name)) %>%
          pull(name) -> logged_user


      })

      print("wind_comb_info")
      wind_comb_info <- reactive ({
        CheckboxGroupInput.windsensor() -> data1
        data1 %>%
          str_replace_all("_", " WS") %>%
          unlist() %>%
          enframe() %>%
          mutate(row = row_number()) %>%
          mutate(clean_name = paste0("Combination ", row, ": WS" , value)) %>%
          pull(clean_name) -> data2

      })

      req(input$combination_select) -> comb_selected
      wind_comb_info() -> wind_comb_info1
      length(wind_comb_info1) -> len_wind_com
      CheckboxGroupInput.windsensor() -> data_ws_comb
      tibble(comb_data = data_ws_comb,
             comb_num = c(1:length(data_ws_comb)) ) %>% filter(comb_data == comb_selected) %>% pull(comb_num) -> current_ws_combination

      print("client_info")
      client_info <- reactive({
        latlong_data() -> latlong_info
        latlong_info %>%
          mutate(y = y %>% as.character())-> latlong_data1
        latlong_data1$y[1] -> lat
        latlong_data1$y[2] -> lon
        tryCatch(
          {
            con <- dbConnect(drv = RMariaDB::MariaDB(),
                             dbname = Sys.getenv('WS_DBNAME2'),
                             host = Sys.getenv('WS_DBHOST2'),
                             username = Sys.getenv('WS_DBUSERNAME2'),
                             password = Sys.getenv('WS_DBPASSWORD2')
            )

            dbSendQuery(con, 'set character set "utf8"') -> d2

            query <- "SELECT * FROM mast_sheet"
            res <- dbSendQuery(con, query)
            dbFetch(res) -> mast_sheet
            dbClearResult(res)
            dbDisconnect(con)
            mast_sheet
            mast_sheet %>%
              mutate(latitude = latitude %>% parse_number() %>% as.character()) %>%
              mutate(longitude = longitude %>% parse_number()  %>% as.character()) -> dat1

            dat1 %>%
              filter(latitude == lat & longitude == lon ) -> a1
            if (a1 %>% nrow() == 0){
              tibble(x = c("Entity:","Address:","Contact:"),
                     y = c(" "," "," ")) -> cust_table
            }
            else
            {
              tibble(x = c("Entity:","Address:","Contact:"),
                     y = c(a1$client,a1$address,a1$contact)) -> cust_table
            }

          }, error= function(e) {
            cat("ERROR :",conditionMessage(e), "\n")
            tibble(x = c("Entity:","Address:","Contact:"),
                   y = c(" "," "," ")) -> cust_table
          }
        )
      })

      print("report_basic_info_dt")
      report_basic_info_dt <- reactive({
        CheckboxGroupInput.windsensor() -> data1
        data_from_cron()$winddata_mean0->data2
        extract_numbers <- function(col_name) {
          # Extract numbers including decimal points
          numbers <- gsub("[^0-9.]", "", col_name)
          # Convert to numeric and handle cases with multiple decimal points
          as.numeric(numbers)
        }
        # Get column names and extract numbers
        col_names <- colnames(data2)
        extract_numbers(col_names) %>% unique()->numbers
        cleaned_numbers <- sort(numbers[!is.na(numbers)])

        # Convert to a single variable with comma separation
        numbers <- paste(cleaned_numbers, collapse = ', ')
        tryCatch({
          data1[1] -> data_system_height
          req(windsensor_input()) %>%
            parse_number() %>%
            sort() %>%
            glue_collapse(sep = "_") -> sensors
          #### added this master_tab_new for the mismatch in Momm values in report and vista because of const_momm
          info <- input$allmethod_rows_selected
          req(optimal_heights_rec()) %>%
            rename(`Height [M]` = input_heights,
                   "Primary Height for Extrapolation [m]" = nearest_sensor_heights) %>%
            dplyr::select(c("Height [M]", "Primary Height for Extrapolation [m]")) -> heights_extrapolation

          get_extrapolation_data_rec() %>%
            dplyr::select(c("Law","Method", "Combination")) %>%
            unique() %>%
            slice(info) %>%
            mutate(var = paste0(Law,"-",Method, "-", Combination)) %>% pull(var) -> methods_selected

          get_extrapolation_data_rec() %>%
            mutate(var = paste0(Law,"-",Method, "-", Combination)) %>%
            filter(var %in% methods_selected) %>%
            group_by(`Height [M]`) %>%
            summarise(`Windspeed [m/s]` = `MoMM [m/s]` %>%
                        mean(na.rm = T)) %>%
            left_join(heights_extrapolation) %>%
            rename("Height [m]" = `Height [M]`) %>%
            mutate(`Windspeed [m/s]` =  format(round(`Windspeed [m/s]`, 3), nsmall = 3)) %>%
            pull(`Windspeed [m/s]`)->const
          #### The following lines of coded commented because of new MOmm
          # const_momm() %>%
          #   filter(Law == "power") %>%  pull(`MoMM [m/s]`) %>% round(3) %>% format(nsmall = 3) -> constant_momm1
          length(const_momm())/ 2 -> col_count

          req(optimal_heights_rec()) %>%  pull(nearest_sensor_heights) -> heights_extrapolation_report
          tibble(
            "Measurement System" = shear_report_data()$mastname,
            "System Heights [m]" =  numbers,
            "Target Heights [m]" = new_heights(),
            "MoMM at Target Heights [m/s]" = const
          ) -> basictable
        },error = function(e){
          print("report_basic_info_dt failed")
          cat("ERROR :",conditionMessage(e), "\n")
          no_data_plot()
        })
      })

      print("shear_analysis_data")
      shear_analysis_data <- reactive({
        data_from_cron()$winddata_mean0$date_time -> dates

        min(dates) -> t1
        max(dates) -> t2
        t = t2 - t1

        # t = paste0((as.numeric(t)/365) %>% round(2), " year(s)")
        if (t>365){
          t = paste0((as.numeric(t)/365) %>% round(2), " year(s)")
        } else if (t>30){
          t = paste0((as.numeric(t)/30) %>% round(2), " month(s)")
        } else {
          t = paste0(as.numeric(t) %>% round(2), " day(s)")
        }

        length(data_from_cron()$winddata_mean0$date_time) -> len

        new_heights() -> ht1
        ht1 =paste0(ht1,collapse = ",")

        windsensor_input() %>%
          parse_number() %>%
          sort() %>%
          glue_collapse(sep = "_") -> sensors
        wind_comb_info () -> wind_comb_info1
        length(wind_comb_info1) -> len_wind_com

        shear_report_data()$advanced$threshold -> a1

        shear_report_data()$advanced$alpha -> a2
        a2 = paste0(a2,collapse = " to ")

        shear_report_data()$advanced$z0 -> a3
        a3 = paste0(a3,collapse = " - ")

        data_readed <- data_from_cron()$winddata_mean0

        min(date(data_readed$date_time)) -> dmin
        format(as.Date(dmin),"%d %b %Y") -> dmin1
        max(date(data_readed$date_time)) -> dmax
        format(as.Date(dmax),"%d %b %Y") -> dmax2

        CheckboxGroupInput.windsensor() %>%
          unlist() %>%
          enframe() %>%
          mutate(row = row_number()) %>%
          mutate(clean_name = paste0("Combination ", row, ": ", value)) %>%
          pull(clean_name) -> tot_comb

        tibble(
          Parameter = c("Data Period" ,"Data Start Date","Data End Date","Total Number of Time Stamps",
                        "Target height(s)"," Number of Sensor Combinations ",
                        "Sensor Combination (s) used", "Primary Combination",
                        "Alpha Range Considered", "Zo Range Considered"),
          `Settings Used`= c(t,dmin1,dmax2,len,ht1,len_wind_com,paste(tot_comb, collapse = ", "), sensors,a2,a3))-> table_rmd
      })

      print("report_by_height_combination")
      report_by_height_combination <- reactive({
        tryCatch({
          windsensor_input() %>%
            parse_number() %>%
            sort() %>%
            glue_collapse(sep = "_") -> sensors

          constant_master() %>%
            dplyr::select(c("constant_alpha_pl","constant_z0_ll")) %>%
            mutate(constant_alpha_pl = constant_alpha_pl %>% round(4)%>% format(nsmall = 3)) %>%
            mutate(constant_z0_ll= constant_z0_ll ) %>%
            rename("Power Law Shear Alpha" = constant_alpha_pl ,
                   "z0" = constant_z0_ll) -> constant_dt
          c(sensors,constant_dt) -> all_new
          as.data.frame(all_new) -> new_heigth_dt
          c("Sensor Height Combinations","Power Law Shear Alpha","z0 [m]") -> colnames_to_be
          colnames(new_heigth_dt) <- colnames_to_be
          new_heigth_dt
        },error=function(e) {
          print("report_by_height_combination Failed")
          cat("ERROR :",conditionMessage(e), "\n")
        })
      })

      print("report_by_constant")
      report_by_constant <- reactive({
        tryCatch({
          constant_master() %>%
            dplyr::select(c("constant_alpha_pl","constant_z0_ll")) %>%
            mutate(constant_alpha_pl = constant_alpha_pl %>% round(4)%>% format(nsmall = 3)) %>%
            mutate(constant_z0_ll= constant_z0_ll %>%  round(4)%>% format(nsmall = 4)) %>%
            rename("Power Law Shear Alpha" = constant_alpha_pl ,
                   "z0 [m]" = constant_z0_ll) -> constant_dt
        },error=function(e) {
          print("report_by_constant Failed")
          cat("ERROR :",conditionMessage(e), "\n")
        })
      })

      print("report_by_hour")
      report_by_hour <- reactive({
        tryCatch({
          byhour_master() %>%
            dplyr::select(c("hour","byhour_alpha_pl_capped","byhour_z0_ll_capped")) %>%
            dplyr::mutate(byhour_alpha_pl_capped = byhour_alpha_pl_capped %>% round(4)%>% format(nsmall = 3)) %>%
            dplyr::mutate(byhour_z0_ll_capped = byhour_z0_ll_capped %>%  round(4) %>% format(nsmall = 3)) %>%
            rename("Hour" = hour,
                   "Power Law Shear Alpha" = byhour_alpha_pl_capped,
                   "z0 [m]" = byhour_z0_ll_capped) -> byhour

        },error=function(e) {
          print("report_by_hour Failed")
          cat("ERROR :",conditionMessage(e), "\n")
        })
      })

      print("report_by_month")
      report_by_month <- reactive({
        tryCatch({
          bymonth_master() %>%
            dplyr::select(c("month","bymonth_alpha_pl_capped","bymonth_z0_ll_capped")) %>%
            mutate(bymonth_alpha_pl_capped = bymonth_alpha_pl_capped %>% round(4)%>% format(nsmall = 3)) %>%
            mutate(bymonth_z0_ll_capped= bymonth_z0_ll_capped %>%  round(4)%>% format(nsmall = 4)) %>%
            rename("Month" = month,
                   "Power Law Shear Alpha" = bymonth_alpha_pl_capped,
                   "z0 [m]" = bymonth_z0_ll_capped) -> bymonth
        },error=function(e) {
          print("report_by_month Failed")
          cat("ERROR :",conditionMessage(e), "\n")
        })
      })

      print("report_th_ws")
      report_th_ws <- reactive({
        tryCatch({
          CheckboxGroupInput.windsensor() -> data1
          data1[1] -> data_system_height
          req(windsensor_input()) %>%
            parse_number() %>%
            sort() %>%
            glue_collapse(sep = "_") -> sensors

          const_momm() %>%
            filter(Law == "power") %>%  pull(`MoMM [m/s]`) %>% round(3) %>% format(nsmall = 3) -> constant_momm1
          length(const_momm())/ 2 -> col_count

          req(optimal_heights_rec()) %>%  pull(nearest_sensor_heights) -> heights_extrapolation_report
          length(const_momm())/ 2 -> col_count
          tibble(
            "Target Heights [m]" = new_heights(),
            "Target Height for Extrapolation" = heights_extrapolation_report,
            "Timestamp [m/s]" = timestamp_momm_table() %>% round(3)%>% format(nsmall = 3),
            "Constant [m/s]" = const_momm() %>% filter(Law == "power") %>%  pull(`MoMM [m/s]`) %>% round(3)%>% format(nsmall = 3),
            "Month [m/s]" =  bymonth_momm() %>% filter(Law == "power") %>%  pull(`MoMM [m/s]`) %>% round(3)%>% format(nsmall = 3),
            "Hour [m/s]" =  byhour_momm() %>% filter(Law == "power") %>%  pull(`MoMM [m/s]`) %>% round(3)%>% format(nsmall = 3),
            "Month Hour [m/s]" = monthhour_momm_table()%>% round(3)%>% format(nsmall = 3),
            "Direction [m/s]" = bydirection_momm()%>% filter(Law == "power") %>%  pull(`MoMM [m/s]`) %>% round(3)%>% format(nsmall = 3)
          ) -> table1
        },error=function(e) {
          print("report_th_ws  Failed")
          cat("ERROR :",conditionMessage(e), "\n")
        })
      })

      print("report_estimated_tar_ht")
      report_estimated_tar_ht <- reactive({

        report_th_ws() %>%
          dplyr::select(c(`Target Heights [m]`,`Timestamp [m/s]`,`Month [m/s]`,`Hour [m/s]`,`Month Hour [m/s]`)) -> estimated_ht
      })

      sum_selected_report <- reactive({
        print("Selected Summary for report")
        tryCatch({
          input$allmethod_rows_selected -> checkbox_data
          checkbox_data[-1] -> checkbox_data
          checkbox_data %>% sort() -> checkbox_data
          get_extrapolation_data_rec() %>%
            dplyr::select(c("Law","Method", "Combination")) %>%
            unique() %>%
            slice(checkbox_data) %>%
            mutate(var = paste0(Law,"-",Method,"-",Combination)) %>% pull(var) -> methods_selected

          get_extrapolation_data_rec() %>%
            mutate(var = paste0(Law,"-",Method,"-",Combination)) %>%
            filter(var %in% methods_selected) %>%
            dplyr::select("Law","Method",`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`) %>% # -> a1
            arrange(`Height [M]`) -> a1
        },error=function(e) {
          print("Selected Summary report data Failed")
          cat("ERROR :",conditionMessage(e), "\n")


        })
      })
      sum_report <- reactive({
        print("Selected Sum for report")
        tryCatch({
          get_extrapolation_data_rec() %>%
            dplyr::select("Law","Method", "Combination", `Height [M]`,`MoMM [m/s]`) %>% # -> a1
            arrange(`Height [M]`) -> a2
        },error=function(e) {
          print("Selected Sum report data Failed")
          cat("ERROR :",conditionMessage(e), "\n")


        })


      })

      location_Report<-reactive({
        # Now you can call the function to get a database connection object:
        conn <- windvista_con()

        browse_table_rec() %>%
          pull(prsID) -> search_term

        query <- paste("SELECT location
      FROM windvista_project
      JOIN analysis ON windvista_project.projectID = analysis.projectID
      WHERE analysis.anlysID = (
        SELECT anlysID
        FROM processed_systems_unreg
        WHERE prsID  = '", search_term, "'
      )")

        result <- dbGetQuery(conn, query)
        location_value <- as.character(result[1])
      })

      print("tables_info_master_list")
      tables_info_master_list <- list(
        "basic_info" = report_basic_info_dt(),
        "shear_data_analy" = shear_analysis_data(),
        "logged_user" = logged_user(),
        "wind_com_info" = wind_comb_info(),
        "client_information" = client_info(),
        "sum_selected_report" = sum_selected_report(),
        "sum_report"=sum_report()
      )


      #paste0(session$token,"/Plots_Tables/",uplaodfilename,".docx")
      withProgress(message = "Generating Report. Please wait...", {
        
        username_rec()->receiver_email
        get_prsid()->get_prsid
        
        if(input$drop_na_check == T){
          na_type <- "without"
        }else{
          na_type <- "with"
        }
        
        dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
        
        file_path <- file.path(dir_path, "get_extrapolation_data_ui.parquet")
        get_extrapolation_data_ui <- read_parquet(file_path)
        
        get_extrapolation_data_ui -> master_tab_new
        input$allmethod_rows_selected -> checkbox_data
        # tempReport <- file.path(tempdir(),"shear_report.Rmd")
        data_readed <- data_from_cron_winddata_mean0
        #file.copy("shear_report.Rmd", tempReport, overwrite = TRUE)
        rmarkdown::render("shear_report.Rmd", output_format = "word_document", output_file = paste0("WP-",systems_name,"-Shear-R_",toupper(format(Sys.Date(), "%d%b%y")),".docx"),
                          output_dir = paste0(session$token,"/Shear Analysis/02 Report/"),
                          params = list("data" = shear_report_data(),
                                        "date_min" = min(date(data_readed$date_time)),
                                        "date_max" = max(date(data_readed$date_time)),
                                        "len_data" = nrow(data_readed),
                                        "mast" = req(system_text_url()$file),
                                        "clientname" = client_mast_name_rec(),
                                        # "logged_user" = logged_user(),
                                        "session_token" = session$token,
                                        "systems_name" = systems_name,
                                        "select_height" = input$select_height,
                                        "len_wind_com" = len_wind_com,
                                        "tables_info" = tables_info_master_list,
                                        "master_tab_new" = master_tab_new,
                                        "new_heights" = new_heights(),
                                        "checkbox_data" = checkbox_data,
                                        "current_ws_combination" = current_ws_combination,
                                        "location_report"=location_Report(),
                                        "system_type_1"= browse_table_rec() %>% pull(type),
                                        "comb_selected_path" = req(input$combination_select)
                          ),
                          envir = new.env(parent = globalenv()),clean=T,encoding="utf-8"
        )

      })

    }
    {
      paste0(session$token,"/Shear Analysis/03 Tables") -> zip_path
      print("GEN_REPORT2")
      list.files(path = paste0(session$token),recursive = T,pattern = ".(png|docx|xlsx|csv)") %>% as_tibble() %>%
        mutate(Directory = dirname(value),
               "01 Plots/03 Tables/02 Report" = basename(value)) %>% select(-value) %>%
        separate(sep = "/", col = Directory,
                 into = c("Main Directory","Parent Directory","Child  Directory 1","Child  Directory 2")) -> df
      df[is.na(df)] <- ""

      df %>%
        filter(`Parent Directory` == "01 Plots") %>%
        rename(`Plot Name` = "01 Plots/03 Tables/02 Report") -> df_plots

      df %>%
        filter(`Parent Directory` == "03 Tables") %>%
        rename(`Table Name` = "01 Plots/03 Tables/02 Report") -> df_tables

      df %>%
        filter(`Parent Directory` == "02 Report") %>%
        rename(`Report Name` ="01 Plots/03 Tables/02 Report") -> df_report

      wb <- createWorkbook("Summarized Workbook")
      addWorksheet(wb,'File Structure')
      table_name_style <- createStyle(
        fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
        textDecoration = "bold", wrapText = T
      )
      table_header_style <- createStyle(
        textDecoration = "bold", fontSize = 14, fontColour = "#FFFFFF",
        halign = "center", wrapText = T, fgFill = "#3c1759"
      )

      table_data_style <- createStyle(
        fontSize = 12, fontColour = "black",
        halign = "center", wrapText = T,valign = "center"
      )

      curr_row <- 4
      curr_col <- 2

      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), curr_row)

      writeData(wb, "File Structure", 'Index', startCol = curr_col,
                startRow = curr_row)


      wb <- createWorkbook("Summarized Workbook")
      addWorksheet(wb,'File Structure')
      table_name_style <- createStyle(
        fontSize = 18, halign = "center", fgFill = "#000000", fontColour = "#FFFFFF",
        textDecoration = "bold", wrapText = T
      )
      table_header_style <- createStyle(
        textDecoration = "bold", fontSize = 14, fontColour = "#FFFFFF",
        halign = "center", wrapText = T, fgFill = "#3c1759"
      )

      table_data_style <- createStyle(
        fontSize = 12, fontColour = "black",
        halign = "center", wrapText = T,valign = "center"
      )

      curr_row <- 4
      curr_col <- 2

      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), curr_row)

      writeData(wb, "File Structure", 'Index', startCol = curr_col,
                startRow = curr_row)

      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), (curr_row + 1):(curr_row + 2))
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-3), curr_row + 3)
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), (curr_row + 4):(curr_row + 5))
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), (curr_row + nrow(df_report) + 7):(curr_row + nrow(df_report) + 8))
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-3), (curr_row + nrow(df_report) + 9))
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), (curr_row + nrow(df_report) + 10):(curr_row + nrow(df_report) + 11))
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), (curr_row + nrow(df_report) + nrow(df_tables) + 13):(curr_row + nrow(df_report) + nrow(df_tables) + 14))
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-3), curr_row + nrow(df_report) + nrow(df_tables) + 15)
      mergeCells(wb, "File Structure", curr_col:(curr_col+ncol(df)-1), (curr_row + nrow(df_report) + nrow(df_tables) + 16):(curr_row + nrow(df_report) + nrow(df_tables) + 17))

      writeData(wb, "File Structure", 'Report', startCol = curr_col,
                startRow = curr_row + 3)
      writeData(wb, "File Structure", 'Table(s)', startCol = curr_col,
                startRow = curr_row + nrow(df_report) + 9)
      writeData(wb, "File Structure", 'Plot(s)', startCol = curr_col,
                startRow = curr_row + nrow(df_report) + nrow(df_tables) + 15)

      writeData(wb, "File Structure", df_report, startCol = curr_col,
                startRow = curr_row + 6)
      writeData(wb, "File Structure", df_tables, startCol = curr_col,
                startRow = curr_row + nrow(df_report) + 12)
      writeData(wb, "File Structure", df_plots, startCol = curr_col,
                startRow = curr_row + nrow(df_report) + nrow(df_tables) + 18)


      curr_col <- curr_col + ncol(df_report) + 1
      addStyle(wb,"File Structure",table_name_style,curr_row,2:(curr_col-2), gridExpand = T)
      addStyle(wb,"File Structure",table_name_style,(curr_row + 3),2:(curr_col-4), gridExpand = T)
      addStyle(wb,"File Structure",table_name_style,(curr_row + nrow(df_report) + 9),2:(curr_col-4), gridExpand = T)
      addStyle(wb,"File Structure",table_name_style,(curr_row + nrow(df_report) + nrow(df_tables) + 15),2:(curr_col-4), gridExpand = T)
      addStyle(wb,"File Structure",table_header_style,(curr_row + 6),2:(curr_col-2), gridExpand = T)
      addStyle(wb,"File Structure",table_data_style,(curr_row + 7),2:(curr_col-2), gridExpand = T)
      addStyle(wb,"File Structure",table_header_style,(curr_row + nrow(df_report) + 12),2:(curr_col-2), gridExpand = T)
      addStyle(wb,"File Structure",table_data_style,((curr_row + nrow(df_report) + 13):((curr_row + nrow(df_report) + 14)+nrow(df_tables))),2:(curr_col-2), gridExpand = T)
      addStyle(wb,"File Structure",table_header_style,(curr_row + nrow(df_report) + nrow(df_tables) + 18),2:(curr_col-2), gridExpand = T)
      addStyle(wb,"File Structure",table_data_style,((curr_row + nrow(df_report) + nrow(df_tables) + 19):((curr_row + nrow(df_report) + nrow(df_tables) + 19)+nrow(df_plots))),2:(curr_col-2), gridExpand = T)

      setColWidths(wb,1, cols = (curr_col - 6), widths = 20)
      setColWidths(wb,1, cols = (curr_col - 5), widths = 23)
      setColWidths(wb,1, cols = (curr_col - 4), widths = 23)
      setColWidths(wb,1, cols = (curr_col - 3), widths = 30)
      setColWidths(wb,1, cols = (curr_col - 2), widths = 30)

      saveWorkbook(wb, file = paste0(zip_path,"/",paste0(systems_name,'-Shear-Index.xlsx')),
                   overwrite = TRUE)
    }
  })
  tables = vector(mode = "list",5)
  # download plots reactives =====
  # observeEvent(input$but1,{
  #   withProgress(message = "Generating Plots. Please wait...", {
  #   report_plots_table_download()
  #   print("DONEEEEEE")
  #   })
  # })

  report_download <- reactive({
    {

      #report reactives ====

      client_mast_name_rec() %>%
        str_replace_all(" - ","_") %>%
        str_replace_all("-","_") %>%
        str_replace_all(" ","_") %>%
        str_split("_") %>% unlist() -> systems_name
      loc <- systems_name %>% str_detect("Exported") %>% which()
      if(is_empty(loc)){
        systems_name %>% glue_collapse(sep = " ") -> systems_name
      } else {
        systems_name[1:loc-1] %>% glue_collapse(sep = " ") -> systems_name
      }

      logged_user <- reactive({
        con <- dbConnect(
          drv=RMariaDB::MariaDB(),
          dbname = Sys.getenv("WS_DBNAME2"),
          host = Sys.getenv("WS_DBHOST2"),
          username = Sys.getenv("WS_DBUSERNAME2"),
          password = Sys.getenv("WS_DBPASSWORD2"))

        con %>%
          dbReadTable("users") -> users


        con %>%
          dbDisconnect()

        users %>%
          mutate(l1 = email %>% str_detect("sirpi.io|wind-pioneers.com|sirpi.in")) %>%
          filter(l1 == TRUE) %>%
          mutate(first = email %>% str_remove("@sirpi.io|@wind-pioneers.com|[:digit:]|sirpi.in")) %>%
          mutate(first = first %>% camel()) %>%
          mutate(last_name = replace_na(last_name, "")) %>%
          mutate(first_name = ifelse(first_name %>% is.na(),first,first_name)) %>%
          filter(email == session$userData$auth0_info$name) %>%
            # filter(email == "abhijith@sirpi.io") %>%
          mutate(last_name = ifelse(last_name %>% is.na(),"",last_name)) %>%
          mutate(name = paste(first_name,last_name)) %>%
          pull(name) -> logged_user


      })

      print("wind_comb_info")
      wind_comb_info <- reactive ({
        CheckboxGroupInput.windsensor() -> data1
        data1 %>%
          str_replace_all("_", " WS") %>%
          unlist() %>%
          enframe() %>%
          mutate(row = row_number()) %>%
          mutate(clean_name = paste0("Combination ", row, ": WS" , value)) %>%
          pull(clean_name) -> data2

      })
  #
      req(input$combination_select) -> comb_selected
      wind_comb_info() -> wind_comb_info1
      length(wind_comb_info1) -> len_wind_com
      CheckboxGroupInput.windsensor() -> data_ws_comb
      tibble(comb_data = data_ws_comb,
             comb_num = c(1:length(data_ws_comb)) ) %>% filter(comb_data == comb_selected) %>% pull(comb_num) -> current_ws_combination

      print("client_info")
      client_info <- reactive({
        latlong_data() -> latlong_info
        latlong_info %>%
          mutate(y = y %>% as.character())-> latlong_data1
        latlong_data1$y[1] -> lat
        latlong_data1$y[2] -> lon
        tryCatch(
          {
            con <- dbConnect(drv = RMariaDB::MariaDB(),
                             dbname = Sys.getenv('WS_DBNAME2'),
                             host = Sys.getenv('WS_DBHOST2'),
                             username = Sys.getenv('WS_DBUSERNAME2'),
                             password = Sys.getenv('WS_DBPASSWORD2')
            )

            dbSendQuery(con, 'set character set "utf8"') -> d2

            query <- "SELECT * FROM mast_sheet"
            res <- dbSendQuery(con, query)
            dbFetch(res) -> mast_sheet
            dbClearResult(res)
            dbDisconnect(con)
            mast_sheet
            mast_sheet %>%
              mutate(latitude = latitude %>% parse_number() %>% as.character()) %>%
              mutate(longitude = longitude %>% parse_number()  %>% as.character()) -> dat1

            dat1 %>%
              filter(latitude == lat & longitude == lon ) -> a1
            if (a1 %>% nrow() == 0){
              tibble(x = c("Entity:","Address:","Contact:"),
                     y = c(" "," "," ")) -> cust_table
            }
            else
            {
              tibble(x = c("Entity:","Address:","Contact:"),
                     y = c(a1$client,a1$address,a1$contact)) -> cust_table
            }

          }, error= function(e) {
            cat("ERROR :",conditionMessage(e), "\n")
            tibble(x = c("Entity:","Address:","Contact:"),
                   y = c(" "," "," ")) -> cust_table
          }
        )
      })

      sum_selected_report <- reactive({
        print("Selected Summary for report")
        tryCatch({
          input$allmethod_rows_selected -> checkbox_data
          checkbox_data[-1] -> checkbox_data
          checkbox_data %>% sort() -> checkbox_data
          get_extrapolation_data_rec() %>%
            dplyr::select(c("Law","Method", "Combination")) %>%
            unique() %>%
            slice(checkbox_data) %>%
            mutate(var = paste0(Law,"-",Method,"-",Combination)) %>% pull(var) -> methods_selected

          get_extrapolation_data_rec() %>%
            mutate(var = paste0(Law,"-",Method,"-",Combination)) %>%
            filter(var %in% methods_selected) %>%
            dplyr::select("Law","Method",`Height [M]`,`Windspeed [m/s]`,`MoMM [m/s]`) %>% # -> a1
            arrange(`Height [M]`) -> a1
        },error=function(e) {
          print("Selected Summary report data Failed")
          cat("ERROR :",conditionMessage(e), "\n")


        })
      })
      sum_report <- reactive({
        print("Selected Sum for report")
        tryCatch({
          get_extrapolation_data_rec() %>%
            dplyr::select("Law","Method", "Combination", `Height [M]`,`MoMM [m/s]`) %>% # -> a1
            arrange(`Height [M]`) -> a2
        },error=function(e) {
          print("Selected Sum report data Failed")
          cat("ERROR :",conditionMessage(e), "\n")


        })


      })

      location_Report<-reactive({
        # Now you can call the function to get a database connection object:
        conn <- windvista_con()

        browse_table_rec() %>%
          pull(prsID) -> search_term

        query <- paste("SELECT location
      FROM windvista_project
      JOIN analysis ON windvista_project.projectID = analysis.projectID
      WHERE analysis.anlysID = (
        SELECT anlysID
        FROM processed_systems_unreg
        WHERE prsID  = '", search_term, "'
      )")

        result <- dbGetQuery(conn, query)
        location_value <- as.character(result[1])
      })

      report_basic_info_dt <- reactive({
        CheckboxGroupInput.windsensor() -> data1
        data_from_cron()$winddata_mean0->data2
        extract_numbers <- function(col_name) {

          # Filter columns that contain "ws"
          ws_cols <- col_names[grepl("^ws_", col_name, ignore.case = TRUE)]

          # Extract numbers including decimal points
          numbers <- gsub("[^0-9.]", "", ws_cols)
          # Convert to numeric and handle cases with multiple decimal points
          as.numeric(numbers)
        }
        # Get column names and extract numbers
        col_names <- colnames(data2)
        extract_numbers(col_names) %>% unique()->numbers
        cleaned_numbers <- sort(numbers[!is.na(numbers)])

        # Convert to a single variable with comma separation
        numbers <- paste(cleaned_numbers, collapse = ', ')
        tryCatch({
          data1[1] -> data_system_height
          req(windsensor_input()) %>%
            parse_number() %>%
            sort() %>%
            glue_collapse(sep = "_") -> sensors
          #### added this master_tab_new for the mismatch in Momm values in report and vista because of const_momm
          info <- input$allmethod_rows_selected
          req(optimal_heights_rec()) %>%
            rename(`Height [M]` = input_heights,
                   "Primary Height for Extrapolation [m]" = nearest_sensor_heights) %>%
            dplyr::select(c("Height [M]", "Primary Height for Extrapolation [m]")) -> heights_extrapolation

          get_extrapolation_data_rec() %>%
            dplyr::select(c("Law","Method", "Combination")) %>%
            unique() %>%
            slice(info) %>%
            mutate(var = paste0(Law,"-",Method, "-", Combination)) %>% pull(var) -> methods_selected

          get_extrapolation_data_rec() %>%
            mutate(var = paste0(Law,"-",Method, "-", Combination)) %>%
            filter(var %in% methods_selected) %>%
            group_by(`Height [M]`) %>%
            summarise(`Windspeed [m/s]` = `MoMM [m/s]` %>%
                        mean(na.rm = T)) %>%
            left_join(heights_extrapolation) %>%
            rename("Height [m]" = `Height [M]`) %>%
            mutate(`Windspeed [m/s]` =  format(round(`Windspeed [m/s]`, 3), nsmall = 3)) %>%
            pull(`Windspeed [m/s]`)->const
          #### The following lines of coded commented because of new MOmm
          # const_momm() %>%
          #   filter(Law == "power") %>%  pull(`MoMM [m/s]`) %>% round(3) %>% format(nsmall = 3) -> constant_momm1
          length(const_momm())/ 2 -> col_count

          req(optimal_heights_rec()) %>%  pull(nearest_sensor_heights) -> heights_extrapolation_report
          tibble(
            "Measurement System" = shear_report_data()$mastname,
            "System Heights [m]" =  numbers,
            "Target Heights [m]" = new_heights(),
            "MoMM at Target Heights [m/s]" = const
          ) -> basictable
        },error = function(e){
          print("report_basic_info_dt failed")
          cat("ERROR :",conditionMessage(e), "\n")
          no_data_plot()
        })
      })

      shear_analysis_data <- reactive({
        data_from_cron()$winddata_mean0$date_time -> dates

        min(dates) -> t1
        max(dates) -> t2
        t = t2 - t1

        # t = paste0((as.numeric(t)/365) %>% round(2), " year(s)")
        if (t>365){
          t = paste0((as.numeric(t)/365) %>% round(2), " year(s)")
        } else if (t>30){
          t = paste0((as.numeric(t)/30) %>% round(2), " month(s)")
        } else {
          t = paste0(as.numeric(t) %>% round(2), " day(s)")
        }

        length(data_from_cron()$winddata_mean0$date_time) -> len

        new_heights() -> ht1
        ht1 =paste0(ht1,collapse = ",")

        windsensor_input() %>%
          parse_number() %>%
          sort() %>%
          glue_collapse(sep = "_") -> sensors
        wind_comb_info () -> wind_comb_info1
        length(wind_comb_info1) -> len_wind_com

        shear_report_data()$advanced$threshold -> a1

        shear_report_data()$advanced$alpha -> a2
        a2 = paste0(a2,collapse = " to ")

        shear_report_data()$advanced$z0 -> a3
        a3 = paste0(a3,collapse = " - ")

        data_readed <- data_from_cron()$winddata_mean0

        min(date(data_readed$date_time)) -> dmin
        format(as.Date(dmin),"%d %b %Y") -> dmin1
        max(date(data_readed$date_time)) -> dmax
        format(as.Date(dmax),"%d %b %Y") -> dmax2

        CheckboxGroupInput.windsensor() %>%
          unlist() %>%
          enframe() %>%
          mutate(row = row_number()) %>%
          mutate(clean_name = paste0("Combination ", row, ": ", value)) %>%
          pull(clean_name) -> tot_comb

        tibble(
          Parameter = c("Data Period" ,"Data Start Date","Data End Date","Total Number of Time Stamps",
                        "Target height(s)"," Number of Sensor Combinations ",
                        "Sensor Combination (s) used", "Primary Combination",
                        "Alpha Range Considered", "Zo Range Considered"),
          `Settings Used`= c(t,dmin1,dmax2,len,ht1,len_wind_com,paste(tot_comb, collapse = ", "), sensors,a2,a3))-> table_rmd
      })

      print("tables_info_master_list")
      tables_info_master_list <- list(
        "basic_info" = report_basic_info_dt(),
        "shear_data_analy" = shear_analysis_data(),
        "logged_user" = logged_user(),
        "wind_com_info" = wind_comb_info(),
        "client_information" = client_info(),
        "sum_selected_report" = sum_selected_report(),
        "sum_report"=sum_report()
      )


      #paste0(session$token,"/Plots_Tables/",uplaodfilename,".docx")
      withProgress(message = "Generating Report. Please wait...", {
        get_extrapolation_data_rec() -> master_tab_new
        input$allmethod_rows_selected -> checkbox_data
        # tempReport <- file.path(tempdir(),"shear_report.Rmd")
        data_readed <- data_from_cron()$winddata_mean0
        list("data" = shear_report_data(),
             "date_min" = min(date(data_readed$date_time)),
             "date_max" = max(date(data_readed$date_time)),
             "len_data" = nrow(data_readed),
             "mast" = req(system_text_url()$file),
             "clientname" = client_mast_name_rec(),
             # "logged_user" = logged_user(),
             "session_token" = session$token,
             "systems_name" = systems_name,
             "select_height" = input$select_height,
             "len_wind_com" = len_wind_com,
             "tables_info" = tables_info_master_list,
             "master_tab_new" = master_tab_new,
             "new_heights" = new_heights(),
             "checkbox_data" = checkbox_data,
             "current_ws_combination" = current_ws_combination,
             "location_report"=location_Report(),
             "system_type_1"= browse_table_rec() %>% pull(type),
             "comb_selected_path" = req(input$combination_select)
        ) -> master_list
        #file.copy("shear_report.Rmd", tempReport, overwrite = TRUE)
        rmarkdown::render("shear_report.Rmd", output_format = "word_document", output_file = paste0("WP-",systems_name,"-Shear-R_",toupper(format(Sys.Date(), "%d%b%y")),".docx"),
                          output_dir = paste0(session$token,"/Shear Analysis/02 Report/"),
                          params = master_list,
                          envir = new.env(parent = globalenv()),clean=T,encoding="utf-8"
        )

      })

    }
  })
  #
  cron_status <- function(){
    windvista_con() -> con
    que <- glue::glue("SELECT * FROM shear_analysis WHERE system_id = '{get_prsid()}';")
    
    result <- con %>% dbGetQuery(que) %>%  collect()
    con %>%
      dbDisconnect()
    status <- result$shear_report_cron_status
    status
  }
  
  
    observe({

       browse_table_rec() -> system_data
      # username_rec() -> logged_user
      # system_data$user -> username
      # system_data$prsID -> process_id
      get_prsid()->get_prsid
      windvista_con() -> con
      con %>%
        tbl("shear_analysis") %>%
        filter(system_id==get_prsid) %>%
        collect()->windvista_dat
      result <- dbGetQuery(
        con,
        glue_sql("SELECT * FROM systems WHERE id = {get_prsid}", .con = con)
      )
      result %>% as.tibble()->con2
      windvista_dat$system_id->system_id 
      con2 %>%
        filter(id==system_id) %>%
        collect()->systempage
      systempage$analysis_id->analysis_id
      
      glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
      dbGetQuery(con, que)->result3
      
      result3$user_id->project_owner_id
      result3$organization_id->org_id
      ana <- glue::glue("select * from analysis where id = {analysis_id}")
      analysis_table <- dbGetQuery(con,ana)
      analysis_table %>%
        collect()->analysis_table
      analysis_table$user_id->analysis_owner_id
      analysis_table$project_id->project_id
      adv_obj_name <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id,"/shear/advance_settings.rds")

      
      object_exists(object = adv_obj_name,
                    bucket = Sys.getenv("AWS_S3_BUCKET"),
                    key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                    secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                    region = Sys.getenv("AWS_DEFAULT_REGION")) -> rds_present_s3

      windvista_dat$advance_settings->file_present
      con %>%
        dbDisconnect()
      
      if (!is.na(file_present)) {
        aws.s3::s3readRDS(object = adv_obj_name,
                          bucket = Sys.getenv("AWS_S3_BUCKET"),
                          key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                          secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                          region = Sys.getenv("AWS_DEFAULT_REGION")) -> advanced_setting_rds
      
        # updateSliderInput(session, inputId = "alpha",
        #                   value = c(advanced_setting_rds$alpha[1],advanced_setting_rds$alpha[2]))
        # 
        # updateSliderInput(session, inputId = "z0",
        #                   value = c(advanced_setting_rds$z0[1],advanced_setting_rds$z0[2]))

        updateCheckboxInput(session, "drop_na_check",
                            value = advanced_setting_rds$checkbox)

        updateSelectInput(session,inputId = "combination_select",
                          selected = advanced_setting_rds$wind_comb)

      }
      
      system_data %>%
        pull(target_height) %>%
        str_split(pattern = ",") %>%
        unlist() %>%
          parse_number() -> th

       # updateSelectInput(session, inputId = "select_height", selected = th)
      #  get_prsid()
      #  que <- glue::glue("SELECT * FROM wv_v2_dev.shear_analysis WHERE system_id = '{}';")
      # 
      # result2 <- windvista_con() %>% dbGetQuery(que) %>%  collect()

      # Polling action: check db
       
      print("first observe=======================")
      print(paste("Current Status:",cron_status()))
      if((cron_status()  %in% c("REQUEST_MADE", "CRON_TAKEN"))){
        polling(TRUE)
        shinyjs::disable("but2")
        updateActionButton(session, "but2", label = "Generating Plots & Tables")
        shinyalert::closeAlert()
      }
      if(cron_status() == "COMPLETED"){
        shinyjs::enable("but2")
        updateActionButton(session, "but2", label = "Update to Windvista")
        shinyjs::show("but1")
        shinyalert::closeAlert()
      }
      
      # if(username != logged_user){
      #   shinyjs::disable("but2")
      # }
      # 
  #     tryCatch({
  #       print("======= checking shear timestamp ==========")
  # 
  #       if(!is.null(result2$shear_updated_at)){
  #         date <- as.POSIXct(as.numeric(system_data$shear_timestamp), origin = "1970-01-01", tz = "UTC")
  #         comparison_date <- as.POSIXct("2025-04-11", tz = "UTC")
  #         # Check if it's after 11 April 2025
  #         result <- date > comparison_date
  # 
  #         if(result == FALSE){
  #           print("======= shear rds is not up to date ==========")
  #           shinyjs::disable("but2")
  #           output$shear_note <- renderUI({
  #             HTML("<p style='font-size: 15px; color: black; margin-top: 5px;'>
  #   <strong>Note:</strong> The above button is disabled because the Shear V2 computations are from before its release on <strong>11 April 2025</strong>.
  #   To proceed, please reupload the file or reach out to <em>Sirpi</em> to rerun it using the updated version.
  # </p>")
  #           })
  #         }else{
  #           print("======= shear rds is up to date ==========")
  #           output$shear_note <- renderUI({ NULL })
  #         }
  #       }else{
  #         shinyjs::disable("but2")
  #         output$shear_note <- renderUI({
  #           HTML("<p style='font-size: 15px; color: black; margin-top: 5px;'>
  #   <strong>Note:</strong> The above button is disabled because the Shear V2 computations are from before its release on <strong>11 April 2025</strong>.
  #   To proceed, please reupload the file or reach out to <em>Sirpi</em> to rerun it using the updated version.
  # </p>")
  #         })
  #       }
  #     }, error = function(e) {
  #       # Handle the error
  #       print(e)
  #       message(" Timesseries API has been failed")
  #     })
     
    })
  
  observe({
    req(polling())  # Polling runs only if TRUE
    timer()         # Dependency on the timer
    # Polling action: check db
    cron_status() -> cron_status_sup
    print("============= polling ==============")
    print(paste("Current Status:",cron_status_sup))

    if(!(cron_status_sup  %in% c("REQUEST_MADE", "CRON_TAKEN"))){
      polling(FALSE)
      shinyjs::enable("but2")
      if(cron_status_sup == "COMPLETED"){
        updateActionButton(session, "but2", label = "Update to Windvista")
        shinyjs::show("but1")
      }else{
        updateActionButton(session, "but2", label = "Update to Windvista")
        shinyjs::hide("but1")
      }
    }
  })

  
  
  observeEvent(input$but2, {
    # if (all(unlist(reactiveValuesToList(visited)))) {
    
    con <- windvista_con()
    get_prsid() -> get_prsid
    
    con %>%
      tbl("shear_analysis") %>%
      filter(system_id == get_prsid) %>%
      select(shear_report_cron_status) %>%
      collect() %>% 
      as.character() -> shear_report_cron_status
    dbDisconnect(con)    
    
    
    alert_text <- if (shear_report_cron_status == "COMPLETED") {
      "You are about to generate plots, tables, and reports with the selected data and update WindVista. Proceed if you’re okay with this.<br><br>
  <span style='color:red; font-weight:bold;'>Warning:</span> The previously generated results will be deleted. Please download them before proceeding."
    } else {
      "You are about to generate plots, tables, and reports with the selected data and update WindVista. Proceed if you’re okay with this."
    }
    
    
    shinyalert(
      title = "Update to Windvista",
      text = alert_text,
      html = TRUE,
      showCancelButton = TRUE,
      confirmButtonText = "Proceed",
      cancelButtonText = "Cancel",
      confirmButtonCol = "#8e49cc",
      callbackR = function(value) {
        if (value) {
          
          shinyjs::hide("but1")
          withProgress(message = "Updating to Windvista. Please wait...", {
            
            
            username_rec()->receiver_email
            get_prsid()->get_prsid
            system_id <- get_prsid
            windvista_con() -> con
            
            query <- glue::glue("
              SELECT extrapolation_tab
              FROM shear_analysis
              WHERE system_id = {system_id}
              ")
            
            result_extrapolation <- dbGetQuery(con, query)
            
            s3_path_db_extrapolation <- result_extrapolation$extrapolation_tab
            
            con %>%
              dbDisconnect()
            if(input$drop_na_check == T){
              na_type <- "without"
            }else{
              na_type <- "with"
            }
          
            input$combination_select -> comb_selected  
            dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab","Update_to_WV/",na_type,comb_selected)
            if (!dir.exists(dir_path_extrapolation)) dir.create(dir_path_extrapolation, recursive = TRUE)
            
            s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
            if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
            
            # S3 object path — built to match what you showed is saved on S3
            s3_path_usr  <- paste0(s3_path_db_extrapolation,"Update_to_WV/",na_type,"/",comb_selected)
            
            
            # Define S3 object path (customize as needed)
            s3_object <- file.path(s3_path_usr,
                                   paste0("Update_to_WV_",comb_selected,".zip"))
            
            local_zip_path <- file.path(dir_path_extrapolation, basename(s3_object))
            
            # Download + unzip with error handling
            tryCatch({
              # download ZIP from S3 to local_zip_path
              save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
              
              # unzip into dir_path (will preserve internal ZIP folders)
              unzip(zipfile = local_zip_path, exdir = dir_path_extrapolation)
              
              # list extracted files
              # extracted <- list.files(dir_path, recursive = TRUE)
              
            }, error = function(e) {
              message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
            })
            #############################################################################################
            
            input$summ_tab1_rows_selected -> tab1_sel_new
            input$summ_tab2_rows_selected -> tab2_sel_new
                  ##########################################################################################
            input$combination_select -> comb_selected
            dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type)
            
            dir_path_extrapolation <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
            
            file_path <- file.path(dir_path, "new_heights_str.parquet")
            new_heights <- read_parquet(file_path)
            input_select_height <- new_heights$new_heights_str
            
            file_path <- file.path(dir_path, "get_extrapolation_data_ui.parquet")
            get_extrapolation_data_ui <- read_parquet(file_path)
            
            file_path <- file.path(dir_path_extrapolation,"data_from_cron_winddata_mean0.parquet")
            data_from_cron_winddata_mean0 <- read_parquet(file_path)
            
            comb_new <- req(CheckboxGroupInput.windsensor())
            
            tibble(Combination = comb_new) %>%
              mutate(`Sr No.` = row_number()) %>%
              filter(!`Sr No.` %in% tab1_sel_new) %>%
              pull(Combination) -> combination_selected_new
            
            tibble(`Select Law` = c('Log', 'Power')) %>%
              mutate(roww = row_number()) %>%
              filter(!roww %in% tab2_sel_new) %>%
              pull(`Select Law`) -> law_selected_new
            
            get_extrapolation_data_ui -> all_method_df_new
            
            all_method_df_new %>%
              mutate(Law = str_to_title(Law)) %>%
              dplyr::select(c("Law", "Method", "Combination")) %>% unique() -> methoddata_new
            
            all_method_df_new %>%
              filter(`Height [M]` %in% input_select_height) %>%
              dplyr::select(-c(`Windspeed [m/s]`)) %>%
              pivot_wider(names_from = `Height [M]`, values_from = `MoMM [m/s]`) %>%
              dplyr::select(-c("Law", "Method", "Combination")) %>%
              rename_all(~paste0(.x, " m")) -> column_output_table_new
            
            methoddata_new %>%
              bind_cols(column_output_table_new) -> extrapolation_table_new
            
            input$allmethod_rows_selected -> all_tab_new
            
            extrapolation_table_new$status <- ifelse(row.names(extrapolation_table_new) %in% all_tab_new, TRUE, FALSE)
            
            
            get_extrapolation_data_ui -> all_method_df
            info <- input$allmethod_rows_selected
            
            input$combination_select -> comb_selected
            dir_path <- file.path("session", receiver_email, get_prsid, "extrapolation_tab",na_type,comb_selected)
            
            file_path <- file.path(dir_path, "optimal_heights_rec.parquet")
            optimal_heights_rec <- read_parquet(file_path)
            
            optimal_heights_rec %>%
              rename(`Height [M]` = input_heights) %>%
              dplyr::select(c("Height [M]")) -> heights_extrapolation
            
            all_method_df %>%
              dplyr::select(c("Combination","Law","Method")) %>%
              unique() %>%
              slice(info) %>%
              mutate(var = paste0(Law,"-",Method,"-",Combination)) %>% pull(var) -> methods_selected
            
            all_method_df %>%
              mutate(var = paste0(Law,"-",Method,"-",Combination)) %>%
              filter(var %in% methods_selected) %>%
              group_by(`Height [M]`) %>%
              summarise(`Windspeed [m/s]` = `MoMM [m/s]` %>%
                          mean(na.rm = T)) %>%
              left_join(heights_extrapolation) %>%
              mutate(`Windspeed [m/s]` =  format(round(`Windspeed [m/s]`, 3), nsmall = 3)) %>% drop_na() -> tab
            
            browse_table_rec() -> system_data
            paste0(session$token, "/finalwindspeed.feather") -> feather_path
            
            tab %>%
              write_feather(feather_path)
            
            # s3_path_feather  <- paste0(system_data$user,"/", get_prsid(), "/shear/rds/finalwindspeed.feather")
            get_prsid()->get_prsid
            windvista_con() -> con
            con %>%
              tbl("shear_analysis") %>%
              filter(system_id==get_prsid) %>%
              collect()->windvista_dat
            windvista_dat$system_id->system_id
            result <- dbGetQuery(
              con,
              glue_sql("SELECT * FROM systems WHERE id = {system_id}", .con = con)
            )
            result %>% as.tibble()->con2
            
            con2 %>%
              filter(id==system_id) %>%
              collect()->systempage
            systempage$analysis_id->analysis_id
            
            glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
            dbGetQuery(con, que)->result3
            
            result3$user_id->project_owner_id
            result3$organization_id->org_id
            ana <- glue::glue("select * from analysis where id = {analysis_id}")
            analysis_table <- dbGetQuery(con,ana)
            analysis_table %>%
              collect()->analysis_table
            analysis_table$user_id->analysis_owner_id
            analysis_table$project_id->project_id
            con %>%
              dbDisconnect()
            height_keys <- as.character(tab$`Height [M]`)  # JSON keys must be strings
            windspeed_values <- round(as.numeric(tab$`Windspeed [m/s]`),3)
            
            named_list <- as.list(setNames(windspeed_values, height_keys))
            
            json_output <- jsonlite::toJSON(named_list,auto_unbox = TRUE)
            # paste0(project_owner_id,"/",org_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id,"/shear/rds/without_na/",".zip") -> s3_path
            
            # aws.s3::put_object(file = feather_path ,
            #                    object = s3_path_feather,
            #                    bucket = Sys.getenv("AWS_S3_BUCKET"),
            #                    key = Sys.getenv("AWS_ACCESS_KEY_ID"),
            #                    secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
            #                    region = Sys.getenv("AWS_DEFAULT_REGION"))
            
            print(" rds is saved in s3 ====")
            
            windvista_con() -> con
            get_prsid() -> get_prsid
            
            glue::glue("UPDATE shear_analysis SET  shear_computations = '{json_output}'
WHERE system_id = '{windvista_dat$system_id}';") -> que
            
            con %>% dbExecute(que)
            
            query <- glue_sql("
              SELECT alpha_limit, z0_limit
              FROM systems
              WHERE id = {get_prsid}
            ", .con = con)
            
            result <- dbGetQuery(con, query)
            
            alpha_limit <- result$alpha_limit
            z0_limit    <- result$z0_limit
            
            alpha_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", alpha_limit), ",")))
            z0_num_db <- as.numeric(unlist(strsplit(gsub("[{}]", "", z0_limit), ",")))
            
            
            print(" updated db ====")
            
            all_method_df %>%
              mutate(var = paste0(Law,"-",Method,"-",Combination)) %>%
              filter(var %in% methods_selected) %>%
              group_by(`Height [M]`) %>%
              summarise(`Windspeed [m/s]` = `MoMM [m/s]` %>%
                          mean(na.rm = T)) %>%
              left_join(heights_extrapolation) %>%
              
              mutate(`Windspeed [m/s]` =  format(round(`Windspeed [m/s]`, 3), nsmall = 3)) %>% drop_na() ->final_download_cron
            compute_cron_run <- F
            list(input_select_height, input$drop_na_check,
                 CheckboxGroupInput.windsensor(),  alpha_num_db,
                 z0_num_db, session$token, client_mast_name_rec(),
                 input$bin_frequency_bymonth, input$bin_frequency_timestamp,
                 input$bin_frequency_byhour, input$bin3, configutation_selected(), req(input$summary_ht), system_summary_data_excel(),
                 combination_selected_new, law_selected_new, extrapolation_table_new,input$allmethod_rows_selected,data_from_cron_winddata_mean0,input$combination_select,final_download_cron,info,all_method_df,compute_cron_run) -> s_df
            paste0(session$token, "/Tables_plots_report.RDS") -> rds_path
            s_df %>% saveRDS(rds_path)
            
            input$combination_select -> comb_selected
            dir_path <- file.path("session", receiver_email, get_prsid, "constant_tab",na_type, comb_selected)
            
            file_path <- file.path(dir_path, "value_box_alpha_z0.parquet")
            value_box_alpha_z0 <- read_parquet(file_path)
            
            value_box_alpha_z0$Alpha->shear_alpha
            round(shear_alpha,3)->shear_alpha
            format(with_tz(Sys.time(), tzone = "UTC"), "%Y-%m-%d %H:%M:%S")->time_update

            print("It started with excuting the code")
            glue::glue("UPDATE shear_analysis SET  shear_alpha='{shear_alpha}' ,shiny_selected_combinations = '{input$combination_select}', shear_updated_at = '{time_update}',shear_report_cron_status='REQUEST_MADE' WHERE system_id = '{windvista_dat$system_id}';") -> recent_update_query
            
            con %>% dbExecute(recent_update_query)
            
            glue::glue("update systems set updated_at='{time_update}' where id ={system_id};")->que
            dbExecute(con, que)
            
            glue::glue("update analysis set updated_at='{time_update}' where id ={analysis_id};")->que1
            dbExecute(con, que1)
            
            glue::glue("update projects set updated_at='{time_update}' where id ={project_id};")->que2
            dbExecute(con, que2)
            
            
            
            print(" The code has been executed")
            s3_path  <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id, "/shear/Download_requirements/Tables_plots_report.RDS")
            
            aws.s3::put_object(file = rds_path ,
                               object = s3_path,
                               bucket = Sys.getenv("AWS_S3_BUCKET"),
                               key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                               secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                               region = Sys.getenv("AWS_DEFAULT_REGION"))
            print(" rds is saved in s3 ====")
            
            windvista_con()->con
            get_prsid()->get_prsid
            con %>%
              tbl("shear_analysis") %>%
              filter(system_id== get_prsid) %>%
              collect()->windvista_dat
            
            input_select_height %>% glue_collapse(",") -> target_ht
            target_ht_pg <- glue("{{{target_ht}}}")  # convert to PostgreSQL array format -> "{90,100,120}"
            
            recent_update_query <- glue::glue(
              "UPDATE systems SET target_height = '{target_ht_pg}' WHERE id = {windvista_dat$system_id};"
            )
            con %>% dbExecute(recent_update_query)
            windvista_con() -> con
            recent_update_query <- glue::glue(
              "UPDATE shear_analysis SET shiny_selected_combination = '{input$combination_select}' WHERE id = {windvista_dat$system_id};"
            )
            
            glue::glue("UPDATE shear_analysis
SET  shear_requirements = '{s3_path}'
WHERE system_id = '{windvista_dat$system_id}';") -> que
            print("Updated the tables rds and triggered the cron")
            con %>% dbExecute(que)
            
            dbDisconnect(con)
            
            
            ## saving checkbox data to s3 =====
            
            list(
              table1 = input$summ_tab1_rows_selected,
              table2 = input$summ_tab2_rows_selected,
              table3 = input$allmethod_rows_selected
            ) -> selected_data_by_user
            
            selected_data_by_user %>%
              saveRDS(paste0(session$token, "/selected_data_by_user.rds"))
            
            s3_path_usr  <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id, "/shear/selected_data_by_user.rds")
            
            aws.s3::put_object(file = paste0(session$token, "/selected_data_by_user.rds"),
                               object = s3_path_usr,
                               bucket = Sys.getenv("AWS_S3_BUCKET"),
                               key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                               secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                               region = Sys.getenv("AWS_DEFAULT_REGION"))
            
            windvista_con() -> con
            get_prsid()->get_prsid
            con %>%
              tbl("shear_analysis") %>%
              filter(system_id== get_prsid) %>%
              collect()->windvista_dat
            glue::glue("update shear_analysis
SET shear_retentions = '{s3_path_usr}'
WHERE system_id = '{windvista_dat$system_id}';") -> que
            
            con %>% dbExecute(que)
            
            dbDisconnect(con)
            
            
          })
          
          
          
          withProgress(message = "Updating Final report & Timesseries cron . Please wait...", {
            
            file_dir <- "shear/V2"
            
            # get_prsid()->get_prsid
            # windvista_con() -> con2
            # con2 %>%
            #   tbl(in_schema("wv_v2_dev", "final_analysis")) %>%
            #   collect() %>%
            #   filter(system_id == get_prsid) -> final_report_entry
            # 
            # if(nrow(final_report_entry) != 0){
            #   # print("IN MY CODE")
            #   # glue::glue("UPDATE final_report_audit SET requested_by = '{username}', final_report_download = NULL, timestamp = '{as.integer(as_datetime(Sys.time()))}' WHERE prsID = {process_id};") -> final_report_update
            #   # con2 %>%
            #   #   dbExecute(final_report_update)
            #   print("FIRST QUERY EXECUTED")
            #   glue::glue("UPDATE wv_v2_dev.final_analysis SET final_report_cron_status = 'REQUEST_MADE' WHERE system_id = {get_prsid};") -> final_report_update1
            #   con2 %>%
            #     dbExecute(final_report_update1)
            #   print("FINAL REPORT QUERY EXECUTED")
            #   
            # }
           
            
            
            # windvista_con() -> con2
            # con2 %>%
            #   tbl(in_schema("wv_v2_dev", "overall_system_report")) %>%
            #   collect() %>%
            #   filter(system_id == get_prsid) -> overall_system_report
            # 
            # if(nrow(overall_system_report) != 0){
            #  
            #   print("FIRST QUERY EXECUTED")
            #   glue::glue("UPDATE wv_v2_dev.overall_system_report SET overall_system_report_cron_status = 'REQUEST_MADE' WHERE system_id = {get_prsid};") -> overall_report_update1
            #   con2 %>%
            #     dbExecute(overall_report_update1)
            #   print("OVERALL REPORT QUERY EXECUTED")
            #   
            # }
            # dbDisconnect(con2)
           
             print("Excel summary report has passed")
             
          })
          
          
          withProgress(message = "Updating timeseries & tabfile requirements. Please wait...", {
            
            username_rec()->receiver_email
            get_prsid()->get_prsid
            windvista_con() -> con
            
            if(input$drop_na_check == T){
              na_type <- "without"
            }else{
              na_type <- "with"
            }
            
            query <- glue::glue("
            SELECT timestamp_tab
            FROM shear_analysis
            WHERE system_id = {system_id}
            ")
            
            result_timestamp <- dbGetQuery(con, query)
            
            s3_path_db_timestamp <- result_timestamp$timestamp_tab
            con %>%
              dbDisconnect()
            input$combination_select -> comb_selected
            
            dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
            
            if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
            
            s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
            if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
            
            # S3 object path — built to match what you showed is saved on S3
            s3_path_usr  <- paste0(s3_path_db_timestamp,na_type,"/",comb_selected)
            
            # Define S3 object path (customize as needed)
            s3_object <- file.path(s3_path_usr,
                                   paste0("timestamp_tab_",comb_selected, ".zip"))
            
            # Local path where the ZIP will be saved (inside dir_path)
            local_zip_path <- file.path(dir_path, basename(s3_object))
            
            message("Will download from: s3://", s3_bucket, "/", s3_object)
            message("Will save locally to: ", local_zip_path)
            
            # Download + unzip with error handling
            tryCatch({
              # download ZIP from S3 to local_zip_path
              save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
              message("✅ Downloaded ZIP: ", local_zip_path)
              
              # unzip into dir_path (will preserve internal ZIP folders)
              unzip(zipfile = local_zip_path, exdir = dir_path)
              message("✅ Unzipped into: ", dir_path)
              
              # list extracted files
              extracted <- list.files(dir_path, recursive = TRUE)
              message("Files extracted (showing up to 200):")
              # print(head(extracted, 200L))
              
            }, error = function(e) {
              message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
            })
            
            dir_path <- file.path("session", receiver_email, get_prsid, "timestamp_tab",na_type, comb_selected)
            file_path <- file.path(dir_path, "ts_master.parquet")
            ts_master <- read_parquet(file_path)
            print("_______ts_master read done__________")
            winddata_ts_master1() -> winddata_ts_master1_df
            winddata_ts_master1_df[is.na(winddata_ts_master1_df)] <- 9999
            # Replace only for columns starting with "wd"
            colnames(winddata_ts_master1_df) <- sapply(colnames(winddata_ts_master1_df), function(x) {
              if (startsWith(x, "wd")) {
                str_replace_all(x, "_mean_a", "_mean_u_00b0")
              } else {
                x
              }
            })
            momm_method2()->momm_method_txt
            
            momm_method_txt$timestamp_pws-> timestamp_pws
            timestamp_pws[is.na(timestamp_pws)] <- 9999
            
            write.csv(winddata_ts_master1_df,paste0(session$token, "/ts_master1.csv"),row.names = FALSE)
            write.csv(timestamp_pws,paste0(session$token, "/timestamp_pws.csv"),row.names = FALSE)
            
            file_dir <- "shear/"
            # browse_table_rec() -> system_data
            # system_data$user -> username
            # system_data$prsID -> process_id
            
            get_prsid()->get_prsid
            windvista_con() -> con
            con %>%
              tbl("shear_analysis") %>%
              filter(system_id==get_prsid) %>%
              collect()->windvista_dat
            windvista_dat$system_id->system_id
            result <- dbGetQuery(
              con,
              glue_sql("SELECT * FROM systems WHERE id = {system_id}", .con = con)
            )
            result %>% as.tibble()->con2
            
            con2 %>%
              filter(id==system_id) %>%
              collect()->systempage
            systempage$analysis_id->analysis_id
            
            glue::glue("select * from projects where id = (select project_id from analysis where id = {analysis_id} );")->que
            dbGetQuery(con, que)->result3
            
            result3$user_id->project_owner_id
            result3$organization_id->org_id
            ana <- glue::glue("select * from analysis where id = {analysis_id}")
            analysis_table <- dbGetQuery(con,ana)
            analysis_table %>%
              collect()->analysis_table
            analysis_table$user_id->analysis_owner_id
            analysis_table$project_id->project_id
            print(" The above statement")
            obj1 <- paste(project_owner_id,project_id,analysis_owner_id,analysis_id,system_id,"ts_master1.csv",sep='/')
            obj2 <- paste(project_owner_id,project_id,analysis_owner_id,analysis_id,system_id,"timestamp_pws.csv",sep='/')
            con %>%
              dbDisconnect()
            aws.s3::put_object(
              file = paste0(session$token, "/ts_master1.csv"),
              object = obj1,
              multipart = T,
              bucket = Sys.getenv("AWS_S3_BUCKET"),
              key = Sys.getenv("AWS_ACCESS_KEY_ID"),
              secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
              region = Sys.getenv("AWS_DEFAULT_REGION")
            )
            
            aws.s3::put_object(
              file = paste0(session$token, "/timestamp_pws.csv"),
              object = obj2,
              multipart = T,
              bucket = Sys.getenv("AWS_S3_BUCKET"),
              key = Sys.getenv("AWS_ACCESS_KEY_ID"),
              secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
              region = Sys.getenv("AWS_DEFAULT_REGION")
            )
            print(" It Executed the below statement")
            windvista_con() -> con2
            
            con2 %>%
              tbl("shear_analysis") %>%
              filter(system_id == get_prsid) %>%
              collect() %>%
              nrow()-> present_or_not
            
            con2 %>%
              tbl("systems") %>%
              filter(id == get_prsid) %>%
              collect() -> sensors
            
            if(present_or_not != 0){
              glue::glue("UPDATE shear_analysis SET  tabfile_requirements = '{obj1}', timeseries_requirements = '{obj2}'WHERE system_id = {windvista_dat$system_id};") -> tabfile_timeseries_query2
              con2 %>%
                dbExecute(tabfile_timeseries_query2)
            }else{
              glue::glue("UPDATE shear_analysis SET tabfile_requirements = '{obj1}', timeseries_requirements = '{obj2}' WHERE system_id = {windvista_dat$system_id};") -> tabfile_timeseries_query2
              con2 %>%
                dbExecute(tabfile_timeseries_query2)
            }
            dbDisconnect(con2)
            
            primary_ws <- sensors$primary_ws
            # primary_ws <- primary_ws %>%  tolower()
            # primary_ws <- gsub("\\s*\\[\\s*m/s\\s*\\]", "_m_s",primary_ws)
            
            primary_wd <- sensors$primary_wd
            # primary_wd <- original %>%  tolower() 
            # primary_wd <- gsub("\\s*\\[\\s*°\\s*\\]", "_a",primary_wd)
            
            print("----======making request for tab file=======---")
            
            resp <- POST(
              url = Sys.getenv('tab_file'),
              query = list(
                process_id        = get_prsid,
                select_ws         = primary_ws,
                select_wd         = primary_wd,
                select_type       = "Frequency",
                select_ws_bin     = 0.5,
                select_sector     = 16,
                scale_method      = "Momm Mean (CF)",
                scale_factor_value = 5,
                timestamp = 12345,
                deseason          = "True"
              )
            )
            print("----======tab file request success=======---")
            
            windvista_con() -> con2
            paste0(session$token,"/advanced_set") -> dir_adv
            dir.create(dir_adv)
           adv_file  <- paste0(dir_adv, "/advanced_set.rds")
            
            
            list(checkbox = input$drop_na_check,
                 wind_comb  = input$combination_select) %>% saveRDS(adv_file)
            
            
            adv_obj_name <- paste0(project_owner_id,"/",project_id,"/",analysis_owner_id,"/",analysis_id,"/",system_id,"/shear/advance_settings.rds")
            
            print(" The file is kept in s3 path")
            put_object(file = adv_file,
                       object = adv_obj_name,
                       multipart = T,
                       bucket = Sys.getenv("AWS_S3_BUCKET"),
                       key = Sys.getenv("AWS_ACCESS_KEY_ID"),
                       secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
                       region = Sys.getenv("AWS_DEFAULT_REGION"))
            
            print("Advanced setting saved in s3 ===========")
            
            print(" The Db query got Executed")
            glue::glue("UPDATE  shear_analysis SET   advance_settings = '{adv_obj_name}'WHERE system_id = {windvista_dat$system_id};") -> advanced_settings
            con2 %>%
              dbExecute(advanced_settings)
            dbDisconnect(con2)
            
            
            
          })
          get_prsid()->get_prsid
          windvista_con() -> con2
          con2 %>%
            tbl("shear_analysis") %>%
            filter(system_id == get_prsid) %>%
            collect() -> generatab
          
          if(!(is.null(generatab$timeseries_requirements) ||
               is.na(generatab$timeseries_requirements) ||
               generatab$timeseries_requirements == "NA")){
            withProgress(message = "Generating timeseires file. Please wait...", {
              tryCatch({
                
                con2 %>%
                  tbl("shear_analysis") %>%
                  filter(system_id == get_prsid) %>%
                  collect() -> generatab
                
                if (nrow(generatab)!=0){
                  print("================ Making a request to plumber ===============")
                  response <- POST(
                    url = Sys.getenv('plumber_link'),
                    body = list(process_id = get_prsid, timestamp = generatab$shear_updated_at),
                    encode = "form"
                  )
                  print("================ Got the response ===============")
                  
                  if (status_code(response) == 200) {
                    
                    print("================ Timeseries Completed ===============")
                    
                    # glue::glue("UPDATE wv_v2_dev.shear_analysis SET timeseries_status ='COMPLETED'  WHERE system_id = '{get_prsid}';") -> recent_update_query_timeseries_cron
                    # con2 %>%
                    #   dbExecute(recent_update_query_timeseries_cron)
                    
                  }
                  
                  # } else{
                  #
                  #   print("================ Making a reuest to plumber ===============")
                  #   response <- POST(
                  #     url = "https://windvista-v2-laf4xu275q-uc.a.run.app/generate_timeseries_text_file",
                  #     body = list(process_id = get_prsid, timestamp =generatab$shear_updated_at ),
                  #     encode = "form"
                  #   )
                  #   print("================ Got the response ===============")
                  #
                  #   if (status_code(response) == 200) {
                  #
                  #     print("================ Timeseries Completed ===============")
                  #
                  #     # glue::glue("UPDATE processed_systems_unreg SET timeseries_status ='COMPLETED'  WHERE prsID = '{get_prsid}';") -> recent_update_query_timeseries_cron
                  #     # con2 %>%
                  #     #   dbExecute(recent_update_query_timeseries_cron)
                  #
                  #   }
                  
                }
                
              }, error = function(e) {
                # Handle the error
                message(" Timesseries API has been failed")
              })
            })
          }else{
            print("================LTT is not updated ===============")
          }
          shinyjs::disable("but2")
          shinyjs::hide("but1")
          updateActionButton(session, "but2", label = "Generating Plots & Tables")
          polling(TRUE)
          
          
          # show modal with a custom button that has inline style
          showModal(modalDialog(
            title = "Generating Reports",
            p("Plots, tables, and reports are being processed in the background. 
     This might take a few minutes. We'll email you when they're ready—see you back here soon!"),
            easyClose = TRUE,
            footer = tagList(
              tags$button(
                "Dismiss",
                type = "button",
                class = "btn report-dismiss",
                `data-dismiss` = "modal",    # lets Bootstrap hide the modal client-side
                style = "color: white !important; 
               background-color: #4B0082 !important; 
               border: none !important; 
               transition: background-color 0.15s;"
              )
            ),
            class = "report-modal"
          ))
          
          
          
          
     #      showModal(modalDialog(
     #        title = "Generating Reports",
     #        p("Plots, tables, and reports are being processed in the background. This might take a few minutes.
     # We'll email you when they're ready—see you back here soon!")
     #      ))
          
        } else {
          print("update cancelled")
        }
      }
    )
  # }else {
  #   showNotification("Please load required tabs first: by month, by direction, by hour and timestamp", type = "error", duration = 8)
  # }

  })
  
  
  observeEvent(input$dismiss_modal, {
    removeModal()
  })
  

  output$but1 <- downloadHandler(
    filename = function() {
      client_mast_name_rec() %>%
        str_replace_all(" - ", "_") %>%
        str_replace_all("-", "_") %>%
        str_replace_all(" ", "_") %>%
        str_split("_") %>%
        unlist() -> systems_name
      
      loc <- systems_name %>% str_detect("Exported") %>% which()
      if (is_empty(loc)) {
        systems_name %>% glue_collapse(sep = " ") -> systems_name
      } else {
        systems_name[1:(loc - 1)] %>% glue_collapse(sep = " ") -> systems_name
      }
      
      paste0("WP-", systems_name, "-Shear-R_", toupper(format(Sys.Date(), "%d%b%y")), ".zip")
    },
    content = function(file) {
      withProgress(message = "Downloading results, please wait...", {
        # Get the database entry
        windvista_con() -> con
        que <- glue::glue("SELECT * FROM shear_analysis WHERE system_id = '{get_prsid()}';")
        result <- con %>% dbGetQuery(que)
        con %>%
          dbDisconnect()
        # Check if file exists in S3
        if (object_exists(result$shear_report, bucket = Sys.getenv('AWS_S3_BUCKET'))) {
          # Download the file from S3
          aws.s3::save_object(
            object = result$shear_report,
            bucket = Sys.getenv("AWS_S3_BUCKET"),
            file = file,  # Save directly to the `file` parameter of downloadHandler
            key = Sys.getenv("AWS_ACCESS_KEY_ID"),
            secret = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
            region = Sys.getenv("AWS_DEFAULT_REGION")
          )
        } else {
          showNotification("Error: File not found on S3.", type = "error")
        }
      })
    },
    contentType = "application/zip"
  )
  
  
  # ============ Vertical Wind Veer Plot ============
  
  winddata_mean1 <- reactive({
    paste0(session$token,"/raw_txt/loaded.txt") %>%
      raw_txt_read_clean() %>%
      drop_na(date_time) %>%
      raw_with_mean() %>%
      dplyr::select(c(date_time,all_of(contains(c("WS","ws","WD","wd"))))) -> winddata_mean_data
    
    return (winddata_mean_data)
  })
  
  
  
  # ============ Wind Veer Render UI ============
  
  wd_col_name <- reactive({
    
    username_rec()->receiver_email
    get_prsid()->get_prsid
    windvista_con() -> con

    system_id <- get_prsid
    
    query <- glue::glue("
    SELECT windveer_tab
    FROM shear_analysis
    WHERE system_id = {system_id}
    ")
    
    result <- dbGetQuery(con, query)
    
    s3_path_db <- result$windveer_tab
    con %>%
      dbDisconnect()

    dir_path <- file.path("session", receiver_email, get_prsid, "windveer_tab")
    
    if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
    
    s3_bucket <- Sys.getenv("AWS_S3_BUCKET")
    if (s3_bucket == "" || is.na(s3_bucket)) stop("AWS_S3_BUCKET environment variable is not set")
    
    # S3 object path — built to match what you showed is saved on S3
    s3_path_usr  <- s3_path_db
    
    s3_object <- paste0(s3_path_usr,"windveer_tab.zip")
    
    # Local path where the ZIP will be saved (inside dir_path)
    local_zip_path <- file.path(dir_path, basename(s3_object))
    
    message("Will download from: s3://", s3_bucket, "/", s3_object)
    message("Will save locally to: ", local_zip_path)
    
    # Download + unzip with error handling
    tryCatch({
      # download ZIP from S3 to local_zip_path
      save_object(object = s3_object, bucket = s3_bucket, file = local_zip_path)
      message("✅ Downloaded ZIP: ", local_zip_path)
      
      # unzip into dir_path (will preserve internal ZIP folders)
      unzip(zipfile = local_zip_path, exdir = dir_path)
      message("✅ Unzipped into: ", dir_path)
      
      # list extracted files
      extracted <- list.files(dir_path, recursive = TRUE)
      message("Files extracted (showing up to 200):")
      # print(head(extracted, 200L))
      
    }, error = function(e) {
      message("❌ Error while retrieving/unzipping: ", conditionMessage(e))
    })
    
    file_path <- file.path(dir_path, "winddata_mean1.parquet")
    winddata_mean1 <- read_parquet(file_path)
    
    winddata_mean1 <- winddata_mean1 %>%
      rename_with(
        ~ case_when(
          str_detect(.x, "^ws_\\d+_m_s$") ~ str_replace(.x, "^ws_(\\d+)_m_s$", "ws_\\1_mean_m_s"),
          str_detect(.x, "^wd_\\d+_a$")   ~ str_replace(.x, "^wd_(\\d+)_a$",   "wd_\\1_mean_a"),
          TRUE                            ~ .x
        )
      )
    
    winddata_mean1 %>%
      select(c(all_of(contains(c("WD","wd"))))) -> wd_data
    direction_choices <- colnames(wd_data)
    
    return(direction_choices)
  })
  
  
  
  
  
  {
    output$wind_veer_ui <- renderUI({
      
      tagList(
        box(
          width = 12,
          fluidRow(column(3,
                          pickerInput(
                            inputId = "wind_dir_wv", label = "Select Wind Directions",
                            choices = wd_col_name(),
                            selected = wd_col_name()[1],
                            options = list(`actions-box` = T, `selected-text-format` = "count > 2",
                                           `count-selected-text` = "{0}/{1} Directions",
                                           height = 5,
                                           `live-search`=T),
                            multiple = T
                          )
          ),
          
          column(
            width = 3,
            sliderInput(
              inputId = "windspeed_threshold",
              label = "Minimum Wind Speed (m/s)",
              min = 0,
              max = 5,
              value = 0,
              step = 0.1
            )
          ),
          column(5,
                 radioButtons(
                   inputId = "sensor_choice",
                   label = "Select Wind Speed Sensor",
                   choices = c("Nearest Sensor" = "nearest",
                               "Primary Sensor" = "primary"),
                   selected = "nearest",
                   inline = TRUE  # Makes the buttons appear side-by-side
                 )
          )
          ),
          tags$br(),
          plotOutput("vertical_wind_veer_plot", width = "100%") %>% withSpinner(),
          title = "Wind Veer Plot",
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE
        ),
        
        box(
          width = 12,
          tags$br(),
          plotOutput("wind_veer_rose_plot", width = "100%")%>% withSpinner(),
          title = "Mean Windspeed and Direction Plot",
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE
        )
      )
    })
    
    
    # =============================================
    
    output$vertical_wind_veer_plot <- renderPlot({
      
      # winddata_mean1() -> winddata_mean1
      # 
      # req(winddata_mean1)
      
      username_rec()->receiver_email
      get_prsid()->get_prsid
    
      dir_path <- file.path("session", receiver_email, get_prsid, "windveer_tab")
      
      file_path <- file.path(dir_path, "winddata_mean1.parquet")
      winddata_mean1 <- read_parquet(file_path)
      
      winddata_mean1 <- winddata_mean1 %>%
        rename_with(
          ~ case_when(
            str_detect(.x, "^ws_\\d+_m_s$") ~ str_replace(.x, "^ws_(\\d+)_m_s$", "ws_\\1_mean_m_s"),
            str_detect(.x, "^wd_\\d+_a$")   ~ str_replace(.x, "^wd_(\\d+)_a$",   "wd_\\1_mean_a"),
            TRUE                            ~ .x
          )
        )
      
      threshold <- input$windspeed_threshold
      
      # Apply filtering to only 'ws' columns
      winddata_mean1 <- winddata_mean1 %>%
        mutate(across(starts_with("ws"), ~ ifelse(. < threshold, NA, .)))
      
      
      
      windveer <- NULL
      
      mycolors2 <- function(){
        
        mycolors2 <- c("#4682B4","#DC143C","#228B22","#663399","#FF8C00","#696969","#FFD700",
                       "#6495ED","#FF69B4","#8FBC8F","#52143D","#FFA07A","#A9A9A9","#6A5ACD",
                       "#C71585","#FF00FF","#BA55D3","#0000FF", "#5F9EA0","#00FFFF","#000000",
                       "#1D3F52","#BDB76B","#A0522D","#8B0000","#4682B4","#DC143C","#228B22",
                       "#663399","#FF8C00","#696969","#FFD700","#6495ED","#FF69B4","#8FBC8F",
                       "#52143D","#FFA07A","#A9A9A9","#6A5ACD","#C71585","#FF00FF","#BA55D3",
                       "#0000FF", "#5F9EA0","#00FFFF","#000000","#1D3F52","#BDB76B","#A0522D","#8B0000")
        
      }
      
      dcrfun_month1 <- function(yr,month, dt_freq){
        yr %>%
          unique() -> yr
        
        month %>%
          unique() -> tst
        
        substring(tst, 1,3) -> tst1
        match(tst1,month.abb) -> mnt
        
        
        yr %>%
          leap_or_not() -> lp_yr
        
        if(lp_yr == "leap"){
          tibble("month1" = seq(1:12),
                 "Days" = c(31, 29, 31, 30,
                            31, 30, 31, 31,
                            30, 31, 30, 31)) %>%
            mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
          
          total_possible %>%
            filter(month1 == mnt) %>%
            pull(TotPossible) -> andcr
          
        } else {
          tibble("month1" = seq(1:12),
                 "Days" = c(31, 28, 31, 30,
                            31, 30, 31, 31,
                            30, 31, 30, 31)) %>%
            mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
          
          total_possible %>%
            filter(month1 == mnt) %>%
            pull(TotPossible) -> andcr
        }
        andcr
      }
      
      dt_freq <- function(){
        winddata_mean1 %>%
          slice(1:2) %>%
          dplyr::select(date_time) -> wdat_ts
        
        wdat_ts %>%
          mutate(dt2 = lead(date_time)) %>%
          slice(1) %>%
          mutate(diff = difftime(dt2 , date_time, units = "secs")) %>%
          pull(diff) %>%
          as.numeric() -> diffcheck
        
        winddata_mean1 %>%
          mutate(year = date_time %>% year()) %>%
          pull(year) %>%
          unique() -> years
        
        if(diffcheck > 700){
          var_dcr <- 1
        } else {
          var_dcr <- 6
        }
        
        var_dcr
      }
      
      leap_or_not <- function(year){
        if((year %% 4) == 0) {
          if((year %% 100) == 0) {
            if((year %% 400) == 0) {
              "leap"
            } else {
              "notleap"
            }
          } else {
            "leap"
          }
        } else {
          "notleap"
        }
      }
      
      dcrfun_month <- function(yr,month, vdp, dt_freq){
        yr %>%
          unique() -> yr
        
        month %>%
          unique() -> tst
        
        substring(tst, 1,3) -> tst1
        match(tst1,month.abb) -> mnt
        
        
        yr %>%
          leap_or_not() -> lp_yr
        
        if(lp_yr == "leap"){
          tibble("month1" = seq(1:12),
                 "Days" = c(31, 29, 31, 30,
                            31, 30, 31, 31,
                            30, 31, 30, 31)) %>%
            mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
          
          total_possible %>%
            filter(month1 == mnt) %>%
            pull(TotPossible) -> andcr
          
        } else {
          tibble("month1" = seq(1:12),
                 "Days" = c(31, 28, 31, 30,
                            31, 30, 31, 31,
                            30, 31, 30, 31)) %>%
            mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
          
          total_possible %>%
            filter(month1 == mnt) %>%
            pull(TotPossible) -> andcr
        }
        
        ((vdp/andcr)*100) %>% round(2) %>%
          return()
        
      }
      
      check_col_na <- function(vec){
        all(is.na(vec)) -> tf
        if(tf == T){
          "ignore"
        } else if(tf == F) {
          "keep"
        } else {
          "undefined"
        }
      }
      
      wd_avg_month_year <- function(x,y){
        
        x %>% check_col_na() -> xk
        y %>% check_col_na() -> yk
        
        if(xk == "keep" & yk == "keep") {
          tibble(ws = x,
                 wd = y) %>%
            mutate(uw = -ws * sin(2*pi*wd/360)) %>%
            mutate(vw = -ws * cos(2*pi*wd/360)) %>%
            pivot_longer(c("uw","vw")) %>%
            group_by(name) %>%
            summarise(mean = value %>% mean(na.rm = T)) %>%
            pivot_wider(names_from = name, values_from = mean) %>%
            mutate(wd_avg = (atan2(uw, vw) *360/2/pi) +180) %>%
            pull(wd_avg) -> wdavg
        } else {
          NA -> wdavg
        }
        wdavg
      }
      wd_avg_table <- function(){
        winddata_mean1 %>%
          colnames() %>%
          enframe() -> names
        
        names %>%
          mutate(l1 = value %>%  str_detect("^ws")) %>%
          filter(l1 == T) %>%
          # mutate(l2 = value %>%  str_detect("vws")) %>%
          # filter(l2 == F) %>%
          mutate(l3 = value %>%  str_detect("mean")) %>%
          filter(l3 == T) %>%
          # mutate(l4 = value %>%
          #          detect_sensor_type()) %>%
          # filter(l4 == T) %>%
          mutate(wsnum = value %>% parse_number()) %>%
          dplyr::select(value, wsnum) -> ws_cols
        
        names %>%
          mutate(l1 = value %>%  str_detect("wd")) %>%
          filter(l1 == T) %>%
          mutate(l1 = value %>%  str_detect("mean")) %>%
          filter(l1 == T) %>%
          mutate(wdnum = value %>% parse_number()) %>%
          dplyr::select(value, wdnum) -> wd_cols
        
        wd_tab_list <- function(num, wd_cols, ws_cols) {
          wd_cols %>%
            slice(num) -> wd
          wd$value -> wds
          ws_cols %>%
            mutate(differ = (wsnum - wd$wdnum) %>% abs()) %>%
            arrange(differ) %>%
            slice(1) %>%
            dplyr::select(1) %>%
            as_vector() %>%
            unname() -> wss
          tibble(wd = wds, ws = wss) -> dat
          dat %>% return()
        }
        
        1:nrow(wd_cols) %>%
          map_dfr(wd_tab_list, wd_cols, ws_cols) -> wdavgdata
        
        return(wdavgdata)
      }
      
      primary_ad_avg<-function(){
        windvista_con() -> con2
        get_prsid()->get_prsid
        
        windvista_con() %>% 
          tbl("shear_analysis") %>% 
          # filter(shear_report_cron_status == 'REQUEST_MADE') %>%
          filter(system_id==get_prsid) %>%
          collect() %>% 
          tail(1)->shear_analysis_table
        
        systems_table <- glue::glue("select * from systems where id = '{shear_analysis_table$system_id}'")
        users_table <- dbGetQuery(con2,systems_table)
        users_table %>% 
          collect()->users_table
        users_table$primary_ws->primary_ws
        
        browse_table_rec() -> system_data
        
        #system_data$prsID -> process_id
        
        
        # con2 %>%
        #   tbl("processed_systems_unreg") %>%
        #   collect() %>%
        #   filter(prsID == process_id) %>%
        #   pull(Anemo_name)->primary_ws
        
        primary_ws <- primary_ws %>%
          tolower() %>%
          gsub("\\[|\\]", "", .) %>%   # remove [ and ]
          gsub("/", "_", .) %>%
          gsub(" ", "_", .) %>%
          gsub("__+", "_", .)          # remove double underscores if any
        
        
        
        primary_ws_clean <- primary_ws %>%
          gsub("\\[|\\]", "", .) %>%   # remove [ and ]
          gsub("/", "_", .) %>%
          gsub(" ", "_", .)
        
        sub("^ws_(\\d+)_", "ws_\\1_mean_", primary_ws_clean)->primary_ws_clean
        
        wd_avg_table() %>%
          mutate(ws = primary_ws_clean)->wd_avg_table
        return(wd_avg_table)
        
      }
      
      #Wind veer plot----
      # incProgress(progress_bar_number(), detail = "Vertical Wind Veer Plot")
      tryCatch(
        {
          monthly_stats <- function(){
            regexp <- "[[:digit:]]+"
            
            slice_row <- function(i,df, df2){
              df %>%
                slice(i) -> singlerow
              
              singlerow %>%
                pull(x) -> wd_sen
              
              singlerow %>%
                pull(ws) -> wd_pair_ws
              
              df2 %>%
                dplyr::select(c("date_time", wd_sen, wd_pair_ws)) %>%
                rename("var" = wd_sen) %>%
                rename("hws" = wd_pair_ws) -> scalar_vec_break
              
              scalar_vec_break %>%
                mutate(var = ifelse(is.na(hws), NA, var)) %>%
                #dplyr::select(c("date_time", "var")) %>%
                mutate(year = date_time %>% year()) %>%
                mutate(month = date_time %>% lubridate::month(label = TRUE, abbr = FALSE)) %>%
                mutate(month1 = date_time %>% lubridate::month()) -> tabdat1_an
              
              tabdat1_an %>%
                as_tibble() %>%
                group_by(year, month, month1) %>%
                summarise(vector_pdp = n(),
                          vector_vdp = length(which(!is.na(var))),
                          vector_mean = wd_avg_month_year(hws, var),
                )  %>%
                mutate(vector_DCR = dcrfun_month(year,month, vector_vdp, dt_freq()))  %>%
                mutate(vector_DRR = ((vector_vdp / vector_pdp * 100) %>% round(2))) %>%
                dplyr::select(year, month, vector_pdp, vector_vdp, vector_DCR, vector_DRR, vector_mean) %>%
                #dplyr::select(year,month, pdp, vdp, DCR, DRR, Mean, Median, Min, Max, StdDev) %>%
                ungroup() -> antats1
              
              antats1 %>%
                mutate(dffrea = dt_freq()) %>%
                mutate(ans = pmap(list(year, month, dffrea), dcrfun_month1) %>% unlist()) %>%
                pull(ans) %>% sum(na.rm = T)  -> alldat_dcr
              
              tabdat1_an %>%
                mutate(sl = 1) %>%
                group_by(sl) %>%
                summarise(year = "All data",
                          vector_pdp = n(),
                          vector_vdp = length(which(!is.na(var))),
                          vector_mean = wd_avg_month_year(hws, var),
                ) %>%
                mutate(vector_DCR = ((vector_vdp / alldat_dcr) * 100) %>% round(2)) %>%
                mutate(vector_DRR = ((vector_vdp / vector_pdp * 100) %>% round(2))) %>%
                dplyr::select(year, vector_pdp, vector_vdp, vector_DCR, vector_DRR, vector_mean) %>%
                ungroup() -> antats2
              
              antats1 %>%
                mutate(year = year %>% as.character()) %>%
                bind_rows(antats2) %>%
                mutate(Sensor = wd_sen) -> annualstats
              
              return(annualstats)
            }
            
            if(input$sensor_choice=="nearest"){
              winddata_mean1 %>% colnames() -> cn
              wd_avg_table()
              input$wind_dir_wv
              tibble(x = cn) %>%
                mutate(l1 = x %>% str_detect("mean")) %>%
                filter(l1 == T) %>%
                mutate(l2 = x %>% str_detect("[/]")) %>%
                filter(l2 == F) %>%
                mutate(num = 1:n()) %>%
                left_join(wd_avg_table(), by = c("x" = "wd")) %>%
                filter(grepl("wd", x)) %>%
                filter(x %in% input$wind_dir_wv) -> month_stats_df}
            
            else {
              winddata_mean1 %>% colnames() -> cn
              primary_ad_avg()
              input$wind_dir_wv
              tibble(x = cn) %>%
                mutate(l1 = x %>% str_detect("mean")) %>%
                filter(l1 == T) %>%
                mutate(l2 = x %>% str_detect("[/]")) %>%
                filter(l2 == F) %>%
                mutate(num = 1:n()) %>%
                left_join(primary_ad_avg(), by = c("x" = "wd")) %>%
                filter(grepl("wd", x)) %>%
                filter(x %in% input$wind_dir_wv) -> month_stats_df
              
            }
            if (nrow(month_stats_df) == 0) {
              showNotification("Please select at least one wind direction sensor.", type = "error")
              
              windveer <- ggplot() +
                theme_void() +
                labs(
                  title = "No Wind Direction Data",
                  subtitle = "Please select at least one wind direction sensor to display the plot."
                )
              
              return(windveer)
            }
            
            winddata_mean1 %>%
              select(date_time, all_of(c(month_stats_df$x, month_stats_df$ws))) -> df_mod
            
            
            df_mod %>% na.omit()->df_mod_1
            
            1:nrow(month_stats_df ) %>% map_dfr(slice_row, month_stats_df, df_mod_1) -> mnstats
            
            

            mnstats[] <- Map(function(x) replace(x, is.infinite(x), NA), mnstats)
            
            mnstats %>%
              mutate(Sensor = Sensor %>%
                       sensor_rename()) %>%
              mutate_if(is.numeric, round, 2) %>%
              dplyr::select(Sensor, everything(), -(vector_pdp)) %>%
              rename("Sensors" = Sensor,
                     "Year" = year,
                     "Month" = month,
                     "Vector VDP" = vector_vdp,
                     "Vector DCR" = vector_DCR,
                     "Vector DRR" = vector_DRR,
                     "Vector Mean" = vector_mean) %>%
              mutate_at(vars(-c(Sensors, Year, Month)),
                        function(x){
                          ifelse(is.nan(x),
                                 as.numeric(NA),
                                 x)
                        })
          }
          
          monthly_stats() -> monthly_stats
          
          monthly_stats %>% filter(grepl("WD", Sensors)) %>% group_by(Month, Sensors) %>%
            summarise(mean_vector_mean = mean(`Vector Mean`, na.rm = T),
                      .groups = "drop") %>%
            drop_na() -> testnew
          
          testnew %>%
            group_by(Month) %>%
            mutate(
              MinByMonth = min(mean_vector_mean, na.rm = T)
            ) -> testnew2
          
          testnew2 %>%
            mutate(
              Sensor_height = Sensors %>% parse_number(),
              Month = factor(Month, levels = month.name),
              mean_vector_mean = mean_vector_mean - MinByMonth,
              abb_month = month.abb[Month]
            ) -> dfnew3
          
          dfnew3$abb_month <- factor(dfnew3$abb_month,levels=c("Jan","Feb","Mar","Apr","May","Jun",
                                                               "Jul","Aug","Sep","Oct","Nov","Dec"))
          
          min(dfnew3$mean_vector_mean) -> min_x
          max(dfnew3$mean_vector_mean) -> max_x
          
          min(dfnew3$Sensor_height) -> min_y
          max(dfnew3$Sensor_height) -> max_y
          
          diff_x <- max_x - min_x
          diff_y <- max_y - min_y
          
          if (diff_y <= 50) {
            brk_y <- 5
          } else if (diff_y > 50 & diff_y <= 200) {
            brk_y <- 10
          } else if (diff_y > 200 & diff_y <= 300) {
            brk_y <- 20
          }
          else{
            brk_y <- 30
          }
          
          
          
          if(diff_x <= 1){
            brk_x = 0.1
          } else if(diff_x <= 5) {
            brk_x = 0.5
          } else if(diff_x <= 10) {
            brk_x = 1
          } else if(diff_x <= 50) {
            brk_x = 5
          } else if(diff_x <= 100) {
            brk_x = 10
          }else if(diff_x <= 250) {
            brk_x = 25
          } else{
            brk_x = 50
          }
          
          browse_table_rec() %>% 
            collect()-> system_data
          if(is.na(system_data$report_alias)){
            system_data %>% 
              pull(title)->system_name_val
          }else{
            system_data %>% 
              pull(report_alias)->system_name_val
          }
          
          
          
          if(length(unique(dfnew3$Sensors)) == 1){
            cat(paste0("ONE"))
            
            ggplot(data = dfnew3, aes(mean_vector_mean, Sensor_height, color = abb_month, group = abb_month)) +
              geom_point() -> wv_plot_ini
          } else {
            ggplot(data = dfnew3, aes(mean_vector_mean, Sensor_height, color = abb_month, group = abb_month)) -> wv_plot_ini
          }
          
          wv_plot_ini +
            geom_smooth(aes(group = abb_month,color = abb_month), se = FALSE, method = "lm",size=2) +
            labs(title = system_name_val,
                 y = "Height Above Ground [m]",
                 x = "Vector Mean Wind Direction [\u00b0]",
                 col = "Month",
                 fill = "Sensors",
                 subtitle="Wind Veer Plot") +
            scale_shape_manual(values = c(4))+
            scale_x_continuous(expand = c(0, 0), limits = c(min_x,max_x+brk_x),breaks = seq(min_x,max_x+brk_x,brk_x))+
            scale_y_continuous(
              limits = c(
                plyr::round_any(min_y, brk_y, floor) ,
                plyr::round_any(max_y, brk_y, ceiling)
              ),
              breaks = seq(
                plyr::round_any(min_y, brk_y, floor),
                plyr::round_any(max_y, brk_y, ceiling),
                brk_y
              )
            ) +
            theme_minimal() +
            scale_color_manual(values = mycolors2()) +
            theme(
              legend.position = "right",
              
              # Decreased axis ticks font size
              axis.text = element_text(face = "bold", size = 14, color = "#414141"),
              
              # Title and subtitle resized
              plot.title = element_markdown(face = "bold", size = 20),
              plot.subtitle = element_text(face = "bold", size = 14, color = "#414141"),
              
              # Axis labels resized
              axis.title = element_text(face = "bold", size = 15),
              
              # Legend resized
              legend.text = element_text(face = "bold", size = 13),
              legend.title = element_text(face = "bold", size = 15),
              
              panel.grid.major = element_line(color = "#F1F1F1", size = 0.7),
              panel.grid.minor = element_line(color = "#F1F1F1", size = 0.3),
              
              legend.key = element_rect(fill = "white", color = "white"),
              panel.background = element_rect(fill = "#FFFFFF88", color = "white", size = 1),
              legend.background = element_rect(fill = "#FFFFFF88"),
              panel.border = element_rect(color = "black", fill = NA, size = 1),
              plot.background = element_rect(color = "black", size = 0.4),
              
              axis.line = element_line(colour = "black", size = 0.5, linetype = "solid")
            ) -> windveer
          
          # Optional: further fine-tuning background/border if needed
          windveer +
            theme(
              panel.border = element_rect(color = "black", fill = NA, size = 0.4),
              plot.background = element_rect(color = "black", size = 0.4)
            ) -> windveer
          
          
        },
        error = function(e) {
          # return a safeError if a parsing error occurs
          ggplot() +
            labs(title = "Please Select Wind Direction") -> windveer
          print("Verical Wind Veer Plot failed")
          cat("ERROR :",conditionMessage(e), "\n")
        }
      )
      
      windveer
    })
    
    
    #######################################################################################
    
    output$wind_veer_rose_plot <- renderPlot({
      
      
      
      print("winddata_cleaned")
      
      # Read and process raw data
      # data_read_sensors() %>%
      #   raw_with_mean() %>%
      #   dplyr::select(c(date_time, all_of(contains(c("WS", "ws", "WD", "wd"))))) %>%
      #   add_all_cols_for_direction() -> df
      # 
      # 
      # # Separate date_time and numeric conversion
      # df %>%
      #   select(date_time) %>%
      #   mutate(time_window = row_number()) -> df1
      # 
      # df %>%
      #   select(-date_time) %>%
      #   mutate_if(is.character, as.numeric) %>%
      #   mutate_all(~ifelse(is.nan(.), NA, .)) %>%
      #   mutate(time_window = row_number()) -> df2
      # 
      # # Join back and remove temporary column
      # df1 %>%
      #   left_join(df2) %>%
      #   select(-time_window) -> df_cleaned
      # 
      # # Remove columns that are all NA
      # all_na <- function(x) any(!is.na(x))
      # df_cleaned %>%
      #   select_if(all_na) -> winddata_mean1_rose
      
      
      
      windveer <- NULL
      
      mycolors2 <<- function(){
        
        mycolors2 <- c("#4682B4","#DC143C","#228B22","#663399","#FF8C00","#696969","#FFD700",
                       "#6495ED","#FF69B4","#8FBC8F","#52143D","#FFA07A","#A9A9A9","#6A5ACD",
                       "#C71585","#FF00FF","#BA55D3","#0000FF", "#5F9EA0","#00FFFF","#000000",
                       "#1D3F52","#BDB76B","#A0522D","#8B0000","#4682B4","#DC143C","#228B22",
                       "#663399","#FF8C00","#696969","#FFD700","#6495ED","#FF69B4","#8FBC8F",
                       "#52143D","#FFA07A","#A9A9A9","#6A5ACD","#C71585","#FF00FF","#BA55D3",
                       "#0000FF", "#5F9EA0","#00FFFF","#000000","#1D3F52","#BDB76B","#A0522D","#8B0000")
        
      }
      
      # dcrfun_month1 <- function(yr,month, dt_freq){
      #   yr %>%
      #     unique() -> yr
      #   
      #   month %>%
      #     unique() -> tst
      #   
      #   substring(tst, 1,3) -> tst1
      #   match(tst1,month.abb) -> mnt
      #   
      #   
      #   yr %>%
      #     leap_or_not() -> lp_yr
      #   
      #   if(lp_yr == "leap"){
      #     tibble("month1" = seq(1:12),
      #            "Days" = c(31, 29, 31, 30,
      #                       31, 30, 31, 31,
      #                       30, 31, 30, 31)) %>%
      #       mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
      #     
      #     total_possible %>%
      #       filter(month1 == mnt) %>%
      #       pull(TotPossible) -> andcr
      #     
      #   } else {
      #     tibble("month1" = seq(1:12),
      #            "Days" = c(31, 28, 31, 30,
      #                       31, 30, 31, 31,
      #                       30, 31, 30, 31)) %>%
      #       mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
      #     
      #     total_possible %>%
      #       filter(month1 == mnt) %>%
      #       pull(TotPossible) -> andcr
      #   }
      #   andcr
      # }
      # 
      # dt_freq <- function(){
      #   winddata_mean1_rose %>%
      #     slice(1:2) %>%
      #     dplyr::select(date_time) -> wdat_ts
      #   
      #   wdat_ts %>%
      #     mutate(dt2 = lead(date_time)) %>%
      #     slice(1) %>%
      #     mutate(diff = difftime(dt2 , date_time, units = "secs")) %>%
      #     pull(diff) %>%
      #     as.numeric() -> diffcheck
      #   
      #   winddata_mean1_rose %>%
      #     mutate(year = date_time %>% year()) %>%
      #     pull(year) %>%
      #     unique() -> years
      #   
      #   if(diffcheck > 700){
      #     var_dcr <- 1
      #   } else {
      #     var_dcr <- 6
      #   }
      #   
      #   var_dcr
      # }
      # 
      # leap_or_not <- function(year){
      #   if((year %% 4) == 0) {
      #     if((year %% 100) == 0) {
      #       if((year %% 400) == 0) {
      #         "leap"
      #       } else {
      #         "notleap"
      #       }
      #     } else {
      #       "leap"
      #     }
      #   } else {
      #     "notleap"
      #   }
      # }
      # 
      # dcrfun_month <- function(yr,month, vdp, dt_freq){
      #   yr %>%
      #     unique() -> yr
      #   
      #   month %>%
      #     unique() -> tst
      #   
      #   substring(tst, 1,3) -> tst1
      #   match(tst1,month.abb) -> mnt
      #   
      #   
      #   yr %>%
      #     leap_or_not() -> lp_yr
      #   
      #   if(lp_yr == "leap"){
      #     tibble("month1" = seq(1:12),
      #            "Days" = c(31, 29, 31, 30,
      #                       31, 30, 31, 31,
      #                       30, 31, 30, 31)) %>%
      #       mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
      #     
      #     total_possible %>%
      #       filter(month1 == mnt) %>%
      #       pull(TotPossible) -> andcr
      #     
      #   } else {
      #     tibble("month1" = seq(1:12),
      #            "Days" = c(31, 28, 31, 30,
      #                       31, 30, 31, 31,
      #                       30, 31, 30, 31)) %>%
      #       mutate("TotPossible" = Days * 24 * dt_freq) -> total_possible
      #     
      #     total_possible %>%
      #       filter(month1 == mnt) %>%
      #       pull(TotPossible) -> andcr
      #   }
      #   
      #   ((vdp/andcr)*100) %>% round(2) %>%
      #     return()
      #   
      # }
      # 
      # check_col_na <- function(vec){
      #   all(is.na(vec)) -> tf
      #   if(tf == T){
      #     "ignore"
      #   } else if(tf == F) {
      #     "keep"
      #   } else {
      #     "undefined"
      #   }
      # }
      # 
      # wd_avg_month_year <- function(x,y){
      #   
      #   x %>% check_col_na() -> xk
      #   y %>% check_col_na() -> yk
      #   
      #   if(xk == "keep" & yk == "keep") {
      #     tibble(ws = x,
      #            wd = y) %>%
      #       mutate(uw = -ws * sin(2*pi*wd/360)) %>%
      #       mutate(vw = -ws * cos(2*pi*wd/360)) %>%
      #       pivot_longer(c("uw","vw")) %>%
      #       group_by(name) %>%
      #       summarise(mean = value %>% mean(na.rm = T)) %>%
      #       pivot_wider(names_from = name, values_from = mean) %>%
      #       mutate(wd_avg = (atan2(uw, vw) *360/2/pi) +180) %>%
      #       pull(wd_avg) -> wdavg
      #   } else {
      #     NA -> wdavg
      #   }
      #   wdavg
      # }
      # wd_avg_table <- function(){
      #   winddata_mean1_rose %>%
      #     colnames() %>%
      #     enframe() -> names
      #   
      #   names %>%
      #     mutate(l1 = value %>%  str_detect("^ws")) %>%
      #     filter(l1 == T) %>%
      #     # mutate(l2 = value %>%  str_detect("vws")) %>%
      #     # filter(l2 == F) %>%
      #     mutate(l3 = value %>%  str_detect("mean")) %>%
      #     filter(l3 == T) %>%
      #     # mutate(l4 = value %>%
      #     #          detect_sensor_type()) %>%
      #     # filter(l4 == T) %>%
      #     mutate(wsnum = value %>% parse_number()) %>%
      #     dplyr::select(value, wsnum) -> ws_cols
      #   
      #   names %>%
      #     mutate(l1 = value %>%  str_detect("wd")) %>%
      #     filter(l1 == T) %>%
      #     mutate(l1 = value %>%  str_detect("mean")) %>%
      #     filter(l1 == T) %>%
      #     mutate(wdnum = value %>% parse_number()) %>%
      #     dplyr::select(value, wdnum) -> wd_cols
      #   
      #   wd_tab_list <- function(num, wd_cols, ws_cols) {
      #     wd_cols %>%
      #       slice(num) -> wd
      #     wd$value -> wds
      #     ws_cols %>%
      #       mutate(differ = (wsnum - wd$wdnum) %>% abs()) %>%
      #       arrange(differ) %>%
      #       slice(1) %>%
      #       dplyr::select(1) %>%
      #       as_vector() %>%
      #       unname() -> wss
      #     tibble(wd = wds, ws = wss) -> dat
      #     dat %>% return()
      #   }
      #   
      #   1:nrow(wd_cols) %>%
      #     map_dfr(wd_tab_list, wd_cols, ws_cols) -> wdavgdata
      #   
      #   return(wdavgdata)
      # }
      # 
      # 
      # 
      # generate_tab_function <- function(tabdata,ws_sel){
      #   tabdata %>%
      #     pull(ws_sel) %>%
      #     mean(na.rm = T) -> simple_mean
      #   tibble(month = month.abb,
      #          month_size = c(31, 28.24, 31, 30,
      #                         31, 30, 31, 31,
      #                         30, 31, 30, 31)) -> month_size_df
      #   tabdata %>%
      #     rename("ws" = ws_sel) %>%
      #     mutate(year = date_time %>% lubridate::year()) %>%
      #     mutate(month = date_time %>% lubridate::month(label = T)) %>%
      #     group_by(month) %>%
      #     summarise(mean = ws %>% mean(na.rm = T),
      #               vdp = length(which(!is.na(ws))), .groups = 'drop') %>%
      #     ungroup() %>%
      #     mutate(valid_days = vdp/144) %>%
      #     left_join(month_size_df, by = "month") %>%
      #     mutate(cf = valid_days/month_size) %>%
      #     mutate(cf = ifelse(cf > 1,1,cf)) %>%
      #     mutate(month_size_cf = month_size*cf) %>%
      #     mutate(monthsize_x_mean = month_size * mean) %>%
      #     mutate(monthsize_x_cf_mean = month_size * mean * cf) -> tab_alldata
      #   tab_alldata %>%
      #     pull(month_size) %>% na.omit() %>%
      #     sum() -> total_month_size
      #   tab_alldata %>%
      #     pull(month_size_cf) %>% na.omit() %>%
      #     sum() -> total_month_size_cf
      #   tab_alldata %>%
      #     pull(monthsize_x_mean) %>% na.omit() %>%
      #     sum() -> total_monthsize_x_mean
      #   tab_alldata %>%
      #     pull(monthsize_x_cf_mean) %>% na.omit() %>%
      #     sum() -> total_monthsize_x_cf_mean
      #   total_monthsize_x_mean/total_month_size -> momm_without_cf
      #   total_monthsize_x_cf_mean/total_month_size_cf -> momm_with_cf
      #   
      #   return(list(simple_mean= simple_mean,momm_without_cf = momm_without_cf, momm_with_cf = momm_with_cf))
      # }
      # 
      # #Wind veer plot----
      # # incProgress(progress_bar_number(), detail = "Vertical Wind Veer Plot")
      tryCatch(
        {
      #     monthly_stats <- function(){
      #       regexp <- "[[:digit:]]+"
      #       
      #       slice_row <- function(i,df, df2){
      #         df %>%
      #           slice(i) -> singlerow
      #         
      #         singlerow %>%
      #           pull(x) -> wd_sen
      #         
      #         singlerow %>%
      #           pull(ws) -> wd_pair_ws
      #         
      #         df2 %>%
      #           dplyr::select(c("date_time", wd_sen, wd_pair_ws)) %>%
      #           rename("var" = wd_sen) %>%
      #           rename("hws" = wd_pair_ws) -> scalar_vec_break
      #         
      #         scalar_vec_break %>%
      #           mutate(var = ifelse(is.na(hws), NA, var)) %>%
      #           #dplyr::select(c("date_time", "var")) %>%
      #           mutate(year = date_time %>% year()) %>%
      #           mutate(month = date_time %>% lubridate::month(label = TRUE, abbr = FALSE)) %>%
      #           mutate(month1 = date_time %>% lubridate::month()) -> tabdat1_an
      #         
      #         tabdat1_an %>%
      #           as_tibble() %>%
      #           group_by(year, month, month1) %>%
      #           summarise(vector_pdp = n(),
      #                     vector_vdp = length(which(!is.na(var))),
      #                     vector_mean = wd_avg_month_year(hws, var),
      #           )  %>%
      #           mutate(vector_DCR = dcrfun_month(year,month, vector_vdp, dt_freq()))  %>%
      #           mutate(vector_DRR = ((vector_vdp / vector_pdp * 100) %>% round(2))) %>%
      #           dplyr::select(year, month, vector_pdp, vector_vdp, vector_DCR, vector_DRR, vector_mean) %>%
      #           #dplyr::select(year,month, pdp, vdp, DCR, DRR, Mean, Median, Min, Max, StdDev) %>%
      #           ungroup() -> antats1
      #         
      #         antats1 %>%
      #           mutate(dffrea = dt_freq()) %>%
      #           mutate(ans = pmap(list(year, month, dffrea), dcrfun_month1) %>% unlist()) %>%
      #           pull(ans) %>% sum(na.rm = T)  -> alldat_dcr
      #         
      #         tabdat1_an %>%
      #           mutate(sl = 1) %>%
      #           group_by(sl) %>%
      #           summarise(year = "All data",
      #                     vector_pdp = n(),
      #                     vector_vdp = length(which(!is.na(var))),
      #                     vector_mean = wd_avg_month_year(hws, var),
      #           ) %>%
      #           mutate(vector_DCR = ((vector_vdp / alldat_dcr) * 100) %>% round(2)) %>%
      #           mutate(vector_DRR = ((vector_vdp / vector_pdp * 100) %>% round(2))) %>%
      #           dplyr::select(year, vector_pdp, vector_vdp, vector_DCR, vector_DRR, vector_mean) %>%
      #           ungroup() -> antats2
      #         
      #         antats1 %>%
      #           mutate(year = year %>% as.character()) %>%
      #           bind_rows(antats2) %>%
      #           mutate(Sensor = wd_sen) -> annualstats
      #         
      #         return(annualstats)
      #       }
      #       
      #       
      #       winddata_mean1_rose %>% colnames() -> cn
      #       wd_avg_table()
      #       #input$wind_dir_wv
      #       tibble(x = cn) %>%
      #         mutate(l1 = x %>% str_detect("mean")) %>%
      #         filter(l1 == T) %>%
      #         mutate(l2 = x %>% str_detect("[/]")) %>%
      #         filter(l2 == F) %>%
      #         mutate(num = 1:n()) %>%
      #         left_join(wd_avg_table(), by = c("x" = "wd")) %>%
      #         filter(grepl("wd", x)) -> month_stats_df
      #       
      #       winddata_mean1_rose %>%
      #         select(date_time, all_of(c(month_stats_df$x, month_stats_df$ws))) -> df_mod
      #       
      #       
      #       df_mod %>% na.omit()->df_mod_1
      #       
      #       1:nrow(month_stats_df ) %>% map_dfr(slice_row, month_stats_df, df_mod_1) -> mnstats
      #       
      #       
      #       
      #       mnstats[] <- Map(function(x) replace(x, is.infinite(x), NA), mnstats)
      #       
      #       mnstats %>%
      #         mutate(Sensor = Sensor %>%
      #                  sensor_rename()) %>%
      #         mutate_if(is.numeric, round, 2) %>%
      #         dplyr::select(Sensor, everything(), -(vector_pdp)) %>%
      #         rename("Sensors" = Sensor,
      #                "Year" = year,
      #                "Month" = month,
      #                "Vector VDP" = vector_vdp,
      #                "Vector DCR" = vector_DCR,
      #                "Vector DRR" = vector_DRR,
      #                "Vector Mean" = vector_mean) %>%
      #         mutate_at(vars(-c(Sensors, Year, Month)),
      #                   function(x){
      #                     ifelse(is.nan(x),
      #                            as.numeric(NA),
      #                            x)
      #                   })
      #     }
      #     
      #     
      #     
      #     monthly_stats() -> monthly_stats
      #     
      #     
      #     
      #     monthly_stats %>%
      #       filter(grepl("WD", Sensors)) %>%
      #       filter(grepl("All data", Year)) %>%
      #       rename(mean_vector_mean = `Vector Mean`) %>%
      #       select(-Month) %>%
      #       mutate(
      #         Sensors = gsub("A$", "", Sensors),  # Remove trailing 'A'
      #         Sensor_height = as.numeric(str_extract(Sensors, "\\d+"))
      #       ) -> dfnew3
      #     
          
          # group_by(Year, Sensors) %>%
          # summarise(
          #   mean_vector_mean = mean(`Vector Mean`, na.rm = TRUE),
          #   .groups = "drop"
          # ) %>%
          #drop_na() -> testnew_year ->>testnew_year_super
          #
          # testnew_year %>%
          #   group_by(Year) %>%
          #   mutate(
          #     MinByYear = min(mean_vector_mean, na.rm = TRUE)
          #   ) -> testnew2_year
          #
          # testnew_year %>%
          #   mutate(
          #     Sensor_height = Sensors %>% parse_number(),
          #     mean_vector_mean = mean_vector_mean - MinByYear
          #   ) -> dfnew3
          #
          
          # Get all ws_* column names
          # ws_columns <- names(winddata_mean1_rose) %>%
          #   purrr::keep(~ grepl("^ws_", .))
          # 
          # # Apply the function to all ws columns
          # mom_results <- purrr::map(ws_columns, function(colname) {
          #   result <- generate_tab_function(winddata_mean1_rose, ws_sel = colname)
          #   tibble(
          #     sensor = colname,
          #     simple_mean = result$simple_mean,
          #     momm_without_cf = result$momm_without_cf,
          #     momm_with_cf = result$momm_with_cf
          #   )
          # }) %>%
          #   bind_rows()->mom_results
          # 
          # mom_results %>%
          #   left_join(wd_avg_table(), by = c("sensor" = "ws")) %>%
          #   mutate(sensor = coalesce(wd, sensor)) %>%   # Replace if match found, else keep original
          #   select(-wd) -> mom_results
          # 
          # mom_results <- mom_results %>%
          #   filter(!grepl("^ws", sensor)) %>%
          #   mutate(sensor = gsub("_a$", "", sensor))
          # 
          # 
          # mom_results_renamed <- mom_results %>%
          #   mutate(sensor = sensor %>%
          #            str_remove("^wd_") %>%              # Remove "wd_"
          #            str_remove("_mean$") %>%            # Remove "_mean"
          #            str_to_upper() %>%                  # Convert to uppercase
          #            str_replace("_", "") %>%            # Remove underscore between number and direction
          #            paste0("WD", ., " Mean")            # Prepend "WD", append " Mean"
          #   )
          # 
          # 
          # 
         browse_table_rec() %>% 
            collect()-> system_data
          if(is.na(system_data$report_alias)){
            system_data %>% 
              pull(title)->system_name_val
          }else{
            system_data %>% 
              pull(report_alias)->system_name_val
          }
          # 
          # 
          # dfnew3 <- dfnew3 %>%
          #   filter(grepl("All data", Year))
          # 
          # dfnew3 <- dfnew3 %>%
          #   left_join(mom_results_renamed, by = c("Sensors" = "sensor"))
          # 
          # 
          # 
          # 
          # df_plot <- dfnew3 %>%
          #   mutate(
          #     mean_vector_mean = as.numeric(mean_vector_mean),
          #     ws = as.numeric(`momm_with_cf`),
          #     θ  = mean_vector_mean * pi/180,
          #     # Compute Cartesian endpoints (zero degrees = North)
          #     xend = ws * sin(θ),
          #     yend = ws * cos(θ)
          #   ) %>%
          #   filter(!is.na(xend), !is.na(yend))
      
      
      
      username_rec()->receiver_email
      get_prsid()->get_prsid

      dir_path <- file.path("session", receiver_email, get_prsid, "windveer_tab")
      
      file_path <- file.path(dir_path,"df_plot.parquet")
      df_plot <- read_parquet(file_path)
      
          if (nrow(df_plot) > 1) {
            # build your polar‐style grid manually
            max_r <- ceiling(max(df_plot$ws, na.rm = TRUE))
            rings <- pretty(c(0, max_r), n = 5)
            angles <- seq(0, 330, by = 30)
            
            grid <- ggplot() +
              # concentric circles
              geom_circle(data = data.frame(r = rings),
                          aes(x0 = 0, y0 = 0, r = r),
                          colour = "#DDDDDD") +
              
              # radial grid‐lines (dashed or solid)
              geom_segment(
                data = data.frame(angle = angles),
                aes(
                  x    = 0,
                  y    = 0,
                  xend = max_r * sin(angle * pi/180),
                  yend = max_r * cos(angle * pi/180)
                ),
                colour   = "#DDDDDD",
                linetype = "dashed"
              ) +
              
              # your existing degree‐labels
              annotate("text",
                       x     = (max_r + .2) * sin(angles * pi/180),
                       y     = (max_r + .2) * cos(angles * pi/180),
                       label = paste0(angles, "°"),
                       size  = 3
              ) +
              
              # your existing speed‐rings labels
              annotate("text",
                       x     = rings,
                       y     = -0.3,
                       label = paste0(rings, "m/s"),
                       size  = 3,
                       vjust = 1
              ) +
              
              coord_fixed() +
              theme_void()
            
            # overlay straight spokes + matching points
            final <- grid +
              geom_segment(data = df_plot,
                           aes(x = 0, y = 0, xend = xend, yend = yend, color = factor(Sensor_height)),
                           arrow = arrow(length = unit(0.15, "cm")), size = 1) +
              geom_point(data = df_plot,
                         aes(x = xend, y = yend, color = factor(Sensor_height)),
                         size = 3) +
              
              scale_color_manual(values = mycolors2()) +
              labs(
                title = paste0(system_name_val),
                subtitle="Mean Windspeed and Direction Plot",
                color = "Sensor Height [m]"
              )+
              
              
              scale_color_manual(values = mycolors2())+
              theme(
                
                # if you have multiple legends or a box around the whole legend block:
                legend.box.background = element_rect(
                  colour = "black",
                  size   = 0.5
                ),
                
                # optional: tighten up padding inside that box
                legend.box.margin = margin(5, 5, 5, 5),
                legend.spacing      = unit(0.2, "cm"),
                
                
                plot.title = element_markdown(face = "bold", size = 20),
                plot.subtitle = element_text(face = "bold", size = 14, color = "#414141"),
                
                legend.text = element_text(face = "bold", size = 13),
                legend.title = element_text(face = "bold", size = 15),
                legend.key = element_rect(fill = "white", color = "white"),
                
                panel.background = element_rect(fill = "white", color = "black", size = 1),
                panel.border = element_blank(),
                #plot.background = element_rect(color = "black", size = 0.4),
                # plot.background = element_rect(fill = "white", color = "black", size = 1),
                # plot.margin = margin(t = 0, r = 0, b = 0, l = 0),
                
                axis.line = element_line(colour = "black", size = 0.5, linetype = "solid")
              )+
              guides(color = guide_legend(ncol = 2, byrow = FALSE))-> windveer
            
            # Optional: further fine-tuning background/border if needed
            # windveer +
            #   theme(
            #     panel.border = element_rect(color = "black", fill = NA, size = 0.4),
            #     plot.background = element_rect(color = "black", size = 0.4)
            #   ) -> windveer
          }
          
          else {
            warning("Not enough valid data to generate the Wind Veer plot.")
          }
          
          
        },
        error = function(e) {
          # return a safeError if a parsing error occurs
          ggplot() +
            labs(title = "Please Select Wind Direction") -> windveer
          print("Verical Wind Veer Rose Plot failed")
          cat("ERROR :",conditionMessage(e), "\n")
        }
      )
      
      windveer
      
      
    })
    
  }
  #
  # =================================================
  
  
  
  session$onSessionEnded(function() {
    dbDisconnect(windvista_con())
  })
  
}
# shinyApp(ui, server)
auth0::shinyAppAuth0(ui,server)
