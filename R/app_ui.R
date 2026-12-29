# ==============================
# UI ----
# ==============================
#' @import shiny
#' @import shinythemes
#' @import shinyjs
#' @import waiter
#' @import DT
#' @import shinyWidgets
#' @import shinyBS
#' @import waiter
#' @import shinycssloaders
#' @import htmltools
#' @import plotly
#' @import jsonlite
app_ui <- function() {
shiny::fluidPage(
  use_waiter(),
  use_hostess(),
  theme = shinytheme("flatly"),
  setBackgroundColor(color = c("#43cea2", "#185a9d"), gradient = "linear", direction = "bottom"),
  useShinyjs(),

      tags$script(HTML("
(function() {
  var token = null;
  var ids = [];
  var gestures = {};
  var sequence = 0;

  function register() {
    if (!window.Shiny || !window.jQuery) {
      setTimeout(register, 100);
      return;
    }

    // Distinguish real user interaction from programmatic updates.
    ['pointerdown', 'keydown', 'input'].forEach(function(type) {
      document.addEventListener(type, function(event) {
        if (!event.isTrusted) return;

        ids.forEach(function(id) {
          var el = document.getElementById(id);
          if (!el) return;

          var box = el.closest('.shiny-input-container');
          var dropdown = el.selectize && el.selectize.$dropdown[0];

          if (
            el === event.target ||
            el.contains(event.target) ||
            (box && box.contains(event.target)) ||
            (dropdown && dropdown.contains(event.target))
          ) {
            gestures[id] = Date.now();
          }
        });
      }, true);
    });

    window.jQuery(document).on(
      'shiny:inputchanged.settingsAuto',
      function(event) {
        var id = event.name;

        if (!gestures[id] || Date.now() - gestures[id] > 2000) return;

        delete gestures[id];
        var thisToken = token;

        setTimeout(function() {
          Shiny.setInputValue(
            'settings_user_override',
            {
              token: thisToken,
              id: id,
              sequence: ++sequence
            },
            {priority: 'event'}
          );
        }, 0);
      }
    );

    Shiny.addCustomMessageHandler('settings-probe', function(message) {
      if (token !== message.token) {
        token = message.token;
        gestures = {};
      }

      ids = Array.isArray(message.ids) ? message.ids : [message.ids];
      var thisIds = ids.slice();

      setTimeout(function() {
        if (token !== message.token) return;

        var controls = {};

        thisIds.forEach(function(id) {
          var el = document.getElementById(id);

          if (
            !el ||
            !window.jQuery(el).data('shiny-input-binding')
          ) return;

          var choices = [];

          if (el.tagName === 'SELECT') {
            choices = Array.from(el.options).map(function(o) {
              return o.value;
            });

            if (el.selectize) {
              var field = el.selectize.settings.valueField || 'value';

              choices = choices.concat(
                Object.keys(el.selectize.options).map(function(key) {
                  var value = el.selectize.options[key][field];
                  return value == null ? String(key) : String(value);
                })
              );
            }

            choices = Array.from(new Set(choices));

          } else {
            choices = Array.from(
              el.querySelectorAll('input[type=radio],input[type=checkbox]')
            ).map(function(o) {
              return o.value;
            });
          }

          controls[id] = {choices: choices};
        });

        Shiny.setInputValue(
          'settings_probe_result',
          {
            token: message.token,
            controls: controls
          },
          {priority: 'event'}
        );
      }, message.delay || 200);
    });
  }

  register();
})();
  ")),

  tags$head(
  tags$script(HTML("
    (function () {

      function fixFileInputs() {
        document.querySelectorAll('input[type=file]').forEach(
          function (input) {

            const button = input.closest('.btn-file');

            if (!button) return;

            // Keep the hidden input inside its Browse button.
            button.style.setProperty(
              'position', 'relative', 'important'
            );

            input.style.setProperty(
              'position', 'absolute', 'important'
            );
            input.style.setProperty(
              'top', '0', 'important'
            );
            input.style.setProperty(
              'left', '0', 'important'
            );
            input.style.setProperty(
              'width', '1px', 'important'
            );
            input.style.setProperty(
              'height', '1px', 'important'
            );
            input.style.setProperty(
              'opacity', '0', 'important'
            );
            input.style.setProperty(
              'pointer-events', 'none', 'important'
            );
          }
        );
      }

      // Inputs present when the page first loads.
      $(fixFileInputs);

      // Inputs subsequently created by renderUI().
      $(document).on('shiny:bound', fixFileInputs);

    })();
  "))
),

  tags$head(
    tags$title("MetaboCensoR"),
    tags$link(
      rel  = "icon",
      type = "image/png",
      href = "www/metabocensor_logo_web.png"
    ),
    tags$style(HTML("
    /* Main window headers only, excluding quick-stat numbers */
    .tab-content .col-sm-8 h3:not(.quick-stat-samples):not(.quick-stat-features),
    .tab-content .col-sm-8 h4 {
      color: #000000 !important;
      font-weight: 800 !important;
      text-shadow: 0 1px 10px rgba(255, 255, 255, 1);
    }

    /* Keep quick-stat original colors */
    .tab-content .col-sm-8 h3.quick-stat-samples {
      color: #EE2C2C !important;
      font-weight: 800 !important;
    }

    .tab-content .col-sm-8 h3.quick-stat-features {
      color: #3498db !important;
      font-weight: 800 !important;
    }
      .shiny-output-error-validation { color:#000 !important; font-size: 22px !important; font-weight:800 !important; padding:12px; }
      .highlight { background:#fff; border:2px solid #000; color:#000; padding:8px; border-radius:8px; font-weight:bold; }
      .nav-tabs>li>a { font-size: 20px; padding: 12px 18px; }
      .nav-tabs > li > a,
      .nav-tabs > li > a:focus,
      .nav-tabs > li > a:hover {
        color: #000 !important;
        opacity: 1 !important;
        border: 2px solid #000 !important;
        border-radius: 0 !important;
        margin-right: 1px !important;
        background: rgba(255,255,255,0.10) !important;
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:focus,
      .nav-tabs > li.active > a:hover{
        border: 4px solid #000 !important;
        background:#2c3e50 !important;
        color:#fff !important;
        border-color:#2c3e50 !important;
      }

      /* 1. Keep the outer container transparent so no white square appears */
      .html-widget.datatables {
        background-color: transparent !important;
      }

      /* 2. Only color the actual table once it is generated */
      table.dataTable {
      background-color: #ffffff !important;
      color: #2c3e50 !important;
      border-radius: 8px !important;
      border: 1px solid #dee2e6 !important;
    }

    .dataTables_wrapper {
      background-color: #ffffff !important;
      color: #2c3e50 !important;
      border-radius: 8px !important;
      padding: 4px !important;
      overflow-x: auto !important;
    }

      /* 3. Ensure the search box and pagination stay visible against the gradient */
      .dataTables_wrapper .dataTables_length,
      .dataTables_wrapper .dataTables_filter,
      .dataTables_wrapper .dataTables_info,
      .dataTables_wrapper .dataTables_paginate {
        color: #000000 !important;
        font-weight: bold;
        padding: 5px;
      }

      /* input box created during editing */
      .dataTables_wrapper input,
      .dataTables_wrapper textarea {
        background-color: #ffffff !important;
        color: #000000 !important;
        -webkit-text-fill-color: #000000 !important;
        caret-color: #000000 !important;
      }

      /* 4. Ensure Tooltip is 100% solid and readable */
      .tooltip {
        opacity: 1 !important; /* Forces the outer wrapper to be solid */
      }
      .tooltip.show { opacity: 1 !important; }

      .tooltip-inner {
        background-color: #2c3e50 !important; /* Solid dark blue-gray */
        opacity: 1 !important;               /* Forces the inner box to be solid */
        color: #ffffff !important;
        font-size: 15px !important;
        text-align: left !important;
        max-width: 450px !important;
        border: 2px solid #ffffff;            /* Slightly thicker border helps it pop */
        border-radius: 4px;
        box-shadow: 0 4px 12px rgba(0,0,0,0.3); /* Adds depth over the gradient */
      }

      /* Optional: Make the little arrow solid too */
      .tooltip .tooltip-arrow::before {
        opacity: 1 !important;
        border-top-color: #2c3e50 !important;
        border-right-color: #2c3e50 !important;
      }

      :root{
        --cornerW: 110px;
        --logoH:   120px;
        --headerH: 125px;
        --tabsDown: 35px;
      }
      #corner_logo{
        position: absolute;
        top: 3px;
        left: 12px;
        z-index: 99999;
        pointer-events: auto;
      }
      #corner_logo img{
        height: var(--logoH);
        width: auto;
        filter: drop-shadow(0 2px 6px rgba(0,0,0,0.25));
        display: block;
      }
      .tabbable > .nav-tabs{
        padding-left: calc(var(--cornerW) + 20px);
        min-height: var(--headerH);
        padding-top: var(--tabsDown);
        padding-bottom: 10px;
        margin: 0;
        border-bottom: 0 !important;
        background: transparent;
      }
      .tabbable > .tab-content{ padding-top: 10px; border-top: 0 !important; }
      .nav-tabs{ border-bottom: 0 !important; box-shadow: none !important; background-image: none !important; }

      .app-footer{
        position: fixed; left:0; right:0; bottom:0;
        text-align:center;
        font-size: 12px; line-height: 1.2;
        padding: 2px 6px;
        opacity: 0.75;
        background: rgba(255,255,255,0.65);
        border-top: 0px;
        z-index: 9999;
      }
      .app-footer .footer-text{ color: red; font-weight: 600; }
      .app-footer a.footer-link{ color: blue; font-weight: 700; text-decoration: none; }
      .app-footer a.footer-link:hover{ text-decoration: underline; }
      body{ padding-bottom: 22px; }

      .btn-gray-red {
        background-color: #ecf0f1 !important;
        color: #2c3e50 !important;
        border-color: #000000 !important;
        border-width: 2px !important;
      }

      /* 2. HOVER state when inactive (Slightly darker gray) */
      .btn-gray-red:hover {
        background-color: #e1e8ed !important;
      }

      /* 3. ACTIVE/CLICKED state (Danger Red from Flatly theme) */
      .btn-gray-red.active,
      .btn-gray-red:active,
      .btn-gray-red.active:hover {
        background-color: #e74c3c !important;
        color: white !important;
        border-color: #c0392b !important;
        box-shadow: inset 0 3px 5px rgba(0,0,0,0.2) !important;
      }

      /* 1. Make the container for the loading bar taller */
    .progress.shiny-file-input-progress {
      height: 20px !important;        /* Increase this number to make it even thicker */
      margin-top: 10px !important;    /* Adds a little breathing room above the bar */
      border-radius: 5px !important;  /* Softens the edges */
    }

    /* 2. Make the moving line inside and its text fit the new height */
    .progress.shiny-file-input-progress .progress-bar {
      line-height: 20px !important;   /* Keeps the text vertically centered */
      font-size: 16px !important;     /* Makes the 'Upload complete' text larger */
      font-weight: bold !important;
    }

    "))
  ),

  div(
    id = "corner_logo",
    tags$a(
      href   = "https://github.com/plyush1993/MetaboCensoR",
      target = "_blank",
      tags$img(
        src = "www/metabocensor_logo.png",
        alt = "MetaboCensoR logo"
      )
    )
  ),

  div(class = "app-footer", HTML('
    <span class="footer-text">by Plyushchenko I.V.</span>
    <span class="footer-sep">&nbsp;|&nbsp;</span>
    <span class="footer-text">GPLv3</span>
    <span class="footer-sep">&nbsp;|&nbsp;</span>
     <a id="latest-release-link"
     class="footer-link"
     href="https://github.com/plyush1993/MetaboCensoR/releases/latest"
     target="_blank">v. </a>
    <span class="footer-sep">&nbsp;|&nbsp;</span>
    <a class="footer-link" href="https://doi.org/10.64898/2026.07.02.735197" target="_blank">Publication</a>

    <script>
    fetch("https://api.github.com/repos/plyush1993/MetaboCensoR/releases/latest")
      .then(function(response) {
        if (!response.ok) throw new Error("GitHub release request failed");
        return response.json();
      })
      .then(function(data) {
        var link = document.getElementById("latest-release-link");
        if (link && data.tag_name) {
          link.textContent = "v. " + data.tag_name;
          if (data.html_url) {
            link.href = data.html_url;
          }
        }
      })
      .catch(function(error) {
        var link = document.getElementById("latest-release-link");
        if (link) {
          link.textContent = "Latest release";
          link.href = "https://github.com/plyush1993/MetaboCensoR/releases/latest";
        }
      });
  </script>

  ')),

  tabsetPanel(id = "tabs",

    # =========================
    # TAB 0: Upload Data
    # =========================
    tabPanel("Upload Data", value = "upload",
      sidebarLayout(
        sidebarPanel(
          h3(class = "highlight", "Upload"),
          div(style = "display: flex; align-items: center; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          selectInput(
            "data_type0", "Data table type:",
            choices = c(
              "mzMine"   = "mzmine",
              "xcms"     = "xcms",
              "MS-DIAL"  = "msdial",
              "Generic"  = "default"
            ),
            selected = "mzmine"
          ),
              ),
              actionButton(
                inputId = "btn",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 10px; margin-top: -40px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btn",
                title = "<b>Choose peak table type and then select specified columns</b><br><br>Examples of accessible data are provided in the GitHub repository (see details in About Tab)<br><br>Try the Example dataset by clicking the button to overview the functionality<br><br>Note: Missing and non-numeric values in selected sample-intensity columns are replaced with zero<br><br>Note: for xcms type rt column is automatically converted to min",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          fileInput("file0", "Upload Peak Table (*.csv)", accept = ".csv"),
          tags$hr(),
          h3(class = "highlight", "Global parsing settings"),
          uiOutput("global_controls0"),
                    div(
            style = "display: flex; align-items: center; margin-bottom: 12px;",
            div(
              style = "margin-bottom: -15px;",
              materialSwitch("limit_table_preview", "Limit table previews", FALSE, status = "danger")
            ),
            actionButton(
              inputId = "btn_limit_preview",
              label = "?",
              class = "btn-primary btn-xs",
              style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: -5px;"
            ),
            tags$style(HTML("
              .tooltip-inner {
                text-align: left;
                font-size: 16px;
                max-width: 550px;
              }
            ")),
            bsTooltip(
              id = "btn_limit_preview",
              title = "<b>Limit table previews</b><br><br>Display only the first rows and columns of preview tables to reduce memory use and improve responsiveness with large datasets<br><br>Calculations and downloaded results still use the full data",
              placement = "right",
              trigger = "click",
              options = list(container = "body", html = TRUE)
            )
          ),
          conditionalPanel(
            condition = "input.limit_table_preview",
            helpText("Performance mode: limited table previews. Calculations are unchanged.")
          ),
          tags$hr(),
          actionButton("clear_shared", "Clear dataset", class = "btn btn-warning"),
          tags$hr(),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          actionButton("load_example", "Example dataset", class = "btn btn-info", icon = icon("upload"))
              ),
              actionButton(
                inputId = "btned",
                label = "?",
                class = "btn-primary btn-xs",
                style = "position: absolute; top: 12px; left: 170px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btned",
                title = "<b>Example Dataset</b><br><br>If use this example, run the Blank filter first to save memory for further steps. You can keep all parameters by default.<br><br>The LC-MS profiling dataset, described in the study [DOI: 10.1021/acs.analchem.4c05577] (see details in About Tab). <br><br>Briefly, methanol extracts from the plant ashwagandha [<i>Withania somnifera</i> (L.) Dunal] together with blanks were analyzed on Thermo Q-Exactive Plus Orbitrap in DDA positive mode. Raw mzML files were then processed in mzMine in default pre-settings for UPLC-DDA.",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          tags$hr(),
                    h3(class = "highlight", "Analysis settings"),

          div(
            style = "position: relative; margin-bottom: 15px;",

            fileInput(
              "settings_json",
              "Import analysis settings (.json):",
              accept = ".json"
            ),

            actionButton(
              inputId = "btn_settings_help",
              label = "?",
              class = "btn-primary btn-xs",
              style = paste0(
                "position: absolute; top: 0px; left: 215px;",
                "border-radius: 50%; width: 22px; height: 22px;",
                "padding: 0; line-height: 1; font-size: 12px;"
              )
            ),

            bsTooltip(
              id = "btn_settings_help",
              title = paste0(
                "<b>Import analysis settings</b><br><br>",

                "Upload your peak table, import the JSON file, ",
                "then check the import report.<br><br>",

                "<b>Restored settings:</b><br>",
                "Filter switches, thresholds, evaluation modes, ",
                "compatible column/group selections, manual labels, ",
                "and embedded auxiliary CSV files.<br><br>",

                "<b>Peak tables and MGF files:</b><br>",
                "These must be uploaded separately.<br><br>",

                "<b>Automatic restoration:</b><br>",
                "Available settings are restored immediately. ",
                "Selections requiring an MGF, metadata file, or final table ",
                "are restored automatically when those inputs become available.<br><br>",

                "<b>Different groups or columns:</b><br>",
                "Choose replacements manually if saved names do not match ",
                "the new dataset. Your manual choices are preserved.<br><br>",

                "<b>Filters are not run automatically.</b><br>",
                "Review the settings and apply the required steps."
              ),
              placement = "right",
              trigger = "click",
              options = list(
                container = "body",
                html = TRUE
              )
            )
          ),

          uiOutput("settings_import_report")
        ),

mainPanel(
  uiOutput("upload_tab_error"),
  conditionalPanel(
    condition = "!output.sharedUploaded",

    div(
      style = "
        background: rgba(255,255,255,0.92);
        border: 2px solid #2c3e50;
        border-radius: 14px;
        padding: 35px 40px;
        margin-top: 20px;
        text-align: center;
        box-shadow: 0 4px 15px rgba(0,0,0,0.15);
      ",

      h2(
        "Welcome to MetaboCensoR",
        style = "
          margin-top: 0;
          font-weight: 800;
          color: #2c3e50;
        "
      ),

      tags$p(
        "Shiny App for filtering redundant features in LC-MS",
        style = "
          font-size: 18px;
          color: #555;
          margin-top: 10px;
          margin-bottom: 25px;
        "
      ),

       tags$img(
        src = "www/toc.png",
        alt = "MetaboCensoR workflow from raw LC-MS data to filtered features",
        style = "display: block; width: 700px; max-width: 100%; height: auto; margin: 16px auto;"
      ),

      tags$hr(),

      div(
        style = "
          font-size: 17px;
          line-height: 1.7;
          color: #2c3e50;
          margin-top: 25px;
        ",

        tags$p(
          icon("file-arrow-up"),
          HTML(
            "&nbsp; <b>Upload</b> a peak table using the controls on the left to begin."
          )
        ),

        tags$p(
          icon("flask"),
          HTML(
            "&nbsp; Or use the <b>Example dataset</b> to explore the workflow."
          )
        ),

        tags$p(
          icon("circle-info"),
          HTML(
            '&nbsp; See the
             <a href="#" onclick="$(\'a[data-value=help]\').tab(\'show\'); return false;">
             <b>About</b> tab
             </a> for more information.'
          )
        ),

        div(
    style = "
      font-size: 14px;
      line-height: 1.5;
      color: #555;
      background-color: #f8f9fa;
      border-left: 4px solid #e67e22;
      padding: 10px 14px;
      margin-top: 20px;
      border-radius: 3px;
    ",
    icon("triangle-exclamation", style = "color: #e67e22;"),
    HTML(
      '&nbsp; <b>Note:</b> The web version is subject to both memory usage and credit limits.
       For larger datasets or unlimited local use, see the
       <a href="https://github.com/plyush1993/MetaboCensoR#launch-the-app-rocket" target="_blank" rel="noopener noreferrer">
       <b>documentation</b>
       </a> for GUI or standalone installation instructions.'
    )
  )

      )
    )
  ),

  # Existing upload outputs
  uiOutput("quick_stats_ui"),
  uiOutput("shared_header"),
  DTOutput("shared_preview"),

  conditionalPanel(
    condition = "output.sharedUploaded",
    h4("Detected Sample Columns:"),
    DTOutput("sample_list_table")
  )
)
      )
    ),

    # =========================
    # TAB 1: Blank Filters
    # =========================
    tabPanel("Blank Filters", value = "blank",
      sidebarLayout(
        sidebarPanel(
          h3(class = "highlight", "Sample Label"),
          #helpText("Labels are parsed from sample column names (or uploaded). Used to select Media/Blank groups."),
           div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          radioButtons("label_source", "Label source:",
                       c("From sample names (by token)" = "from_rows",
                         "From metadata CSV (match by sample name)" = "from_metadata",
                         "From custom CSV (1 column, no header)" = "from_custom",
    "Manual editable table" = "manual"),
                       selected = "from_rows")
              ),
              actionButton(
                inputId = "btnl2",
                label = "?",
                class = "btn-primary btn-xs",
                style = "position: absolute; top: 0px; left: 100px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
          tags$hr(),
              bsTooltip(
                id = "btnl2",
                title = paste0(
  "<b>Choose Blank Label/Group source</b><br><br>",
  "<b>From sample names:</b><br>",
  "Labels are generated from sample column names using token index and token separator. For example: Sample name -> Orbi_Sample_A.mzML; Separator:_; Token index:2; Resulting label: Sample<br><br>",
  "<b>From metadata CSV:</b><br>",
  "Upload a metadata table with column names, choose the sample-name column and the column to use as Label. Rows are matched by sample name. You can also clean sample name to remove file extension, suffixes, etc.<br><br>",
  "<b>From custom CSV:</b><br>",
  "Upload a one-column CSV without header. Label order must match sample column order<br><br>",
  "<b>Manual editable table:</b><br>",
  "The editable label table is filled from the current token-based labels. ",
  "Double-click cells in the <b>Label</b> column to manually correct group names"
),
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.label_source == 'from_rows' || input.label_source == 'manual'",
            numericInput("label_index", "Token index", value = 2, min = 1, step = 1),
            textInput("token_sep", "Token separator", value = "_")
          ),
          conditionalPanel(
            condition = "input.label_source == 'from_custom'",
            fileInput("meta_csv", "Upload labels CSV", accept = ".csv")
          ),

       conditionalPanel(
  condition = "input.label_source == 'from_metadata'",

  fileInput(
    "blank_metadata_csv",
    "Upload metadata CSV with column names",
    accept = ".csv"
  ),

  uiOutput("blank_metadata_sample_col_ui"),
  uiOutput("blank_metadata_label_col_ui"),

  prettyCheckbox(
    "blank_clean_metadata_names",
    "Clean sample names",
    value = TRUE,
    icon = icon("check"),
    status = "primary",
    animation = "jelly"
  ),

  conditionalPanel(
    condition = "input.blank_clean_metadata_names == true",

    selectizeInput(
      "blank_metadata_remove_suffixes",
      "Remove suffixes/extensions:",
      choices = c(
        ".mzML", ".mzXML", ".raw", ".RAW", ".lcd",
        ".wiff", ".WIFF", ".d", ".D",
        " Peak area", " Peak Area",
        " Peak height", " Peak Height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      selected = c(
        " Peak area", " Peak height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      multiple = TRUE,
      options = list(
        create = TRUE,
        createOnBlur = TRUE,
        placeholder = "Type custom suffix and press Enter"
      )
    )
  )
),

    conditionalPanel(
          condition = "input.label_source == 'manual'",
          div(
  style = "display: inline-flex; align-items: center; gap: 6px; margin-bottom: 10px;",

  actionButton(
  "apply_auto_labels_blank",
  label = tags$span(
    HTML("Fill editable table from<br>current token labels"),
    style = "line-height: 1.1;"
  ),
  class = "btn-primary",
  style = "
    font-size: 12px;
    padding: 4px 8px;
    line-height: 1.1;
    width: 145px;
    white-space: normal;
  "
),

  actionButton(
    inputId = "btn_apply_auto_labels_blank_help",
    label = "?",
    class = "btn-primary btn-xs",
    style = "
      border-radius: 50%;
      width: 22px;
      height: 22px;
      padding: 0;
      line-height: 1;
      font-size: 12px;
    "
  ),

  bsTooltip(
    id = "btn_apply_auto_labels_blank_help",
    title = paste0(
      "<b>Fill editable label table</b><br><br>",
      "This button fills the editable table using labels generated from sample names with the current token index and token separator<br><br>",
      "<b>How to edit:</b><br>",
      "Double-click a cell in the <b>Label</b> column, and change the group name<br><br>",
      "<b>Default behavior:</b><br>",
      "Labels are first generated from the sample-name parsing settings in this section<br><br>",
      "<b>Using raw sample names:</b><br>",
      "To start from the full raw sample names, enter a token index larger than the number of available tokens ",
      "In this case, the app falls back to the full sample name."
    ),
    placement = "right",
    trigger = "click",
    options = list(container = "body", html = TRUE)
  )
)
        ),

          prettyCheckbox("show_labels_table", "Show labels table", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),

          tags$hr(),
          h3(class = "highlight", "Blank / Media Removal"),

          div(style = "display: flex; align-items: center; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
                materialSwitch(
                  inputId = "enable_blank",
                  label = "Enable Blank filter",
                  value = FALSE,
                  status = "danger"
                )
              ),
              actionButton(
                inputId = "btn1",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 10px; margin-top: 0px"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btn1",
                title = "<b>Filter peaks by presence in Blank group(s)</b><br><br>Select Blank group(s) for removal (at least one)<br><br>By cutoff: keep if Mean(Blank group) < cutoff * Max(Mean(Other group(s))), the default is 0.1, meaning the blank signal should be less than 10% of the signal in the sample group in which it is the most abundant<br><br>Drop any: delete any feature detected in Blank group(s)",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),

          conditionalPanel(
            condition = "input.enable_blank",
            uiOutput("blank_controls1")
          ),

          tags$hr(),
          actionButton("plot_blank", "Plot values distribution", class = "btn btn-secondary"),
          br(),
          prettyCheckbox("show_blank_plot", "Show Blank plot panel", TRUE, icon = icon("check"), status = "primary", animation = "jelly"),

          tags$hr(),
          actionButton("apply_blank", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_blank", "Clear", class = "btn btn-warning")
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center",
            style="font-size: 18px; font-weight: bold; margin-top: 15px;",
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          uiOutput("blank_header_in"),
          DTOutput("blank_table_in"),
          conditionalPanel(condition = "output.sharedUploaded && input.show_labels_table", h4("Check matching Sample Names and Group Labels:"), uiOutput("blank_label_upload_warning"), DTOutput("labels_table")),
          conditionalPanel(
            condition = "output.blankPlotReady && input.show_blank_plot",
            h4("Check Blank Ratio Distribution:"),
            withSpinner(plotlyOutput("blank_plot", height = "450px"),
                        type = 8,
                        color = "white",
                        size = 2)
          ),
          uiOutput("blank_header_out"),
          DTOutput("blank_table_out"),

          withSpinner(uiOutput("blank_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 2: MS Filters
    # =========================
    tabPanel("MS Filters", value = "ms",
      sidebarLayout(
        sidebarPanel(
          #h3(class = "highlight", "Input = output of Blank Filters"),
          #helpText("Step 2 runs sequentially: Isotopes/Dimer -> Adduct families -> Neutral losses -> Fragments (each optional)."),

          # -------------------------
          # A) Isotopes / dimer-series
          # -------------------------
          h3(class = "highlight", "A) Isotopes & Dimers"),

          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
          materialSwitch("enable_iso2", "Enable isotope/dimer collapse", TRUE, status = "danger")
              ),
              actionButton(
                inputId = "btnli",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnli",
                title = "<b>Enable isotope and dimer filtering</b><br><br>Define number of C13 isotopes (n) and possible charges (z_max), and dimer seria for C13*(n_d + 0.5), see details in About Tab<br><br>Uses m/z and RT shifts + correlation threshold to detect isotopes/dimers features by graph and retains the most intense isotope/dimer in each family<br><br>Note: isotope/dimer family is determined by graph, thus, we recommend to keep the default value of n is 1, if you do not expect isotope patterns other than the regular 13C ladder",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),

          conditionalPanel(
            condition = "input.enable_iso2",
            numericInput("iso_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("iso_rt2",  "rt tolerance (min)", value = 0.01, min = 0, step = 0.001),

            radioButtons("iso_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.iso_tol_type2 == 'da'",
              numericInput("iso_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.iso_tol_type2 == 'ppm'",
              numericInput("iso_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            ),

            numericInput("iso_zmax2", "Max charge (z_max)", value = 3, min = 1, step = 1),
            numericInput("iso_n2",    "Max isotope order (n)", value = 1, min = 1, step = 1),
            numericInput("iso_nd2",   "Dimer-series max (n_d)", value = 3, min = 1, step = 1)
          ),

          tags$hr(),

          # -------------------------
          # B) Adduct families
          # -------------------------
          h3(class = "highlight", "B) Adduct Families"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
          materialSwitch("enable_add2", "Enable adduct-family collapse", TRUE, status = "danger")
              ),
              actionButton(
                inputId = "btnla",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnla",
                title = "<b>Enable adduct filtering</b><br><br>Define polarity and minimal neutral mass<br><br>Uses m/z and RT shifts + correlation threshold to detect adduct features by graph and retains the most intense adduct in each family by default. When Preferred ions is enabled, a preferred ion within the allowed intensity difference can be retained instead<br><br>Note: By default employs built-in Adducts list (see details in About Tab)<br><br>Note: we recommend to enable `Strict RT control` option, that check that adducts always fulfill defined rt tolerance even after grouping by graph<br><br>Note: enable `Consistent neutral mass` option when prioritizing conservative grouping and feature preservation; some genuine redundancy may remain unresolved<br><br>Note: we recommend to enable `Preferred ions` option only if you have a specific reason to prioritize certain ion forms",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.enable_add2",
            radioButtons("add_pol2", "Polarity", choices = c("positive","negative"), selected = "positive", inline = TRUE),

            fileInput("adduct_file2", "Adducts CSV (optional)", accept = ".csv", placeholder = "Built-in list"),
            #helpText("If not uploaded, uses a built-in list."),

            numericInput("add_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("add_rt2",  "rt tolerance (min)", value = 0.005, min = 0, step = 0.001),
            radioButtons("add_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.add_tol_type2 == 'da'",
              numericInput("add_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.add_tol_type2 == 'ppm'",
              numericInput("add_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            ),
            numericInput("add_min_nm2", "Minimum neutral mass", value = 50, min = 0, step = 1),
            div(
              style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
                prettyCheckbox("add_strict_rt2", "Strict RT control", TRUE, icon = icon("check"), status = "primary", animation = "jelly")
              ),
              actionButton(
                inputId = "btn_add_strict_rt",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btn_add_strict_rt",
                title = "<b>Strict RT control</b><br><br>Split candidate adduct clusters into subgroups whose total RT span does not exceed the defined RT tolerance, and remove connections between these subgroups<br><br>This prevents chains of connected features from grouping ions whose overall RT difference exceeds the tolerance<br><br>Note: we recommend enabling this option",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
            div(
                  style = "display: flex; align-items: center; margin-bottom: 12px;",
                  div(
                    style = "margin-bottom: -15px;",
                    prettyCheckbox(
                      "add_consistent_nm2",
                      "Consistent neutral mass",
                      value = FALSE,
                      icon = icon("check"),
                      status = "primary",
                      animation = "jelly"
                    )
                  ),
                  actionButton(
                    "btn_add_consistent_nm",
                    label = "?",
                    class = "btn-primary btn-xs",
                    style = paste0(
                      "border-radius: 50%; width: 22px; height: 22px; ",
                      "padding: 0; line-height: 1; font-size: 12px; margin-left: -5px;"
                    )
                  ),
                  bsTooltip(
                    id = "btn_add_consistent_nm",
                    title = paste0(
  "After correlation and optional strict RT filtering, repeatedly select ",
  "the largest connected subset compatible with one shared neutral mass.<br><br>",
  "Each selected subset becomes a separate family, and its members ",
  "are excluded from further family selection. ",
  "Ties are resolved by mean correlation across unique matched pairs, ",
  "then by the highest mean feature intensity. If multiple neutral mass interpretations remain equally supported, preference is given to the lowest mean absolute charge across features, followed by the highest candidate neutral mass.<br><br>",
  "One representative is retained per family using the existing ",
  "representative-selection settings. Unassigned features remain retained."
),
                    placement = "right",
                    trigger = "click",
                    options = list(container = "body", html = TRUE)
                  )
                ),
            div(style = "display: flex; align-items: center; margin-bottom: 12px;",
            div(
              style = "margin-bottom: -15px;",
              prettyCheckbox(
                "add_prefer2",
                "Preferred ions",
                value = FALSE,
                icon = icon("check"),
                status = "primary",
                animation = "jelly"
              )
            ),

            actionButton(
              "btn_add_prefer",
              label = "?",
              class = "btn-primary btn-xs",
              style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"),

            bsTooltip(
              id = "btn_add_prefer",
              title = paste0(
                "<b>Preferred ions</b><br><br>",
                "Optionally prefer selected ion forms when choosing the ",
                "representative feature of each adduct family.<br><br>",
                "Only features within the allowed intensity decrease from ",
                "the family's maximum mean intensity qualify. ",
                "For example, 10% requires at least 90% of the maximum.<br><br>",
                "At least one assignment from an accepted family edge must ",
                "match a selected ion form.<br><br>",
                "If several preferred features qualify, retain the most intense. ",
                "If none qualify, retain the most intense feature overall.<br><br>",
                "When unchecked, retain the most intense feature overall.<br><br>",
                "Ion names must match the adduct definitions exactly."
              ),
              placement = "right",
              trigger = "click",
              options = list(container = "body", html = TRUE)
            )
          ),

          conditionalPanel(
            condition = "input.add_prefer2",
            selectizeInput(
              "add_preferred2",
              "Preferred ion forms",
              choices = sort(unique(built_in_adducts_full()$Name)),
              selected = "M+H",
              multiple = TRUE,
              options = list(
                plugins = list("remove_button"),
                create = TRUE,
                persist = FALSE,
                placeholder = "Select or enter ion forms"
              )
            ),
            numericInput("add_prefer_pct2", "Maximum intensity decrease from family maximum (%)", value = 10, min = 0, max = 100, step = 1))),

          tags$hr(),

          # -------------------------
          # C) Neutral losses
          # -------------------------
          h3(class = "highlight", "C) Neutral Losses"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
          materialSwitch("enable_nl2", "Enable neutral loss filter", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnlnl",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnlnl",
                title = "<b>Enable neutral losses filtering</b><br><br>Define polarity<br><br>Uses m/z and RT shifts + correlation threshold to detect neutral losses features and retains ion with the highest m/z in each pair<br><br>Note: By default employs built-in Neutral Losses list (see details in About Tab)",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.enable_nl2",
            fileInput("nl_file2", "Neutral loss CSV (optional)", accept = ".csv", placeholder = "Built-in list"),
            #helpText("If not uploaded, uses a built-in list."),

            radioButtons("nl_pol2", "Polarity", choices = c("positive","negative"), selected = "positive", inline = TRUE),
            numericInput("nl_cor2", HTML("Correlation &ge;"), value = 0.95, min = 0, max = 1, step = 0.01),
            numericInput("nl_rt2",  "rt tolerance (min)", value = 0.002, min = 0, step = 0.001),

            radioButtons("nl_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.nl_tol_type2 == 'da'",
              numericInput("nl_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.nl_tol_type2 == 'ppm'",
              numericInput("nl_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            )
          ),

          tags$hr(),

          # -------------------------
          # D) Fragments (ISF)
          # -------------------------
          h3(class = "highlight", "D) In-Source Fragments"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
          materialSwitch("enable_isf2", "Enable in-source fragment filter", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnlf",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnlf",
                title = "<b>Enable in-source fragment filtering</b><br><br>Uses RT shifts + correlation threshold to detect in-source fragment features and retains ion with the highest m/z in each pair<br><br>Note: we recommend to enable `Control intensity ratio` option, that check precursor / fragment intensity ratio<br><br>Note: we recommend, if possible, to enable `MS2 fragment match` option, that check if potential fragment is presented in associated precursor MS2 spectra",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.enable_isf2",
            numericInput("isf_cor2", HTML("Correlation &ge;"), value = 0.95, min = 0, max = 1, step = 0.01),
            numericInput("isf_rt2",  "rt tolerance (min)", value = 0.01, min = 0, step = 0.001),
                        div(
              style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
                prettyCheckbox("isf_control_int2", "Control intensity ratio", TRUE, icon = icon("check"), status = "primary", animation = "jelly")
              ),
              actionButton(
                inputId = "btn_isf_control_int",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btn_isf_control_int",
                title = "<b>Control intensity ratio</b><br><br>Accept candidate precursor/fragment pairs only when the fragment-to-precursor intensity ratio falls within the defined minimum and maximum limits<br><br>The higher-m/z feature is treated as the precursor and the lower-m/z feature as the fragment<br><br>When disabled, no intensity-ratio restriction is applied<br><br>Note: we recommend enabling this option",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
            conditionalPanel(
              condition = "input.isf_control_int2",
              numericInput("isf_ratio_min2", HTML("frag/prec &ge;"), value = 0.001, min = 0, step = 0.001),
              numericInput("isf_ratio_max2", HTML("frag/prec &le;"), value = 2.5, min = 0, step = 0.1)
            ),
            div(
                style = "display:flex; align-items:center; margin-bottom:5px;",
                div(style = "margin-bottom:-15px;",
                  prettyCheckbox(
                    "isf_ms2_check2", "MS2 fragment match", TRUE,
                    icon = icon("check"), status = "primary", animation = "jelly")),
                actionButton(
                  "btnisfms2", "?",
                  class = "btn-primary btn-xs",
                  style = "border-radius:50%; width:22px; height:22px; padding:0;
                           line-height:1; font-size:12px; margin-left:8px;")),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btnisfms2",
                title = paste0(
                  "<b>MS2-supported in-source fragment matching and filtering</b><br><br>",
                  "Upload the MGF file corresponding to the peak table, then specify the Feature ID field, m/z tolerance, and relative abundance threshold.<br><br>",
                  "Candidate ISF relationships are retained only when the putative fragment m/z (at specified tolerance) is detected in at least one MS2 spectrum (at specified minimum relative abundance) of the precursor feature.<br><br>",
                  "<b>Important:</b> The <b>Feature ID</b> selected in the Upload tab must correspond to the values in the selected <b>MGF Feature ID field</b>."
                ),
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              ),
            conditionalPanel(
              condition = "input.isf_ms2_check2",
              fileInput("isf_mgf_input", "MGF file", accept = ".mgf"),
              uiOutput("isf_mgf_status_ui"),
              uiOutput("isf_mgf_field_ui"),
              numericInput("isf_ms2_rel2", HTML("MS2 relative intensity &ge; (% base peak)"), value = 1, min = 0, max = 100, step = 0.5),
              numericInput("isf_ms2_mz_tol2", "MS2 fragment m/z tolerance (Da)", value = 0.01, min = 0, step = 0.001)
          )
          ),
          tags$hr(),

          # -------------------------
          # E) Mispicked ions
          # -------------------------
          h3(class = "highlight", "E) Mispicked Ions"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(style = "margin-bottom: -15px;",
                  materialSwitch("enable_mis2", "Enable mispicked ions merging", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnmp",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnmp",
                title = "<b>Enable mispicked ions merging</b><br><br>Uses m/z and RT shifts + correlation threshold to detect mispicked ions by graph and retains the most intense ion in each family and merges it with others<br><br>Note: we recommend using this filter with caution, and only if you expect poor integration. Be aware of incorrectly merging isomeric peaks",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
          ),
          conditionalPanel(
            condition = "input.enable_mis2",
            numericInput("mis_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("mis_rt2",  "rt tolerance (min)", value = 0.002, min = 0, step = 0.001),
            radioButtons("mis_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "ppm", inline = TRUE),
            conditionalPanel(
              condition = "input.mis_tol_type2 == 'da'",
              numericInput("mis_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.mis_tol_type2 == 'ppm'",
              numericInput("mis_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            )
          ),
          tags$hr(),

          # -------------------------
          # F) Saturated ions (Ringing)
          # -------------------------
          h3(class = "highlight", "F) Saturated Ions"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(style = "margin-bottom: -15px;",
                  materialSwitch("enable_ring2", "Enable saturated ions collapse", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnsat",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnsat",
                title = "<b>Enable saturated (ringing) ions filtering</b><br><br>Uses m/z and RT shifts + correlation threshold to detect saturated ions by graph and retains the most intense ion in each family<br><br>Note: we recommend to disable `Bidirectional search` option, and remaining saturated artifacts to be strictly higher than anchor ion; also consider min intensity for the saturated (anchor) ion and its ratio with artifacts<br><br>Note: we recommend using this filter with caution, and only if you expect poor integration or supersaturated signals with TOF instruments",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
          ),
          conditionalPanel(
            condition = "input.enable_ring2",
            numericInput("ring_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("ring_rt2",  "rt tolerance (min)", value = 0.05, min = 0, step = 0.001),
            radioButtons("ring_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.ring_tol_type2 == 'da'",
              numericInput("ring_mz_tol2", "Max m/z distance (Da)", value = 0.95, min = 0, step = 0.01)
            ),
            conditionalPanel(
              condition = "input.ring_tol_type2 == 'ppm'",
              numericInput("ring_ppm2", "Max m/z distance (ppm)", value = 500, min = 0, step = 10)
            ),
            numericInput("ring_min_anch2", "Min anchor intensity", value = 1e5, min = 0, step = 1000),
            numericInput("ring_ratio2", "Min fold difference (Anchor/Artifact)", value = 10, min = 1, step = 0.5),
                        div(
              style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
                prettyCheckbox("ring_bidirectional2", "Bidirectional search", FALSE, icon = icon("check"), status = "primary", animation = "jelly")
              ),
              actionButton(
                inputId = "btn_ring_bidirectional",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btn_ring_bidirectional",
                title = "<b>Bidirectional search</b><br><br>Search for lower-intensity ringing artifacts at both lower and higher m/z than the intense anchor ion<br><br>When disabled, only artifacts with higher m/z than the anchor ion are considered<br><br>Note: we recommend disabling this option unless artifacts are expected on both sides of the anchor ion",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            )
          ),

          tags$hr(),
          prettyCheckbox("show_iso_table2", "Show isotope/dimer groups", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_add_table2", "Show adduct groups", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_add_stats2", "Show adduct statistics", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_nl_table2",  "Show neutral loss hits", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_isf_table2", "Show fragment hits", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_mis_table2", "Show mispicked ions groups", FALSE, icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_ring_table2", "Show saturated ions groups", FALSE, icon = icon("check"), status = "primary", animation = "jelly"),

          tags$hr(),
          actionButton("apply_ms", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_ms", "Clear", class = "btn btn-warning"),
        ),

        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center",
            style="font-size: 18px; font-weight: bold; margin-top: 15px;",
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          conditionalPanel(
            condition = "output.sharedUploaded && !output.msInputReady",
            div(class="highlight", "MS input not ready. Complete Upload first.")
          ),

          uiOutput("ms_header_in"),
          DTOutput("ms_table_in"),

          uiOutput("ms_header_out"),
          DTOutput("ms_table_out"),

          conditionalPanel(condition = "input.show_iso_table2",
                 h4("Isotopes table:"),
                 downloadButton("dl_iso2_table", "Download CSV", class = "btn btn-danger"),
                 DTOutput("iso2_table")),

          conditionalPanel(condition = "input.show_add_table2",
                 h4("Adducts table:"),
                 downloadButton("dl_add2_table", "Download CSV", class = "btn btn-danger"),
                 DTOutput("add2_table")),

          conditionalPanel(condition = "input.show_add_stats2",
                 h4("Adduct Frequencies:"),
                 downloadButton("dl_add2_stats_table", "Download CSV", class = "btn btn-danger"),
                 DTOutput("add2_stats_table")),

          conditionalPanel(condition = "input.show_nl_table2",
                           h4("Neutral Losses table:"),
                           downloadButton("dl_nl2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("nl2_table")),

          conditionalPanel(condition = "input.show_isf_table2",
                           h4("In-Source Fragments table:"),
                           downloadButton("dl_isf2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("isf2_table")),

          conditionalPanel(condition = "input.show_mis_table2",
                           h4("Mispicked Ions table:"),
                           downloadButton("dl_mis2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("mis2_table")),

          conditionalPanel(condition = "input.show_ring_table2",
                           h4("Saturated Ions table:"),
                           downloadButton("dl_ring2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("ring2_table")),

          withSpinner(uiOutput("ms_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 3: QC Filters
    # =========================
    tabPanel("QC Filters", value = "qc",
      sidebarLayout(
        sidebarPanel(
          #h3(class = "highlight", "Input = output of MS Filters"),

          h3(class = "highlight", "Sample Label"),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          radioButtons("qc_label_source", "Label source:",
                       c("Use labels from Blank Tab" = "inherit",
                         "From sample names (by token)" = "from_rows",
                         "From metadata CSV (match by sample name)" = "from_metadata",
                         "From custom CSV (1 column, no header)" = "from_custom",
    "Manual editable table" = "manual"),
                       selected = "inherit")
              ),
              actionButton(
                inputId = "btnllqc",
                label = "?",
                class = "btn-primary btn-xs",
                style = "position: absolute; top: 0px; left: 100px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnllqc",
                title = paste0(
  "<b>Choose QC Label/Group source</b><br><br>",
  "<b>Use labels from Blank Tab:</b><br>",
  "QC filtering inherits the labels defined in the Blank Filters tab.<br><br>",
  "<b>From sample names:</b><br>",
  "Labels are generated from sample column names using token index and token separator. For example: Sample name -> Orbi_Sample_A.mzML; Separator:_; Token index:2; Resulting label: Sample<br><br>",
  "<b>From metadata CSV:</b><br>",
  "Upload a metadata table with column names, choose the sample-name column and the column to use as Label. Rows are matched by sample name. You can also clean sample name to remove file extension, suffixes, etc.<br><br>",
  "<b>From custom CSV:</b><br>",
  "Upload a one-column CSV without header. Label order must match sample column order<br><br>",
  "<b>Manual editable table:</b><br>",
  "The editable label table is filled from the current token-based labels. ",
  "Double-click cells in the <b>Label</b> column to manually correct group names"
),
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          tags$hr(),
          conditionalPanel(
            condition = "input.qc_label_source == 'from_rows' || input.qc_label_source == 'manual'",
            numericInput("qc_label_index", "Token index", value = 2, min = 1, step = 1),
            textInput("qc_token_sep", "Token separator", value = "_")
          ),
          conditionalPanel(
            condition = "input.qc_label_source == 'from_custom'",
            fileInput("qc_meta_csv", "Upload labels CSV", accept = ".csv")
          ),

      conditionalPanel(
  condition = "input.qc_label_source == 'from_metadata'",

  fileInput(
    "qc_metadata_csv",
    "Upload metadata CSV with column names",
    accept = ".csv"
  ),

  uiOutput("qc_metadata_sample_col_ui"),
  uiOutput("qc_metadata_label_col_ui"),

  prettyCheckbox(
    "qc_clean_metadata_names",
    "Clean sample names",
    value = TRUE,
    icon = icon("check"),
    status = "primary",
    animation = "jelly"
  ),

  conditionalPanel(
    condition = "input.qc_clean_metadata_names == true",

    selectizeInput(
      "qc_metadata_remove_suffixes",
      "Remove suffixes/extensions:",
      choices = c(
        ".mzML", ".mzXML", ".raw", ".RAW", ".lcd",
        ".wiff", ".WIFF", ".d", ".D",
        " Peak area", " Peak Area",
        " Peak height", " Peak Height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      selected = c(
        " Peak area", " Peak height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      multiple = TRUE,
      options = list(
        create = TRUE,
        createOnBlur = TRUE,
        placeholder = "Type custom suffix and press Enter"
      )
    )
  )
),

    conditionalPanel(
        condition = "input.qc_label_source == 'manual'",
        div(
  style = "display: inline-flex; align-items: center; gap: 6px; margin-bottom: 10px;",

  actionButton(
  "apply_auto_labels_qc",
  label = tags$span(
    HTML("Fill editable table from<br>current token labels"),
    style = "line-height: 1.1;"
  ),
  class = "btn-primary",
  style = "
    font-size: 12px;
    padding: 4px 8px;
    line-height: 1.1;
    width: 145px;
    white-space: normal;
  "
),

  actionButton(
    inputId = "btn_apply_auto_labels_qc_help",
    label = "?",
    class = "btn-primary btn-xs",
    style = "
      border-radius: 50%;
      width: 22px;
      height: 22px;
      padding: 0;
      line-height: 1;
      font-size: 12px;
    "
  ),

  bsTooltip(
    id = "btn_apply_auto_labels_qc_help",
    title = paste0(
      "<b>Fill editable label table</b><br><br>",
      "This button fills the editable table using labels generated from sample names with the current token index and token separator<br><br>",
      "<b>How to edit:</b><br>",
      "Double-click a cell in the <b>Label</b> column, and change the group name<br><br>",
      "<b>Default behavior:</b><br>",
      "Labels are first generated from the sample-name parsing settings in this section<br><br>",
      "<b>Using raw sample names:</b><br>",
      "To start from the full raw sample names, enter a token index larger than the number of available tokens ",
      "In this case, the app falls back to the full sample name."
    ),
    placement = "right",
    trigger = "click",
    options = list(container = "body", html = TRUE)
  )
)
      ),

          prettyCheckbox("show_qc_labels_table", "Show labels table", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),

          tags$hr(),
          h3(class = "highlight", "QC value filters"),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          checkboxGroupButtons(
              inputId = "value_filters",
              label = "Enable filters:",
              choices = c("Zeros" = "zeros",
                          "Mean" = "mean",
                          "RSD" = "rsd",
                          "D-ratio" = "dratio",
                          "Min" = "min"),
              justified = F, individual = T,
              size = "norm",
              status = "gray-red"
            )
              ),
              actionButton(
                inputId = "btnqcv",
                label = "?",
                class = "btn-primary btn-xs",
                style = "position: absolute; top: 0px; left: 95px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnqcv",
                title = paste0(
  "<b>Enable statistical value filtering</b><br><br>",
  "Select values for filtering.<br><br>",
  "Zero values can be evaluated by Count or Percentage.<br><br>",
  "RSD requires at least 2 samples per evaluated group; ",
  "all-zero or all-missing features produce NA RSD and fail.<br><br>",
  "D-ratio (%) = SD(QC) / SD(biological samples) × 100. ",
  "A QC group is required and is excluded from the biological groups. ",
  "At least 2 finite values are required in each SD calculation. ",
  "Zero biological SD or undefined ratios fail."
),
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          br(),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          radioButtons(
            "value_mode", "Evaluation mode:",
            choices = c(
              "Groupwise (ANY selected group passes)"    = "group_any",
              "Groupwise (EVERY selected group passes)"  = "group_every",
              "POOLED across selected groups"            = "pooled"
            ),
            selected = "group_any",
            inline = FALSE
          )
              ),
              actionButton(
                inputId = "btnqcm",
                label = "?",
                class = "btn-primary btn-xs",
                style = "position: absolute; top: 0px; left: 120px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnqcm",
                title = "<b>Choose type of filtering for selected groups</b><br><br>Select groups for filtering and specify type of filtering<br><br>ANY-satisfies threshold in at least one of the selected groups<br><br>EVERY-in all of the selected groups<br><br>POOLED-calculates average values among all of the selected groups and then compares<br><br>If no group is selected, all groups are considered",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          br(),
          uiOutput("value_groups_ui"),

          conditionalPanel(condition = "input.value_filters.indexOf('zeros') >= 0",
                           radioButtons("zero_metric", "Zeros metric", inline = TRUE,
                                        choices = c("Count" = "count", "Percent" = "percent"), selected = "count"),
                           numericInput("zero_cutoff", label = HTML("Zeros &lt; threshold (count or %)"), value = 1, min = 0, step = 1)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('mean') >= 0",
                           numericInput("mean_cutoff", label = HTML("Mean &ge; threshold"), value = 5000, min = 0, step = 100)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('rsd') >= 0",
                           numericInput("rsd_cutoff",  label = HTML("RSD &le; threshold"),  value = 30, min = 0, step = 1)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('dratio') >= 0",
            uiOutput("dratio_qc_group_ui"),
            numericInput("dratio_cutoff", label = HTML("D-ratio &le; threshold (%)"), value = 50, min = 0, step = 1)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('min') >= 0",
                           numericInput("min_cutoff",  label = HTML("Min &ge; threshold"),  value = 1000, min = 0, step = 100)
          ),

          tags$hr(),
          actionButton("plot_values_qc", "Plot values distribution", class = "btn btn-secondary"),
          br(),
          prettyCheckbox("show_qc_plot", "Show QC plot panel", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),
          tags$hr(),
          actionButton("apply_qc", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_qc", "Clear", class = "btn btn-warning")
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center",
            style="font-size: 18px; font-weight: bold; margin-top: 15px;",
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          conditionalPanel(
            condition = "output.sharedUploaded && !output.qcInputReady",
            div(class="highlight", "QC input not ready. Complete Upload first.")
          ),

          uiOutput("qc_header_in"),
          DTOutput("qc_table_in"),

          conditionalPanel(condition = "output.sharedUploaded && input.show_qc_labels_table", h4("Check matching Sample Names and Group Labels:"), uiOutput("qc_label_upload_warning"), DTOutput("qc_labels_table")),

          conditionalPanel(
            condition = "output.qcPlotReady && input.show_qc_plot",
            h4("Check Values Distribution:"),
            withSpinner(plotlyOutput("qc_value_plot", height = "750px"),
                        type = 8,
                        color = "white",
                        size = 2)
          ),

          uiOutput("qc_header_out"),
          DTOutput("qc_table_out"),

          withSpinner(uiOutput("qc_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 4: Peak Filters
    # =========================
    tabPanel("Peak Filters", value = "peak",
      sidebarLayout(
        sidebarPanel(
          #h3(class = "highlight", "Input = output of QC Filters"),
          #helpText("Filters features by peak meta (m/z, rt, RMD, AMD) after QC."),

          tags$hr(),
          h3(class = "highlight", "Peak Filters"),

          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          checkboxGroupButtons(
              inputId = "peak_filters",
              label = "Enable filters:",
              choices = c("m/z" = "mz",
                          "rt" = "rt",
                          "RMD" = "rmd",
                          "AMD" = "amd",
                          "Target peak list" = "target"),
              justified = F, individual = T,
              size = "norm",
              status = "gray-red"
            ),
              ),
          actionButton(
                inputId = "btn4",
                label = "?",
                class = "btn-primary btn-xs",
                style = "position: absolute; top: 0px; left: 100px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btn4",
                title = "<b>Enable peak value filtering</b><br><br>Filter peaks by m/z, rt, mass defect (absolute or relative) values, or a target peak list to remove or keep<br><br>Specify threshold ranges for corresponding filtering value<br><br>For making a target peak list to remove/keep enter comma-separated m/z and RT pairs manually, one pair per line, or upload a CSV file. Also specify m/z and RT tolerance for matching",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
          br(),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('mz') >= 0",
            fluidRow(
              column(6,
                prettyCheckbox("mz_min_enable", HTML("m/z &ge;"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.mz_min_enable", numericInput("peak_mz_min", label = NULL, value = 200, min = 0, step = 0.1))
              ),
              column(6,
                prettyCheckbox("mz_max_enable", HTML("m/z &le;"), FALSE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.mz_max_enable", numericInput("peak_mz_max", label = NULL, value = 1500, min = 0, step = 0.1))
              )
            )
          ),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('rt') >= 0",
            fluidRow(
              column(6,
                prettyCheckbox("rt_min_enable", HTML("rt &ge; (min)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rt_min_enable", numericInput("peak_rt_min", label = NULL, value = 1, min = 0, step = 0.1))
              ),
              column(6,
                prettyCheckbox("rt_max_enable", HTML("rt &le; (min)"), FALSE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rt_max_enable", numericInput("peak_rt_max", label = NULL, value = 30, min = 0, step = 0.1))
              )
            )
          ),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('rmd') >= 0",
            fluidRow(
              column(6,
                prettyCheckbox("rmd_min_enable", HTML("RMD &ge; (ppm)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rmd_min_enable", numericInput("peak_rmd_min", label = NULL, value = -2000, min = -1000000, max = 1000000, step = 100))
              ),
              column(6,
                prettyCheckbox("rmd_max_enable", HTML("RMD &le; (ppm)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rmd_max_enable", numericInput("peak_rmd_max", label = NULL, value =  2000, min = -1000000, max = 1000000, step = 100))
              )
            )
          ),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('amd') >= 0",
            fluidRow(
              column(6,
                prettyCheckbox("amd_min_enable", HTML("AMD &ge; (Da)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.amd_min_enable", numericInput("peak_amd_min", label = NULL, value = -0.50, min = -1, max = 1, step = 0.001))
              ),
              column(6,
                prettyCheckbox("amd_max_enable", HTML("AMD &le; (Da)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.amd_max_enable", numericInput("peak_amd_max", label = NULL, value = 0.50, min = -1, max = 1, step = 0.001))
              )
            )
          ),
          conditionalPanel(
  condition = "input.peak_filters.indexOf('target') >= 0",

  radioButtons(
    "target_peak_action",
    "Action for matched target peaks:",
    choices = c(
      "Remove matched peaks" = "remove",
      "Keep only matched peaks" = "keep"
    ),
    selected = "remove",
    inline = FALSE
  ),

  radioButtons("target_mz_tol_type", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),

  conditionalPanel(
    condition = "input.target_mz_tol_type == 'da'",
    numericInput("target_mz_tol_da", HTML("m/z tolerance (Da)"), value = 0.005, min = 0, step = 0.001)
  ),

  conditionalPanel(
    condition = "input.target_mz_tol_type == 'ppm'",
    numericInput("target_mz_tol_ppm", HTML("m/z tolerance (ppm)"), value = 10, min = 0, step = 1)
  ),

  numericInput("target_rt_tol", HTML("rt tolerance (min)"), value = 0.05, min = 0, step = 0.01),

  textAreaInput(
    "target_peak_text",
    "Type target peaks:",
    value = "",
    placeholder = "mz,rt\n338.34174,10.67\n365.157227,7.91",
    rows = 5,
    resize = "vertical"
  ),

  fileInput(
    "target_peak_csv",
    "Or upload target list (.csv)",
    accept = ".csv"
  ),

  helpText("CSV should contain mz and rt columns. If column names are not detected, the first two columns are treated as mz and rt.")
),
          tags$hr(),
          actionButton("plot_peak", "Plot values distribution", class = "btn btn-secondary"),
          br(),
          prettyCheckbox("show_peak_plot", "Show Peak plot panel", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),
          tags$hr(),
          actionButton("apply_peak", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_peak", "Clear", class = "btn btn-warning")
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center",
            style="font-size: 18px; font-weight: bold; margin-top: 15px;",
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          conditionalPanel(
            condition = "output.sharedUploaded && !output.peakInputReady",
            div(class="highlight", "Peak input not ready. Complete Upload first.")
          ),

          uiOutput("peak_header_in"),
          DTOutput("peak_table_in"),

          conditionalPanel(
  condition = "input.peak_filters.indexOf('target') >= 0",
  h4("Matched Peaks:"),
        div(
          style = "
            clear: both;
            min-height: 140px;
            margin-top: 15px;
            margin-bottom: 25px;
            padding: 10px 12px;
            border: 1px solid #ddd;
            border-radius: 8px;
            background-color: #ffffff;
            overflow-x: auto;
            overflow-y: hidden;
          ",
          DTOutput("target_peak_match_table")
        )
      ),

          conditionalPanel(
            condition = "output.peakPlotReady && input.show_peak_plot",
            h4("Check values map:"),
            withSpinner(plotlyOutput("peak_plot", height = "750px"),
                        type = 8,
                        color = "white",
                        size = 2)
          ),

          uiOutput("peak_header_out"),
          DTOutput("peak_table_out"),

          withSpinner(uiOutput("peak_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 5: Final Summary
    # =========================
    tabPanel("Final Summary", value = "final",
      sidebarLayout(
        sidebarPanel(
          h3(class = "highlight", "Compile final output"),
          #helpText("Final Output is aligned with all steps. If a step wasn’t applied, it passes through unchanged."),
          br(),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          actionButton("compile_final", "Compile output", class = "btn btn-info")
              ),
              actionButton(
                inputId = "btnfin",
                label = "?",
                class = "btn-primary btn-xs",
                style = "position: absolute; top: 12px; left: 140px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnfin",
                title = "<b>Compile Final Output</b><br><br>Note: after applying, MGF Filtering become available",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),

          br(),
          shinyjs::disabled(downloadButton("dl_final_table",  "Final peak table (.csv)", class = "btn btn-success")),
          br(),br(),
          h3(class = "highlight", "MGF Filtering"),
          uiOutput("mgf_toggle_ui"),
          br(),
          conditionalPanel(
            condition = "input.enable_mgf_filter == true",
            uiOutput("final_mgf_loaded_ui"),
            fileInput("mgf_input", "Upload MGF file", accept = ".mgf"),
            uiOutput("mgf_matching_ui"),
            div(style = "margin-bottom: 15px;",
              actionButton("run_mgf_filter", "Filter MGF", class = "btn btn-info"),
              actionButton("clear_mgf", "Clear MGF", class = "btn btn-warning", style = "margin-left: 10px;")
            ),
            shinycssloaders::withSpinner(
            uiOutput("mgf_status_ui"),
            type = 7,      # You can choose types 1-8
            color = "#2c3e50",
            proxy.height = "100px",
            size = 1
          ),
            br(),
            shinyjs::disabled(downloadButton("dl_mgf", "Download Filtered MGF", class = "btn btn-success"))
          ),
          br(), br(),
                    h3(class = "highlight", "Analysis settings"),

          div(
            style = "display: flex; align-items: center; gap: 8px;",

            shinyjs::disabled(
              downloadButton(
                "download_analysis_settings",
                "Download settings (.json)",
                class = "btn btn-success"
              )
            ),

            actionButton(
              inputId = "btn_settings_download_help",
              label = "?",
              class = "btn-primary btn-xs",
              style = paste0(
                "border-radius: 50%; width: 22px; height: 22px;",
                "padding: 0; line-height: 1; font-size: 12px;",
                "flex-shrink: 0;"
              )
            )
          ),

          bsTooltip(
            id = "btn_settings_download_help",
            title = paste0(
              "<b>Export analysis settings</b><br><br>",

              "<b>Included:</b><br>",
              "Filter settings, group and column selections, ",
              "sample labels, file information, and filtering counts.<br><br>",

              "<b>Auxiliary CSV files:</b><br>",
              "Files up to 20 MB each are embedded and can be ",
              "restored when importing the JSON.<br><br>",

              "<b>Peak tables and MGF files:</b><br>",
              "Only their file information is recorded; ",
              "they must be uploaded separately.<br><br>",

              "Import this JSON in the Upload Data tab ",
              "to reuse the settings in another analysis."
            ),
            placement = "bottom",
            trigger = "click",
            options = list(
              container = "body",
              html = TRUE
            )
          )
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(
              class = "alert alert-warning text-center",
              style = "font-size: 18px; font-weight: bold; margin-top: 15px;",
              icon("exclamation-triangle"),
              " No dataset loaded. Please go to the 'Upload Data' tab."
            )
          ),

          conditionalPanel(
            condition = "output.sharedUploaded && !output.finalReady",
            div(
              class = "alert alert-warning text-center",
              style = "font-size: 18px; font-weight: bold; margin-top: 15px;",
              icon("exclamation-triangle"),
              " Not compiled yet. Click 'Compile output'."
            )
          ),

          conditionalPanel(
            condition = "output.sharedUploaded && output.finalReady",
            uiOutput("final_report_header"),
            uiOutput("final_report_body"),
            h3("Final table"),
            DTOutput("final_preview_table")
          )
        )
      )
    ),

    # =========================
    # TAB 6: About
    # =========================
    tabPanel("About", value = "help",
    sidebarLayout(
    sidebarPanel(
      h3(class = "highlight", "How to:"),
      selectInput(
        "help_section",
        "Select a section:",
        choices = c(
          "Quick Start"   = "quick",
          "Upload Data"   = "upload",
          "Blank Filters" = "blank",
          "MS Filters"    = "ms",
          "QC Filters"    = "qc",
          "Peak Filters"  = "peak",
          "Final Summary" = "final",
          "Troubleshooting" = "trouble",
          "Project Details" = "about"
        ),
        selected = "quick"
      ),
      conditionalPanel(
      condition = "['upload','blank','ms','qc','peak', 'final'].indexOf(input.help_section) >= 0",
      actionButton("help_go_tab", "Go to selected tab", class = "btn btn-primary")
      )
    ),
    mainPanel(
      div(
        style = "font-size: 18px; line-height: 1.6;",
      uiOutput("help_body")
    )
    )
  )
)

  )
)
}
