### national side panel -------------------------------------------------------------
# A panel at the left of the national view, beside the map and the controls panel
# beneath it: a short guide to reading the map, then the data sources.
#
# Layout of the national view (app.R):
#   title                               starts at the side panel's left edge
#   side panel | gap | map              one centred row (national_row())
#              |     | controls panel
# The right-hand column keeps the national map's usual width, msa_pair_width()
# (the MSA view's two panels together), and the side panel is added to its
# left, so the national view is side_panel_width + gap wider than the MSA view.

# Width of the side panel, and the gap between it and the map.
side_panel_width  <- "300px"
side_panel_gap_px <- 16

# Width of the national view's row (side panel + gap + map column), as a CSS
# expression, shared by the row and the title above it.
# msa_pair_width() contains a 50% measured against its parent, so it is used
# only here, on the row, whose parent is the page (as for the MSA view); the
# map column inside the row takes what is left (flex:1) instead of reusing it.
# min(100%, ...) keeps the row on the page in a narrow window, where the map
# column shrinks and the side panel keeps its width.
national_row_width <- function() {
  paste0("min(100%, calc(", side_panel_width, " + ", side_panel_gap_px, "px + ", msa_pair_width(), "))")
}

# The row: side panel at the left, `main` (the map over the controls panel)
# filling the rest. align-items:stretch makes the side panel as tall as the map
# and controls together.
national_row <- function(main) {
  shiny::div(
    style = paste0(
      "width:", national_row_width(), "; margin:0 auto; display:flex; align-items:stretch;",
      " gap:", side_panel_gap_px, "px;"
    ),
    national_side_panel(),
    # min-width:0 lets the column shrink below the map's own width on a
    # narrow window, rather than pushing the row off the page.
    shiny::div(style = "flex:1; min-width:0;", main)
  )
}

# The side panel itself: guidance, the rotating paragraphs in the space below
# it, then the Data sources button at the bottom. space-between centres the
# paragraphs in the gap between the other two.
# flex:none + an explicit width guard it from being squeezed by the map beside
# it; margin:0 drops the well's default bottom margin so its bottom lines up with
# the controls panel's; overflow-y:auto scrolls the text if the window is short.
national_side_panel <- function() {
  shiny::wellPanel(
    style = paste0(
      "flex:none; width:", side_panel_width, "; margin:0; box-sizing:border-box;",
      " display:flex; flex-direction:column; justify-content:space-between;",
      " overflow-y:auto;"
    ),
    guidance(),
    rotating_paragraphs(),
    data_sources_button()
  )
}

# The paragraphs that rotate in the side panel, in order.
# TODO: replace with the final text.
side_panel_paragraphs <- c(
  "Paragraph one: a short point about the map, a sentence or two long.",
  "Paragraph two: another point, shown when the first fades out.",
  "Paragraph three: the last one, after which the sequence starts again."
)

# The side panel's rotating paragraphs: one shown at a time, each fading out
# before the next fades in, looping back to the first.
# It runs in the browser, with no server code:
#   - every paragraph is in the page, all in the same grid cell, so the box is
#     as tall as the longest and nothing below it moves as they change
#   - the one with class "active" is shown; the rest are faded out and hidden
#     (visibility, so screen readers skip them). The fade is a CSS opacity
#     transition of side_panel_fade_ms, dropped for readers who ask for
#     reduced motion
#   - each paragraph stays up just long enough to read: its word count times
#     side_panel_ms_per_word, at least side_panel_min_ms (constants.R),
#     worked out here and passed to the script
#   - the script fades the current paragraph out, waits for the fade, fades
#     the next in, and holds it for its time; it holds on while the pointer is
#     over the box, so a reader can finish
# Sizes are px: Bootstrap 3 sets the root font size to 10px, so rem is tiny.
rotating_paragraphs <- function(id = "side-rotator") {
  words   <- lengths(strsplit(trimws(side_panel_paragraphs), "\\s+"))
  hold_ms <- pmax(side_panel_min_ms, words * side_panel_ms_per_word)
  shiny::tags$div(
    id = id, class = "side-rotator",
    shiny::tags$style(shiny::HTML(paste(
      paste0("#", id, " { margin: 20px 0; display: grid; }"),
      paste0("#", id, " p { grid-area: 1 / 1; margin: 0; font-size: 15px; line-height: 1.4;"),
      paste0("  color: #D0D0D0; opacity: 0; visibility: hidden;"),
      paste0("  transition: opacity ", side_panel_fade_ms, "ms, visibility ", side_panel_fade_ms, "ms; }"),
      paste0("#", id, " p.active { opacity: 1; visibility: visible; }"),
      "@media (prefers-reduced-motion: reduce) {",
      paste0("  #", id, " p { transition: none; } }"),
      sep = "\n"
    ))),
    lapply(seq_along(side_panel_paragraphs), function(i) {
      shiny::tags$p(class = if (i == 1) "active" else NULL, side_panel_paragraphs[i])
    }),
    shiny::tags$script(shiny::HTML(sprintf(
      "(function() {
         var box = document.getElementById('%s');
         var paras = box.querySelectorAll('p');
         var hold = [%s], fade = %d;
         var i = 0, hovered = false;
         box.addEventListener('mouseenter', function() { hovered = true; });
         box.addEventListener('mouseleave', function() { hovered = false; });
         function next() {
           if (hovered) { setTimeout(next, 500); return; }
           paras[i].classList.remove('active');
           setTimeout(function() {
             i = (i + 1) %% paras.length;
             paras[i].classList.add('active');
             setTimeout(next, fade + hold[i]);
           }, fade);
         }
         setTimeout(next, fade + hold[0]);
       })();",
      id, paste(as.integer(hold_ms), collapse = ", "), as.integer(side_panel_fade_ms)
    )))
  )
}

# The introduction at the top of the side panel: three paragraphs at 17.5px
# (1.5px under the darkly theme's 19px h4). The last two are placeholders.
side_panel_text_px <- 17.5

guidance <- function() {
  para <- function(text, last = FALSE) {
    shiny::p(style = if (last) "margin-bottom:0;" else "margin-bottom:12px;", text)
  }
  shiny::tags$div(
    class = "side-guidance",
    style = paste0("font-size:", side_panel_text_px, "px; line-height:1.35;"),
    # A drop cap on the first paragraph, as at the start of a book chapter: its
    # first letter, in the app's Marcellus (app_font_family; its serifs read as
    # a book initial, where the titles' Federo "I" is a plain bar), floats at
    # the left about three lines tall, and the text wraps beside it.
    # ::first-letter styles just that letter, so the text itself is unchanged.
    shiny::tags$style(shiny::HTML(paste0(
      ".side-guidance p:first-of-type::first-letter {",
      " float: left; font-family: ", app_font_family, "; font-size: 4.1em;",
      " line-height: 0.82; padding: 5px 7px 0 0; }"
    ))),
    para("The story of America's great metropolises in the course of the new millennium is one of growth. Much of this growth occured in the country's largest metro-areas, centers of industry, institutions and most importatntly, jobs."),
    para("This map shows how the country's largest metro areas have absorbed population differently, visualizing the changes in their physical footprints and measuring how efficiently they have grown."),
    para("Select an MSA to view more data and to see how it compares to others.", last = TRUE)
  )
}

# A "Data sources" button at the bottom of the side panel that opens the
# sources (data_sources()) in a pop-up.
# It is a plain Bootstrap 3 modal (the darkly theme's Bootstrap), opened and
# closed in the browser by Bootstrap's data-toggle / data-dismiss attributes,
# so it needs no server code. Clicking outside it, the close button or Escape
# closes it.
data_sources_button <- function() {
  shiny::tagList(
    shiny::tags$div(
      shiny::tags$button(
        # btn-block: the full width of the side panel
        type = "button", class = "btn btn-default btn-block", style = "font-size:16px; padding:10px 12px;",
        `data-toggle` = "modal", `data-target` = "#data-sources-modal",
        "Data sources"
      )
    ),
    shiny::tags$div(
      id = "data-sources-modal", class = "modal fade", tabindex = "-1", role = "dialog",
      `aria-labelledby` = "data-sources-title",
      shiny::tags$div(
        class = "modal-dialog", role = "document",
        shiny::tags$div(
          class = "modal-content",
          shiny::tags$div(
            class = "modal-header",
            shiny::tags$button(
              type = "button", class = "close", `data-dismiss` = "modal", `aria-label` = "Close",
              shiny::tags$span(`aria-hidden` = "true", shiny::HTML("&times;"))
            ),
            shiny::tags$h4(class = "modal-title", id = "data-sources-title", "Data Sources")
          ),
          shiny::tags$div(class = "modal-body", data_sources())
        )
      )
    )
  )
}

# Every source behind the app, shown in the Data sources pop-up: the only place
# the app credits its data (the MSA view's ribbons carry no credits). Sources
# are grouped by the part of the app they feed, and each says in a short muted
# line what it is used for. The CARTO / OpenStreetMap credit also stays
# on the dot map's tiles, where their terms require it.
data_sources <- function() {
  # One group per part of the app, each a small muted heading over its sources.
  group <- function(title, ...) {
    shiny::tags$div(class = "src-group", shiny::tags$div(class = "src-heading", title), ...)
  }
  # One source: its name, then what the app uses it for on a muted line below.
  src <- function(name, use) {
    shiny::tags$div(class = "src", shiny::tags$div(name), shiny::tags$div(class = "src-use", use))
  }
  shiny::tags$div(
    class = "data-sources",
    shiny::tags$style(shiny::HTML(paste(
      # px, not rem: Bootstrap 3 sets the root font size to 10px, so rem is tiny
      ".data-sources { font-size: 15px; line-height: 1.35; }",
      ".data-sources .src-group + .src-group { margin-top: 16px; }",
      ".data-sources .src-heading { font-size: 11.5px; letter-spacing: 0.08em; text-transform: uppercase;",
      "  color: #8C8C8C; margin-bottom: 5px; }",
      ".data-sources .src + .src { margin-top: 8px; }",
      ".data-sources .src-use { color: #A8A8A8; font-size: 13px; }",
      sep = "\n"
    ))),
    group(
      "Population",
      src("U.S. Census Bureau, Population Estimates, 1999\u20132024",
          "County estimates summed to metros"),
      src("Office of Management and Budget, metro delineations, 2023",
          "The counties in each metro"),
      src("U.S. Census Bureau, American Community Survey, 2024",
          "Choosing the 30 largest metros")
    ),
    group(
      "Dot maps",
      src("U.S. Census Bureau, 2000 and 2020 Census",
          "Block populations"),
      # The crosswalks' terms of use require this citation in full. Version as
      # cited in README.md; check it against NHGIS's citation page when updating.
      src("IPUMS NHGIS, block-to-block-group crosswalks",
          paste("Manson, S., Schroeder, J., Van Riper, D., Knowles, K., Kugler, T., Roberts, F.,",
                "and Ruggles, S. IPUMS National Historical Geographic Information System:",
                "Version 19.0. Minneapolis, MN: IPUMS, 2024. doi:10.18128/D050.V19.0"))
    ),
    group(
      "Land cover",
      src("U.S. Geological Survey, Annual NLCD, Collection 1.0, 1999\u20132024",
          "Developed land")
    ),
    group(
      "Maps",
      src("U.S. Census Bureau, TIGER/Line and cartographic boundaries",
          "Metro, state, county, block group and water boundaries"),
      src("Natural Earth",
          "Shaded relief, rivers, lakes, Canada and Mexico"),
      src("\u00a9 OpenStreetMap contributors, \u00a9 CARTO",
          "Dot map tiles")
    )
  )
}
