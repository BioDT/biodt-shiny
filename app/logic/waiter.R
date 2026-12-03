box::use(
  shiny[tagList, h3, tags],
  waiter[spin_loaders],
)

#' @export
waiter_text <- function(
    message = h3("Working..."),
    style = "color: #414f2f;",
    css = NULL,
    spinner = spin_loaders(
      id = 19,
      color = "#414f2f"
    )) {
  if (is.null(css)) { # default
    css <- tags$style(
      paste0(
        ".waiter-content-overlay {
          background-image: url('../img/forest2.png');
          background-repeat: no-repeat;
          background-size: 100%;
          background-position: bottom;
          display: flex; ",
        style,
        "}"
      )
    )
  } else { # if someone wants to completely rewrite css of the loader
    css <- css
  }

  tagList(
    css,
    spinner,
    message,
  )
}

#' @export
update_waiter_status <- function(
    waiter,
    i18n,
    title,
    detail = NULL) {
  detail_text <- if (is.null(detail)) {
    "Please do not close the tab during this time."
  } else {
    detail
  }

  waiter$update(
    html = waiter_text(
      message = tagList(
        tags$h3(i18n$translate(title), style = "color: #414f2f;"),
        tags$br(),
        tags$h4(i18n$translate(detail_text), style = "color: #414f2f;"),
        tags$p(
          i18n$translate("Please do not close or reload this tab while the simulation runs. You can use other browser tabs."),
          style = "color: #414f2f;"
        )
      )
    )
  )
}
