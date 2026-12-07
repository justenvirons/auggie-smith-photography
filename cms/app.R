library(shiny)
library(bslib)
library(jsonlite)
library(DT)
library(tools)

# ── Paths & config ─────────────────────────────────────────────────────────────
DATA_FILE <- "data/photos.json"
IMG_DIR   <- normalizePath("images", mustWork = FALSE)

CATEGORIES <- c(
  "Landscapes"   = "landscapes",
  "Portraits"    = "portraits",
  "Street"       = "street",
  "Architecture" = "architecture"
)

# ── Upload size limits ────────────────────────────────────────────────────────
# Largest file the browser may send. Anything bigger is refused before it
# reaches the app. nginx's client_max_body_size for /cms must be at least this.
MAX_UPLOAD_MB <- 50
options(shiny.maxRequestSize = MAX_UPLOAD_MB * 1024^2)

# Photos larger than this (in MB or in pixels on the long edge) are resized and
# re-compressed on upload, so the public site stays fast.
OPTIMIZE_OVER_MB <- 2
MAX_LONG_EDGE    <- 2560
JPEG_QUALITY     <- 85

# Login comes from CMS_USER / CMS_PASS in the shiny user's ~/.Renviron.
# There is no built-in fallback password: without both, sign-in stays closed.
CMS_USER <- Sys.getenv("CMS_USER")
CMS_PASS <- Sys.getenv("CMS_PASS")
AUTH_CONFIGURED <- nzchar(CMS_USER) && nzchar(CMS_PASS)

# Brute-force guard, shared by every browser session of this app: after
# MAX_FAILS wrong sign-ins within FAIL_WINDOW, sign-in pauses for everyone.
MAX_FAILS   <- 8
FAIL_WINDOW <- 15 * 60   # seconds
auth_fails  <- new.env()
auth_fails$times <- numeric()

dir.create(IMG_DIR, showWarnings = FALSE, recursive = TRUE)
addResourcePath("photos", IMG_DIR)

# ── Helpers ────────────────────────────────────────────────────────────────────
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b

empty_photos <- function() {
  data.frame(
    id = character(), filename = character(), category = character(),
    title = character(), description = character(),
    featured = logical(), upload_date = character(),
    stringsAsFactors = FALSE
  )
}

read_photos <- function() {
  if (!file.exists(DATA_FILE)) return(empty_photos())
  tryCatch({
    raw <- fromJSON(DATA_FILE, simplifyDataFrame = TRUE)
    if (is.null(raw) || length(raw) == 0) return(empty_photos())
    df  <- as.data.frame(raw, stringsAsFactors = FALSE)
    for (col in c("id","filename","category","title","description","featured","upload_date")) {
      if (!col %in% names(df))
        df[[col]] <- if (col == "featured") logical(nrow(df)) else character(nrow(df))
    }
    df
  }, error = function(e) empty_photos())
}

write_photos <- function(photos) {
  dir.create(dirname(DATA_FILE), showWarnings = FALSE, recursive = TRUE)
  write_json(photos, DATA_FILE, pretty = TRUE, auto_unbox = TRUE)
}

fmt_mb <- function(bytes) sprintf("%.1f MB", bytes / 1024^2)

#' Shrink a photo that is too big for the web.
#'
#' Rotates it upright from its EXIF orientation, fits it inside MAX_LONG_EDGE,
#' removes metadata (including any GPS location), and re-encodes it. Opaque
#' images become JPEGs; images with transparency stay PNG. GIFs (which may be
#' animated) and small photos are left untouched. If the magick package is not
#' installed, or anything fails, the original is kept.
#'
#' @return list(path, ext, optimized, before, after, error)
optimize_image <- function(path, ext) {
  before <- file.size(path)
  keep   <- list(path = path, ext = ext, optimized = FALSE,
                 before = before, after = before, error = NULL)
  if (ext == "gif" || !requireNamespace("magick", quietly = TRUE)) return(keep)

  tryCatch({
    img  <- magick::image_read(path)[1]
    info <- magick::image_info(img)
    too_big <- before > OPTIMIZE_OVER_MB * 1024^2 ||
               max(info$width, info$height) > MAX_LONG_EDGE
    if (!too_big) return(keep)

    img <- magick::image_orient(img)
    img <- magick::image_resize(img, sprintf("%dx%d>", MAX_LONG_EDGE, MAX_LONG_EDGE))
    img <- magick::image_strip(img)

    has_alpha <- ext %in% c("png", "webp") && isTRUE(info$matte)
    out_ext   <- if (has_alpha) "png" else "jpg"
    out       <- tempfile(fileext = paste0(".", out_ext))

    if (has_alpha) {
      magick::image_write(img, out, format = "png")
    } else {
      img <- magick::image_flatten(magick::image_background(img, "white"))
      magick::image_write(img, out, format = "jpeg", quality = JPEG_QUALITY)
    }

    after <- file.size(out)
    if (is.na(after) || after >= before) return(keep)
    list(path = out, ext = out_ext, optimized = TRUE, before = before, after = after,
         error = NULL)
  }, error = function(e) {
    # e.g. the server's ImageMagick limits (16K px per side, 128 MP) are exceeded
    message("Image optimization failed, keeping original: ", conditionMessage(e))
    keep$error <- conditionMessage(e)
    keep
  })
}

save_upload <- function(file_info, category) {
  ext  <- tolower(file_ext(file_info$name))
  if (ext == "jpeg") ext <- "jpg"
  opt  <- optimize_image(file_info$datapath, ext)
  id   <- paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "-", sample(1000L:9999L, 1L))
  name <- paste0(id, ".", opt$ext)
  dest <- file.path(IMG_DIR, category)
  dir.create(dest, showWarnings = FALSE, recursive = TRUE)
  file.copy(opt$path, file.path(dest, name), overwrite = TRUE)
  list(id = id, filename = name, optimized = opt$optimized,
       before = opt$before, after = opt$after, error = opt$error)
}

photo_src <- function(category, filename) paste0("photos/", category, "/", filename)

stat_card <- function(label, n) {
  card(
    class = "stat-card text-center",
    card_body(
      padding = "0.8rem",
      div(class = "stat-num", n),
      div(class = "stat-lbl text-muted", label)
    )
  )
}

# ── Login page ─────────────────────────────────────────────────────────────────
login_page <- function() {
  tagList(
    div(
      class = "login-page",
      div(
        class = "login-card",
        div(class = "brand-badge", "AS"),
        h4("Auggie Smith Photography", class = "mt-3 mb-1"),
        p(class = "text-muted small mb-3", "Content Management System"),
        textInput("login_user", NULL, placeholder = "Username", width = "100%"),
        passwordInput("login_pass", NULL, placeholder = "Password", width = "100%"),
        actionButton("login_btn", "Sign In", class = "btn-primary w-100 mt-2"),
        uiOutput("login_msg")
      )
    )
  )
}

# ── CMS page ───────────────────────────────────────────────────────────────────
cms_page <- function() {
  tagList(
    # Top navbar
    div(
      class = "cms-navbar",
      div(
        class = "cms-brand",
        span(class = "brand-badge-sm", "AS"),
        span("Auggie Smith Photography — CMS")
      ),
      div(
        class = "cms-nav-tabs",
        tags$button(class = "cms-tab active", `data-tab` = "dashboard",
                    tags$i(class = "fa-solid fa-gauge-high"), " Dashboard"),
        tags$button(class = "cms-tab", `data-tab` = "upload",
                    tags$i(class = "fa-solid fa-cloud-arrow-up"), " Upload"),
        tags$button(class = "cms-tab", `data-tab` = "manage",
                    tags$i(class = "fa-solid fa-images"), " Manage")
      ),
      div(
        class = "cms-navbar-right",
        actionButton("publish_btn",
                     HTML('<i class="fa-solid fa-rocket"></i> Publish Site'),
                     class = "btn-sm btn-publish me-2"),
        actionButton("logout_btn",
                     HTML('<i class="fa-solid fa-arrow-right-from-bracket"></i> Log Out'),
                     class = "btn-sm btn-outline-light")
      )
    ),

    # Tab: Dashboard
    div(
      id = "tab-dashboard", class = "cms-panel active",
      div(
        class = "cms-content",
        h4("Dashboard"),
        uiOutput("dash_stats"),
        hr(class = "my-4"),
        h5("Recent Uploads"),
        uiOutput("dash_recent")
      )
    ),

    # Tab: Upload
    div(
      id = "tab-upload", class = "cms-panel",
      div(
        class = "cms-content",
        h4("Upload New Photo"),
        layout_columns(
          col_widths = c(5, 7),
          card(
            card_header("Photo Details"),
            card_body(
              fileInput("upload_file", "Select image",
                        accept = c("image/jpeg","image/png","image/webp","image/gif"),
                        placeholder = "JPG, PNG, WebP or GIF"),
              p(class = "text-muted small mt-n2",
                sprintf("Up to %d MB. Photos over %d MB or wider than %d px are resized automatically.",
                        MAX_UPLOAD_MB, OPTIMIZE_OVER_MB, MAX_LONG_EDGE)),
              textInput("upload_title", "Title", placeholder = "e.g. Mountain Sunrise at Dawn"),
              selectInput("upload_category", "Category", choices = CATEGORIES),
              textAreaInput("upload_desc", "Description (optional)",
                            placeholder = "Caption or notes", rows = 3),
              checkboxInput("upload_featured",
                            HTML('<i class="fa-solid fa-star" style="color:#c8a96e"></i> Feature on homepage'),
                            value = FALSE),
              actionButton("upload_btn",
                           HTML('<i class="fa-solid fa-upload"></i> Upload Photo'),
                           class = "btn-primary mt-1"),
              uiOutput("upload_msg")
            )
          ),
          card(
            card_header("Preview"),
            card_body(
              style = "min-height:320px; display:flex; align-items:center; justify-content:center;",
              uiOutput("preview_wrap")
            )
          )
        )
      )
    ),

    # Tab: Manage
    div(
      id = "tab-manage", class = "cms-panel",
      div(
        class = "cms-content",
        h4("Manage Photos"),
        div(
          class = "d-flex align-items-center gap-3 mb-3",
          div(
            style = "width:220px;",
            selectInput("filter_cat", NULL,
                        choices = c("All Categories" = "all", CATEGORIES),
                        selected = "all")
          ),
          uiOutput("manage_count")
        ),
        DTOutput("photos_dt")
      )
    ),

  )
}

# ── Main UI ────────────────────────────────────────────────────────────────────
ui <- fluidPage(
  theme = bs_theme(bootswatch = "darkly", primary = "#c8a96e"),
  tags$head(
    tags$link(
      rel  = "stylesheet",
      href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.5.0/css/all.min.css"
    ),
    includeCSS("www/cms.css"),
    includeScript("www/cms.js")
  ),
  uiOutput("root_ui")
)

# ── Server ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  logged_in  <- reactiveVal(FALSE)
  photos_rv  <- reactiveVal(read_photos())
  edit_id_rv <- reactiveVal(NULL)
  del_id_rv  <- reactiveVal(NULL)

  # Root UI switch
  output$root_ui <- renderUI({
    if (logged_in()) cms_page() else login_page()
  })

  # ── Auth ───────────────────────────────────────────────────────────────────
  login_error <- function(icon, text) {
    output$login_msg <- renderUI(
      div(class = "alert alert-danger mt-2 py-2 small",
          tags$i(class = paste0("fa-solid fa-", icon)), " ", text)
    )
  }

  observeEvent(input$login_btn, {
    now <- as.numeric(Sys.time())
    auth_fails$times <- auth_fails$times[auth_fails$times > now - FAIL_WINDOW]

    if (!AUTH_CONFIGURED) {
      login_error("circle-xmark", "Sign-in is not set up on this server.")
      return()
    }
    if (length(auth_fails$times) >= MAX_FAILS) {
      login_error("lock", "Too many failed attempts. Try again in 15 minutes.")
      return()
    }

    ok <- identical(trimws(input$login_user %||% ""), CMS_USER) &&
          identical(input$login_pass %||% "", CMS_PASS)
    if (ok) {
      logged_in(TRUE)
    } else {
      auth_fails$times <- c(auth_fails$times, now)
      Sys.sleep(1)
      login_error("circle-xmark", "Invalid credentials.")
    }
  })

  observeEvent(input$logout_btn, logged_in(FALSE))

  # ── Dashboard ──────────────────────────────────────────────────────────────
  output$dash_stats <- renderUI({
    p  <- photos_rv()
    n  <- nrow(p)
    cn <- function(cat) if (n > 0) sum(p$category == cat, na.rm = TRUE) else 0L
    layout_columns(
      col_widths = c(2, 2, 2, 2, 2, 2),
      stat_card("Total Photos", n),
      stat_card("Featured", if (n > 0) sum(p$featured, na.rm = TRUE) else 0L),
      stat_card("Landscapes",   cn("landscapes")),
      stat_card("Portraits",    cn("portraits")),
      stat_card("Street",       cn("street")),
      stat_card("Architecture", cn("architecture"))
    )
  })

  output$dash_recent <- renderUI({
    p <- photos_rv()
    if (nrow(p) == 0)
      return(p(class = "text-muted", "No photos uploaded yet."))
    recent <- p[seq(nrow(p), max(1L, nrow(p) - 5L)), ]
    div(
      class = "recent-grid",
      lapply(seq_len(nrow(recent)), function(i) {
        r <- recent[i, ]
        div(
          class = "recent-card",
          tags$img(src = photo_src(r$category, r$filename),
                   alt = r$title, class = "recent-img"),
          div(class = "recent-meta",
            div(class = "recent-title fw-semibold small", r$title),
            span(class = "badge bg-secondary", r$category)
          )
        )
      })
    )
  })

  # ── Upload ─────────────────────────────────────────────────────────────────
  output$preview_wrap <- renderUI({
    if (is.null(input$upload_file)) {
      div(class = "text-muted",
          tags$i(class = "fa-solid fa-image fa-2x mb-2"),
          br(), "No file selected")
    } else {
      imageOutput("preview_img", width = "100%", height = "auto", inline = TRUE)
    }
  })

  output$preview_img <- renderImage({
    req(input$upload_file)
    list(src         = input$upload_file$datapath,
         contentType = input$upload_file$type,
         style       = "max-width:100%; max-height:320px; object-fit:contain;")
  }, deleteFile = FALSE)

  observeEvent(input$upload_btn, {
    req(input$upload_file)
    title <- trimws(input$upload_title %||% "")

    if (nchar(title) == 0) {
      output$upload_msg <- renderUI(
        div(class = "alert alert-warning mt-2 py-2 small",
            tags$i(class = "fa-solid fa-triangle-exclamation"), " Title is required.")
      )
      return()
    }

    ext <- tolower(file_ext(input$upload_file$name))
    if (!ext %in% c("jpg","jpeg","png","webp","gif")) {
      output$upload_msg <- renderUI(
        div(class = "alert alert-danger mt-2 py-2 small",
            tags$i(class = "fa-solid fa-circle-xmark"),
            " Unsupported file type. Use JPG, PNG, WebP, or GIF.")
      )
      return()
    }

    cat   <- input$upload_category
    saved <- save_upload(input$upload_file, cat)

    new_row <- data.frame(
      id          = saved$id,
      filename    = saved$filename,
      category    = cat,
      title       = title,
      description = trimws(input$upload_desc %||% ""),
      featured    = isTRUE(input$upload_featured),
      upload_date = as.character(Sys.Date()),
      stringsAsFactors = FALSE
    )

    updated <- rbind(photos_rv(), new_row)
    write_photos(updated)
    photos_rv(updated)

    updateTextInput(session,    "upload_title", value = "")
    updateTextAreaInput(session, "upload_desc",  value = "")
    updateCheckboxInput(session, "upload_featured", value = FALSE)

    if (!is.null(saved$error)) {
      output$upload_msg <- renderUI(
        div(class = "alert alert-warning mt-2 py-2 small",
            tags$i(class = "fa-solid fa-triangle-exclamation"),
            sprintf(paste(" “%s” was uploaded, but it was too large to resize automatically,",
                          "so it was saved at full size (%s). For a faster site, shrink it",
                          "to under %d px on its longest side and upload it again."),
                    title, fmt_mb(saved$before), MAX_LONG_EDGE))
      )
      return()
    }

    output$upload_msg <- renderUI(
      div(class = "alert alert-success mt-2 py-2 small",
          tags$i(class = "fa-solid fa-circle-check"),
          sprintf(' “%s” uploaded successfully.', title),
          if (isTRUE(saved$optimized))
            sprintf(" Resized for the web: %s → %s.", fmt_mb(saved$before), fmt_mb(saved$after)))
    )
  })

  # ── Manage ─────────────────────────────────────────────────────────────────
  filtered <- reactive({
    p   <- photos_rv()
    cat <- input$filter_cat %||% "all"
    if (nrow(p) == 0 || cat == "all") p else p[p$category == cat, ]
  })

  output$manage_count <- renderUI({
    n <- nrow(filtered())
    span(class = "text-muted small", sprintf("%d photo%s", n, if (n == 1L) "" else "s"))
  })

  output$photos_dt <- renderDT({
    p <- filtered()
    if (nrow(p) == 0) {
      return(datatable(data.frame(Status = "No photos found."),
                       options = list(dom = "t"), rownames = FALSE))
    }

    esc <- htmltools::htmlEscape

    tbl <- data.frame(
      ` `      = sprintf('<img src="%s" class="dt-thumb" alt="">',
                          photo_src(p$category, p$filename)),
      Title    = esc(p$title),
      Category = p$category,
      Featured = ifelse(
        p$featured,
        '<span class="badge bg-warning text-dark">Yes</span>',
        '<span class="badge bg-secondary">No</span>'
      ),
      Date     = p$upload_date,
      Actions  = sprintf(
        paste0(
          '<button class="btn btn-xs btn-outline-primary me-1" title="Edit" ',
          'onclick="Shiny.setInputValue(\'edit_id\',\'%1$s\',{priority:\'event\'})">',
          '<i class="fa fa-pen fa-xs"></i></button>',
          '<button class="btn btn-xs btn-outline-danger" title="Delete" ',
          'onclick="Shiny.setInputValue(\'del_id\',\'%1$s\',{priority:\'event\'})">',
          '<i class="fa fa-trash fa-xs"></i></button>'
        ),
        p$id
      ),
      check.names      = FALSE,
      stringsAsFactors = FALSE
    )

    datatable(
      tbl,
      escape    = FALSE,
      rownames  = FALSE,
      options   = list(
        pageLength = 10,
        dom        = "frtip",
        autoWidth  = FALSE,
        columnDefs = list(
          list(orderable = FALSE, targets = c(0L, 5L)),
          list(width = "72px",  targets = 0L),
          list(width = "88px",  targets = 5L)
        )
      )
    )
  })

  # Render the DataTable even when its panel is hidden
  outputOptions(output, "photos_dt", suspendWhenHidden = FALSE)

  # ── Edit modal ─────────────────────────────────────────────────────────────
  observeEvent(input$edit_id, {
    id  <- input$edit_id
    p   <- photos_rv()
    row <- p[p$id == id, ]
    if (nrow(row) == 0) return()

    edit_id_rv(id)
    showModal(modalDialog(
      title     = "Edit Photo",
      size      = "m",
      easyClose = TRUE,
      textInput("modal_title",    "Title",
                value = row$title, width = "100%"),
      selectInput("modal_category", "Category",
                  choices = CATEGORIES, selected = row$category, width = "100%"),
      textAreaInput("modal_desc", "Description",
                    value = row$description %||% "", rows = 3, width = "100%"),
      checkboxInput("modal_featured", "Feature on homepage",
                    value = isTRUE(row$featured)),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("save_edit", "Save Changes", class = "btn-primary")
      )
    ))
  })

  observeEvent(input$save_edit, {
    id  <- edit_id_rv()
    if (is.null(id)) return()

    p   <- photos_rv()
    idx <- which(p$id == id)
    if (length(idx) == 0) return()

    old_cat <- p$category[idx]
    new_cat <- input$modal_category

    if (old_cat != new_cat) {
      old_path <- file.path(IMG_DIR, old_cat, p$filename[idx])
      new_dir  <- file.path(IMG_DIR, new_cat)
      dir.create(new_dir, showWarnings = FALSE, recursive = TRUE)
      if (file.exists(old_path))
        file.rename(old_path, file.path(new_dir, p$filename[idx]))
      p$category[idx] <- new_cat
    }

    p$title[idx]       <- trimws(input$modal_title)
    p$description[idx] <- trimws(input$modal_desc %||% "")
    p$featured[idx]    <- isTRUE(input$modal_featured)

    write_photos(p)
    photos_rv(p)
    edit_id_rv(NULL)
    removeModal()
  })

  # ── Delete modal ───────────────────────────────────────────────────────────
  observeEvent(input$del_id, {
    id  <- input$del_id
    p   <- photos_rv()
    row <- p[p$id == id, ]
    if (nrow(row) == 0) return()

    del_id_rv(id)
    showModal(modalDialog(
      title     = "Delete Photo",
      size      = "s",
      easyClose = TRUE,
      p(sprintf('Delete “%s”? This cannot be undone.', row$title)),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_del", "Delete", class = "btn-danger")
      )
    ))
  })

  observeEvent(input$confirm_del, {
    id <- del_id_rv()
    if (is.null(id)) return()

    p   <- photos_rv()
    row <- p[p$id == id, ]
    if (nrow(row) > 0) {
      img_path <- file.path(IMG_DIR, row$category, row$filename)
      if (file.exists(img_path)) file.remove(img_path)
      p <- p[p$id != id, ]
      write_photos(p)
      photos_rv(p)
    }

    del_id_rv(NULL)
    removeModal()
  })

  # ── Publish ────────────────────────────────────────────────────────────────
  observeEvent(input$publish_btn, {
    showModal(modalDialog(
      title     = HTML('<i class="fa-solid fa-rocket"></i> Publishing Site'),
      size      = "s",
      easyClose = FALSE,
      footer    = NULL,
      p("Re-rendering the site with the latest photos. This may take a minute…"),
      div(class = "progress mt-2",
          div(class = "progress-bar progress-bar-striped progress-bar-animated w-100"))
    ))

    quarto <- Sys.which("quarto")
    if (quarto == "") quarto <- "/usr/local/bin/quarto"

    project_root <- normalizePath(file.path(getwd(), ".."))

    result <- tryCatch(
      system2(quarto, args = c("render", project_root),
              stdout = TRUE, stderr = TRUE, wait = TRUE),
      error = function(e) structure(conditionMessage(e), status = 1L)
    )

    status <- attr(result, "status") %||% 0L
    removeModal()

    if (identical(status, 0L)) {
      showModal(modalDialog(
        title     = HTML('<i class="fa-solid fa-circle-check" style="color:#5cb85c"></i> Published'),
        size      = "s",
        easyClose = TRUE,
        p("Site rebuilt successfully. Changes are now live."),
        footer    = modalButton("Close")
      ))
    } else {
      showModal(modalDialog(
        title     = HTML('<i class="fa-solid fa-circle-xmark" style="color:#d9534f"></i> Render Failed'),
        size      = "l",
        easyClose = TRUE,
        p("quarto render returned an error:"),
        tags$pre(class = "small", paste(result, collapse = "\n")),
        footer    = modalButton("Close")
      ))
    }
  })
}

shinyApp(ui, server)
