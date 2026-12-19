bundled_family <- "Pinyon Script"

bundled_font_path <- function() {
  system.file("fonts", "PinyonScript-Regular.ttf", package = "watercoxcomb",
              mustWork = TRUE)
}

# Font files to look for when 'systemfonts' is not there to ask.
font_files <- c("Snell Roundhand" = "SnellRoundhand.ttc",
                "Apple Chancery" = "Apple Chancery.ttf",
                "Pinyon Script" = "PinyonScript-Regular.ttf")

font_dirs <- function() {
  switch(Sys.info()[["sysname"]],
    Darwin = c("/System/Library/Fonts/Supplemental", "/Library/Fonts",
               "~/Library/Fonts"),
    Windows = c(file.path(Sys.getenv("WINDIR"), "Fonts"),
                file.path(Sys.getenv("LOCALAPPDATA"), "Microsoft", "Windows", "Fonts")),
    c("~/.local/share/fonts", "~/.fonts", "/usr/share/fonts", "/usr/local/share/fonts"))
}

# The device that will draw: the open one, else the one R would open.
device_name <- function() {
  if (grDevices::dev.cur() > 1) return(names(grDevices::dev.cur()))
  d <- getOption("device")
  if (is.character(d)) d else ""
}

font_installed <- function(family) {
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    fams <- c(systemfonts::system_fonts()$family,
              systemfonts::registry_fonts()$family)
    return(tolower(family) %in% tolower(fams))
  }
  file <- font_files[family]
  if (is.na(file)) return(FALSE)
  any(file.exists(file.path(path.expand(font_dirs()), file)))
}

#' A script font for the lettering
#'
#' Nightingale's diagram is lettered in a copperplate hand. `script_font()`
#' returns a font family you can pass as `family =`: the first font in
#' `prefer` that is installed (Snell Roundhand and Apple Chancery come with
#' macOS), otherwise Pinyon Script, a free script font that ships with this
#' package under the SIL Open Font License.
#'
#' If Pinyon Script is not installed either, it is loaded from the package
#' for this session through 'systemfonts'. Fonts loaded that way show on
#' devices from 'ragg' and 'svglite': [ggplot2::ggsave()] uses 'ragg' for PNG
#' when it is installed, and RStudio can use it for the plot pane (Tools >
#' Global Options > General > Graphics > Backend: AGG). For other devices,
#' run [install_script_font()] once. R's own [grDevices::pdf()] and
#' [grDevices::postscript()] devices can only use their built-in fonts, so
#' there the lettering is serif; use [grDevices::cairo_pdf()] for a PDF.
#'
#' @param prefer Font families to try first, in order.
#' @param quiet Suppress the message shown when the bundled font is loaded.
#' @return A font family name; `"serif"` if no script font can be used.
#' @examples
#' script_font()
#' @export
script_font <- function(prefer = c("Snell Roundhand", "Apple Chancery"),
                        quiet = FALSE) {
  if (device_name() %in% c("pdf", "postscript", "xfig", "pictex")) {
    if (!quiet) {
      message("pdf() and postscript() can only use their built-in fonts, so ",
              "the lettering is serif. Use cairo_pdf() or a 'ragg' device ",
              "for a script font.")
    }
    return("serif")
  }
  for (f in prefer) if (font_installed(f)) return(f)
  if (font_installed(bundled_family)) return(bundled_family)
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    systemfonts::register_font(bundled_family, plain = bundled_font_path())
    if (!quiet) {
      message("Using the bundled Pinyon Script font. It shows on 'ragg' and ",
              "'svglite' devices; run install_script_font() once for others.")
    }
    return(bundled_family)
  }
  if (!quiet) {
    message("No script font found, so the lettering uses serif. Install the ",
            "'systemfonts' and 'ragg' packages, or run install_script_font().")
  }
  "serif"
}

#' Install the bundled script font
#'
#' Copies Pinyon Script, the free script font that ships with the package,
#' into your user font folder so that every graphics device can use it, not
#' only 'ragg'. On Windows it is also registered for your user account; on
#' Linux the font cache is refreshed. No administrator rights are needed.
#' Restart R if an open device does not see the font yet.
#'
#' @param dir Folder to copy the font to. The default is your user font
#'   folder: `~/Library/Fonts` on macOS,
#'   `%LOCALAPPDATA%/Microsoft/Windows/Fonts` on Windows and
#'   `~/.local/share/fonts` elsewhere.
#' @return The path of the installed font file, invisibly.
#' @examples
#' \dontrun{
#' install_script_font()
#' nightingale_wash(family = "Pinyon Script")
#' }
#' @export
install_script_font <- function(dir = NULL) {
  os <- Sys.info()[["sysname"]]
  if (is.null(dir)) {
    dir <- switch(os,
      Darwin = "~/Library/Fonts",
      Windows = file.path(Sys.getenv("LOCALAPPDATA"), "Microsoft", "Windows", "Fonts"),
      "~/.local/share/fonts")
  }
  dir <- path.expand(dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  src <- bundled_font_path()
  dest <- file.path(dir, basename(src))
  if (!file.copy(src, dest, overwrite = TRUE)) {
    stop("Could not copy the font to ", dir, call. = FALSE)
  }
  if (os == "Windows") {
    system2("reg", c("add",
                     shQuote("HKCU\\Software\\Microsoft\\Windows NT\\CurrentVersion\\Fonts"),
                     "/v", shQuote("Pinyon Script (TrueType)"), "/t", "REG_SZ",
                     "/d", shQuote(normalizePath(dest)), "/f"),
            stdout = FALSE, stderr = FALSE)
  } else if (os != "Darwin" && nzchar(Sys.which("fc-cache"))) {
    system2("fc-cache", c("-f", shQuote(dir)), stdout = FALSE, stderr = FALSE)
  }
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    systemfonts::reset_font_cache()
  }
  message("Installed Pinyon Script to ", dest,
          ". Restart R if a graphics device does not see it yet.")
  invisible(dest)
}
