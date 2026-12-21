library(knitr)

find_octave <- function() {
  # Configure Octave graphics for R Markdown
  Sys.setenv(GNUTERM = "dumb")
  # 1. Explicit override: set OCTAVE_EXECUTABLE (or options(octave.path=...)) to force a location
  override <- Sys.getenv("OCTAVE_EXECUTABLE", unset = getOption("octave.path", ""))
  if (nzchar(override) && file.exists(override)) return(normalizePath(override))
  
  # 2. Anything on PATH (prefer the CLI build, which avoids launching the GUI)
  for (nm in c("octave-cli", "octave")) {
    p <- Sys.which(nm)
    if (nzchar(p)) return(unname(p))
  }
  
  # 3. Common install locations, newest version first
  candidates <- c(
    # macOS: Homebrew (Apple Silicon and Intel), MacPorts, Octave.app bundles
    "/opt/homebrew/bin/octave-cli", "/usr/local/bin/octave-cli",
    "/opt/local/bin/octave-cli",
    rev(Sys.glob("/Applications/Octave*.app/Contents/Resources/usr/bin/octave-cli")),
    # Linux: distro packages, Snap, Flatpak exports, Linuxbrew
    "/usr/bin/octave-cli", "/snap/bin/octave-cli",
    "/var/lib/flatpak/exports/bin/org.octave.Octave",
    "/home/linuxbrew/.linuxbrew/bin/octave-cli",
    # Windows: official installer (versioned folder under Program Files)
    rev(Sys.glob("C:/Program Files/GNU Octave/Octave-*/mingw64/bin/octave-cli.exe")),
    rev(Sys.glob("C:/Program Files/GNU Octave/Octave-*/mingw64/bin/octave.exe"))
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit)) return(hit[1])
  
  stop("Could not find Octave. Install it from https://octave.org, or set the ",
       "OCTAVE_EXECUTABLE environment variable to the full path of octave-cli.")
}

octave_path <- find_octave()
knitr::opts_chunk$set(engine.path = list(octave = octave_path))

octave_fn_dir <- file.path(tempdir(), "octave_fns")
dir.create(octave_fn_dir, showWarnings = FALSE)
Sys.setenv(OCTAVE_PATH = paste(c(octave_fn_dir, Sys.getenv("OCTAVE_PATH")), collapse = .Platform$path.sep))

if (!exists("default_octave", inherits = FALSE)) {
  default_octave <- knit_engines$get("octave")
}

knit_engines$set(octave = function(options) {
  txt <- paste(options$code, collapse = "\n")
  m <- regmatches(
    txt,
    regexec("(?m)^\\s*function\\s+(?:[^=\\n]*=\\s*)?([A-Za-z_]\\w*)", txt, perl = TRUE)
  )[[1]]
  if (length(m) == 2) {
    writeLines(options$code, file.path(octave_fn_dir, paste0(m[2], ".m")))
    options$eval <- FALSE
    out <- default_octave(options)
    message("Stored Octave function '", m[2], "'")
    return(out)
  }
  default_octave(options)
})
