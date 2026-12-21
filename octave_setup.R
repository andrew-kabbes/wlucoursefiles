library(knitr)

# ---------------------------------------------------------------
# 0. Remove stale Octave plots before rendering
# ---------------------------------------------------------------
plot_dir <- normalizePath(
  getOption("octave.plot.dir", getwd()),
  winslash = "/", mustWork = FALSE
)

dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

# Remove previously generated Octave PNG files
unlink(Sys.glob(file.path(plot_dir, "octave-*.png")))

# ---------------------------------------------------------------
# 1. Locate Octave (works on macOS, Linux, Windows)
# ---------------------------------------------------------------
find_octave <- function() {
  override <- Sys.getenv("OCTAVE_EXECUTABLE", unset = getOption("octave.path", ""))
  if (nzchar(override) && file.exists(override)) return(normalizePath(override))

  for (nm in c("octave-cli", "octave")) {
    p <- Sys.which(nm)
    if (nzchar(p)) return(unname(p))
  }

  candidates <- c(
    "/opt/homebrew/bin/octave-cli", "/usr/local/bin/octave-cli",
    "/opt/local/bin/octave-cli",
    rev(Sys.glob("/Applications/Octave*.app/Contents/Resources/usr/bin/octave-cli")),
    "/usr/bin/octave-cli", "/snap/bin/octave-cli",
    "/var/lib/flatpak/exports/bin/org.octave.Octave",
    "/home/linuxbrew/.linuxbrew/bin/octave-cli",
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

# GUI-launched RStudio often has a minimal PATH: make sure Octave's own folder
# (and Homebrew's, where gnuplot lives) is searchable.
extra_path <- c(dirname(octave_path), "/opt/homebrew/bin", "/usr/local/bin")
Sys.setenv(PATH = paste(c(extra_path, Sys.getenv("PATH")),
                        collapse = .Platform$path.sep))

# Helps Qt render without a display on Linux (harmless elsewhere)
if (Sys.info()[["sysname"]] == "Linux" && !nzchar(Sys.getenv("QT_QPA_PLATFORM")))
  Sys.setenv(QT_QPA_PLATFORM = "offscreen")

# ---------------------------------------------------------------
# 2. Folder for student-defined functions (stored as .m files)
# ---------------------------------------------------------------
octave_fn_dir <- file.path(tempdir(), "octave_fns")
dir.create(octave_fn_dir, showWarnings = FALSE)
Sys.setenv(OCTAVE_PATH = paste(c(octave_fn_dir, Sys.getenv("OCTAVE_PATH")),
                               collapse = .Platform$path.sep))

# ---------------------------------------------------------------
# 3. Custom Octave engine: stores functions, captures plots
# ---------------------------------------------------------------
# Plots are saved as PNGs in the working directory (the folder knitr runs in).
# To use another folder: options(octave.plot.dir = "some/folder")
if (!exists("default_octave", inherits = FALSE)) {
  default_octave <- knit_engines$get("octave")
}

octave_prelude <- c(
  "1;",                                   # marks the file as a script, not a function file
  "close all;",
  "set(0, 'defaultfigurevisible', 'off');"
)

# Saves each figure as a PNG, trying qt, then gnuplot
# (fltk can't print hidden figures, so it is never used).
octave_postamble <- function(prefix, dpi, w, h) {
  c(
    sprintf("__prefix = '%s';", gsub("'", "''", prefix, fixed = TRUE)),
    "__figs = sort(findall(0, 'type', 'figure'));",
    "__tks = available_graphics_toolkits();",
    "__pref = {'qt', 'gnuplot'};",
    "__pref = __pref(ismember(__pref, __tks));",
    "for __i = 1:numel(__figs)",
    "  __f = __figs(__i);",
    "  __fn = [__prefix num2str(__i) '.png'];",
    "  __done = false; __err = 'no usable graphics toolkit (need qt or gnuplot)';",
    "  for __k = 1:numel(__pref)",
    "    try",
    "      graphics_toolkit(__f, __pref{__k});",
    "      try",
    sprintf("        print(__f, __fn, '-dpng', '-r%d', '-S%d,%d');", dpi, w, h),
    "      catch",
    sprintf("        print(__f, __fn, '-dpng', '-r%d');", dpi),
    "      end",
    "      __done = true; break;",
    "    catch __e",
    "      __err = __e.message;",
    "    end",
    "  end",
    "  if ~__done",
    "    fprintf('Could not save figure %d: %s\\n', __i, __err);",
    "  end",
    "end",
    "close all;"
  )
}

knit_engines$set(octave = function(options) {
  txt <- paste(options$code, collapse = "\n")

  # Function-definition chunks: save as <name>.m, don't evaluate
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

  # Chunks that shouldn't run: just show the code
  if (isFALSE(options$eval)) return(knitr::engine_output(options, options$code, NULL))

  # Where to put the PNGs: working directory unless overridden
  plot_dir <- normalizePath(
    getOption("octave.plot.dir", getwd()),
      winslash = "/", mustWork = FALSE
    )
  
  dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
  
  stem <- paste0("octave-", gsub("[^A-Za-z0-9_-]", "_", options$label), "-")
  prefix_abs <- file.path(plot_dir, stem)
  
  dpi <- 150
  w <- round(options$fig.width  * dpi)
  h <- round(options$fig.height * dpi)

  # Write prelude + user code + postamble to a temporary script and run it
  script <- tempfile("octave_chunk_", fileext = ".m")
  writeLines(c(octave_prelude, options$code,
               octave_postamble(prefix_abs, dpi, w, h)), script)
  raw <- suppressWarnings(
    system2(octave_path, shQuote(normalizePath(script, winslash = "/")),
            stdout = TRUE, stderr = TRUE)
  )
  unlink(script)

  # Clean up the output: drop Octave's "toolkit is discouraged" warnings
  out <- paste(raw, collapse = "\n")
  out <- gsub("(?s)warning: using the \\w+ graphics toolkit is discouraged.*?recommended instead\\.\\s*",
              "", out, perl = TRUE)
  out <- sub("\\s+$", "", out)

  # One balanced code + output block, built by knitr itself
  block <- knitr::engine_output(options, code = options$code, out = out)

  # Collect the saved figures, in creation order
  files <- Sys.glob(paste0(prefix_abs, "*.png"))
  files <- files[order(as.integer(sub(".*?(\\d+)\\.png$", "\\1", files)))]
  
  message("Octave plots saved: ",
          if (length(files)) paste(files, collapse = ", ") else "(none)")
  
  # Open each saved image in Preview (macOS)
  if (interactive() && length(files) > 0) {
    for (file in files) {
      browseURL(normalizePath(file))
    }
  }
  
  imgs <- character(0)
  if (length(files)) {
    # bare filename if the PNG is in the working directory, else full path
    same_dir <- identical(plot_dir, normalizePath(getwd(), winslash = "/"))
    link <- if (same_dir) basename(files) else files
    # imgs <- sprintf("\n\n![](%s){width=50%%}\n\n", link)
    imgs <- sprintf("\n\n\\begin{center}\n\\includegraphics[width=0.5\\linewidth]{%s}\n\\end{center}\n\n", link)
  }
  paste(c(block, imgs), collapse = "\n")
})
