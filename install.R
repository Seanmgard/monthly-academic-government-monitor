# Install only missing packages. R 4.3+ is recommended. Use current CRAN binaries where available.
packages <- c("dplyr","tidyr","purrr","stringr","stringi","readr","readxl","httr2","curl","jsonlite","xml2",
              "openxlsx","pdftools","qpdf","digest","systemfonts","ragg","svglite","base64enc","zip")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
if (!all(vapply(packages, requireNamespace, logical(1), quietly = TRUE))) stop("Check missing packages above.")
if (packageVersion("dplyr") < "1.1.1") stop("Update dplyr to at least 1.1.1.")
if (!capabilities("cairo")) stop("Install a Cairo-enabled R distribution for vector PDF output.")
message("Ready. Source refresh_month.R for live data or run_monitor.R for the saved example.")
