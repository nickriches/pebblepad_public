


# STREAMLINING APP
# 
# This R file provides procedures to streamline the shinylive app. It ensures that only the necessary dependencies are exported
# 
# 1 WHEN EXPORTING, MAKE SURE THAT YOU START WITH NO PACKAGES INSTALL. THIS CODE IS USED TO UNLOAD ALL PACKAGES

pacman::p_unload(pacman::p_loaded(), character.only = TRUE)


1# 2 RUN APP TO LOAD LIBRARIES

source("app.R")

# 
# 3 INITIAL EXPORTS PROVIDE WARNING MESSAGES THAT THE INSTALLED VERSION OF THE FOLLOWING PACKAGES IS NOT CONSISTENT WITH THE WEBR VERSIONS. THE FOLLOWING CODE IS USED TO INSTALL VERSIONSCONSISTENT WITH WEBR
#
# remotes::install_version("koRpus", version = "0.13-8")
# remotes::install_version("koRpus.lang.en", version = "0.1-4")
# remotes::install_version("xfun", version = "0.53")
# remotes::install_version("readtext", version = "0.92.1")
# 
# 4 RCONNECT PROVED A PROBLEM WITH INITIAL EXPORTS. IT IS NOT IN FACT REQUIRED. THE FOLLOWING COES REMOVED IT. 
# 
# remove.packages("rsconnect")
# 
# 5 THE FOLLOWING EXPORTS THEN RUNS THE APP
#
# MAKE SURE RIGHT shinylive PACKAGE IS BEING USED
# 

install.packages("shinylive")

shinylive::export(appdir = ".", destdir = "docs")

httpuv::runStaticServer("docs/", port = 8008)
# 
# TO CHECK DEPENDENCIES AND IMPORTS FOR ALL PACKAGES. NB APP SEEMS TO WORK WITH ONLY DEPENDENCIES
# 
# package_list = c("shiny", "DT", "dplyr", "stringr", "udpipe", "textcat", "zoo", "koRpus", "koRpus.lang.en", "colourpicker", "readtext")
# 
# Depends = ""
# Imports = ""
# 
# for (i in 1:length(package_list)){
#   d = utils::packageDescription(package_list[i])
#   Depends = paste(Depends, d[c("Depends")])
#   Imports = paste(Imports, d[c("Imports")])
# }

# WE CAN SEE THAT IN ADDITION TO THE MAIN PACKAGES WE NEED TO ALSO ENSURE THAT methods, stats, AND sylly ARE INSTALLED.

# NB FINAL APPROACH - REMOVE ALL PACKAGES WHICH ARE GREATER THAN 1M AND NOT AN INCLUDED PACKAGE OR IMPORT

