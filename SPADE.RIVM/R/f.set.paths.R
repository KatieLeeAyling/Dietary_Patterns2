f.set.paths <-
	function(spade.output.path = NULL, csv, ia.method)
{
	# SET THE SPADE.FOLDERS
	assign("SPADE.FOLDERS", c("1_plots", "2_logbooks","3_excel_tables", 
			"4_r_binaries"), pos = 1)
	#
	# SPADE  set name of folder for SPADE output in SPADE.OUTPUT.PATH
	#
	if (length(grep(":", spade.output.path)) > 0)
		path.txt <- spade.output.path
	else
		path.txt <- paste0(getwd(), "/", spade.output.path)
	
	.MESSAGE_FOLDERS <<- 				
		c("\n=====================================================================",
			paste0("\n   The SPADE output is saved in \n   ", path.txt, "\n"),
			"\n   -  Diagnostic plots       can be found in   ", SPADE.FOLDERS[1],
			"\n   -  Log files              can be found in   ", SPADE.FOLDERS[2],
			"\n   -  Excel output tables    can be found in   ", SPADE.FOLDERS[3],
			"\n\n   -  The model and table R-binaries in  ", SPADE.FOLDERS[4],
			"\n      are saved for experts in R",
			"\n=====================================================================\n")
	if (is.null(spade.output.path)){
		#default folder name if nothing is specified:  "0_SPADE_OUTPUT"
		if (!exists(SPADE.OUTPUT.PATH, where = 1, inher = FALSE))
			if (!exists("0_SPADE_OUTPUT", where = 1, inher = FALSE))
				SPADE.OUTPUT.PATH <<- SPADE.OUTPUT.PATH <- "0_SPADE_OUTPUT/" 
			else
				SPADE.OUTPUT.PATH <<- SPADE.OUTPUT.PATH <- "000_SPADE_OUTPUT/" 
		spade.output.path <- SPADE.OUTPUT.PATH
	}
	if (spade.output.path != SPADE.OUTPUT.PATH)
		assign("SPADE.OUTPUT.PATH", spade.output.path, pos = 1)
	spade.output.path <- paste0(spade.output.path, "/")
	SPADE.OUTPUT.PATH <- paste0(spade.output.path, "/")
	#
	# Change if necessary "\"into "/" in SPADE.OUTPUT.PATH
	#
	SPADE.OUTPUT.PATH <<- gsub("\\\\", "/", SPADE.OUTPUT.PATH)
	SPADE.OUTPUT.PATH <<- gsub("//", "/", SPADE.OUTPUT.PATH)
	#
	# CREATE folder SPADE.OUTPUT.PATH if needed
	# attention: for the exists check: strip "/"!
	dir.create (SPADE.OUTPUT.PATH, showWarnings = FALSE)
	#
	# CREATE the 5 sub folders in SPADE.OUTPUT.PATH
	#        ATTENTION: use only lower case in the names for unix compatibility
	#
	for (fldr in SPADE.FOLDERS)
		if (!dir.exists(paste0(SPADE.OUTPUT.PATH, fldr)))
			dir.create (paste0(SPADE.OUTPUT.PATH, fldr))
	if (!is.null(csv) || !is.null(ia.method))
		warning("\n arguments csv.output.path and ia.method are not used anymore",
			"\n SPADE scripts will still work, but you can avoid this warning",
			"\n by removing csv.output.path and ia.method from your scripts\n",
			immediate. = TRUE)
	return(SPADE.OUTPUT.PATH)
}
