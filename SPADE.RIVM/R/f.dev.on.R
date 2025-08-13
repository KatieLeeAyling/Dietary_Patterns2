#' Opens a graphical device for one or more plots
#' 
#' @param plot.dev integer 1, 2, 3 or 4'
#' @param spade.output.path, as usual the output path for the 4 SPADE folders
#' @param output.name string with the external output name for
#'        plot.dev in {2, 3, 4}
#' 
#' @details
#' Argument \code{plot.dev} is set in the SPADE functions. This arguments gives
#' the following plot output
#' 
#' \code{plot.dev = 1} plots to RStudio plotting device and outside RStudio
#' but within Windows, it plots to plot windows under Windows, which get their
#' Window number by .spade.plot.nr, a global variable in environment 1.
#' 
#' \code{plot.dev = 2}, plots to numbered \code{jpeg} files
#' 
#' \code{plot.dev = 3}, plots to numbered \code{wmf} files
#' 
#' \code{plot.dev = 4}, plots to a \code{pdf} file, which can contain many plots
#' The files with plots are save in spade.output.path/1_plots, in file
#' named output.name, with the right extension.
#' 
#' @return an opened graphical device (screen or file) 
#' 
#' @examples 
#' From \code{f.spade}:  f.dev.on(dev.ii, spade.output.path, output.name)
#' @export
f.dev.on <- function(plot.dev, spade.output.path = SPADE.OUTPUT.PATH,
	output.name = "output.name.dev.on")
{
	if (is.na(match(plot.dev, 1:4)))
		stop("f.dev.on: argument plot.dev must belong to {1, 2, 3, 4}")
	
	spade.output.path <- paste0(spade.output.path, "/", SPADE.FOLDERS[1], "/")
	if (Sys.getenv("RSTUDIO") == ""){
		if (exists(".spade.plot.nr", where = 1, inher = FALSE))
			.spade.plot.nr <<- plot.nr <- get(".spade.plot.nr", pos = 1) + 1
		else
			.spade.plot.nr <<- plot.nr <- 1
	}
	switch (plot.dev,
		{ 
			#-----------------
			#  plot.dev == 1
			#-----------------
			if (Sys.getenv("RSTUDIO") == ""){
				f.gs(plot.nr)                      
			} else 
				.Device <- "RStudioGD"
		}	, 
		 #-----------------
		 #  plot.dev == 2
		 #-----------------
		jpeg(paste0(spade.output.path, output.name, "_", plot.nr, ".jpg"), quality = 100)
		, 
		 #-----------------
		 #  plot.dev == 3
	 	#-----------------
		win.metafile(paste0(spade.output.path, output.name, "_", plot.nr, ".wmf"))
		,
		{ 
			#-----------------
			#  plot.dev == 4
			#-----------------
			if (is.null(dev.list()))
				pdf.close <- TRUE
			else
				pdf.close <- sum(names(dev.list()) == "pdf") ==  0
			if (pdf.close)
				pdf(paste0(spade.output.path, output.name, ".pdf"))
		}
	)
	return(invisible())
}
