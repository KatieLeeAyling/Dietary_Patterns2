#' What the function does (one line)
#' 
#' @param outname output.name of f.spade, starting with "test_"
#' @param verbose logical, default is F, do not show the complete path and file 
#'        name
#'
#' @return the content of zzz.table.bin in GS_path
#' @examples 
#' f.GoldenSt(outName)
#' @export
f.GoldenSt <- function(outName, verbose = FALSE){
	#outName <- substring(outName,6)
	GSpath <- paste0("R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE-TESTTHAT/",
		"bin_GOLDEN_STANDARD/")
	if (verbose)
		print(paste0(GSpath,outName,".table.bin"))
	load(paste0(GSpath,outName,".table.bin"))
	return(get(paste0(outName,".table")))
}