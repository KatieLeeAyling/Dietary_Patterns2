#' Compares two SPADE output tables from two different SPADE versions
#' 
#' @param csvName1 string, name of the first csv file
#' @param version1 string with a version number
#' @param data1    string with the date in format "yyyymmdd"
#' @param csvName2 string, name of the second (corresponding) csv file
#' @param version2 string with a version number
#' @param data2    string with the date in format "yyyymmdd"
#' @param pthEclipse string, path name to the Eclipse folder,
#'                 default "R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse"
#' @param pthTest string with folder name of the SPADE test output,
#'                  default "SPADE test"
#' @param digits integer, the number of digits in the output tables
#' 
#' @return nothing, but the two tables are printed on the screen and the 
#'   difference table
#' @examples 
#' f.compareTestTables("man_3.1_p078_HI.csv","3.1","20150916",
#'   "man_4.0.13_p078_HI.csv","4.0.013","20170523",digits=2)
#' @export
f.compareTestTables <- function (csvName1, version1, date1, csvName2, version2,
	date2,	pthEclipse="R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse", pthTest="SPADE test",
	digits=0)
{
	#
	# ## 20201010 csv files are no longer saved use the xlsx files
	#
	message("This function should be rewritten from use of csv files to use xlsx")
	stop("Please, read above message")
	if (version1 <= 3.2){
		pth1 <- paste0(pthEclipse,"/",pthTest,"/01_CSV.OUTPUT_v",version1,"_",date1)
		#	print(paste0(pth1,"/",csvName))
		table1 <- read.csv(paste0(pth1,"/",csvName1),skip=1,header=1,sep=";") 
	} else {
		pth1 <- paste0(pthEclipse, "/", pthTest, "/00_SPADE.OUTPUT_v", version1, "_",
			date1)
		table1 <- read.csv(paste0(pth1, "/", SPADE.FOLDERS[4], "/", csvName1), 
			skip = 1, header = 1, sep = ";") 
	}
	pth2 <- paste0(pthEclipse,"/",pthTest,"/00_SPADE.OUTPUT_v",version2,"_",date2)
 #	print(paste0(pth2,"/", SPADE.FOLDERS[4], "/",csvName2))
	table2 <- read.csv(paste0(pth2, "/", SPADE.FOLDERS[4], "/", csvName2), 
		skip = 1, header = 1, sep=";")
	nmsTable <- names(table1)
	names(table1) <- paste0("v1_",nmsTable)
	names(table2) <- paste0("v2_",names(table2))
	# print(names(table1));print(names(table2))
	oldWidth <- options()$width
	on.exit(options(width=oldWidth))
	options(width=200)
	print(cbind(table1[,1],round(table1[,-1],digits=digits),
			round(table2[,-1],digits=digits)))
	diff <- cbind(table1[,1],round(table1[,-1]-table2[,-1],digits))
	names(diff) <- c("",paste0("diff_",nmsTable[-1]))
	print(diff)
	return(invisible())
}