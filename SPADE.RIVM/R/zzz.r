.onAttach <- function (lib = libPaths()[1], pkg = "SPADE.RIVM")
{
	if (!exists(".Random.seed", where = 1, inher = FALSE))
		runif (1) # to generate .Random seed
	
	pkgData <- as.character(packageDate("SPADE.RIVM"))
 version <- as.character(packageVersion("SPADE.RIVM"))
	cat("\n   >>>>>>>>>>>>>>>>>>><<<<<<<<<<<<<>>>>>>>>>>>>>>>><<<<<<<<<<<<<<<<<<")
	cat("\n   >>>                            ||                              <<<")
	cat("\n   >>>   S P A D E                ||                Developed by  <<<")
	cat("\n   >>>                            ||                              <<<")
	cat("\n   >>>   Statistical Program  to  ||                     R I V M  <<<")
	cat("\n   >>>   Assess Dietary Exposure  ||       Nat. Inst. for Public  <<<")
	cat("\n   >>>                            ||  Health and the Environment  <<<")
	cat(paste0("\n   >>>         spade.rivm_", version, "  || ",
   "                             <<<"))
	cat("\n   >>>               ", pkgData,	" ||              Arnold Dekkers  <<<")
	cat("\n   >>>                            || Janneke Verkaik-Kloosterman  <<<")
	cat("\n   >>>   R-4.4.2      (i386/x64)  ||                  Marga Ocke  <<<")
	cat("\n   >>>>>>>>>>>>>>>>>>><<<<<<<<<<<<<>>>>>>>>>>>>>>>><<<<<<<<<<<<<<<<<<")
	cat("\n")
##	cat("\nPlease, neglect next warnings.\n")
	return(invisible())
}

# In case there is no previous SPADE.RIVM in .libPaths()[1]
# do the build 2 times: following the next 3 steps
# Step 1 first build  with if (F) so without dynamic loading
# Step 2 install SPADE.RIVM
# Step 3 second build, but now with if (T), so with dynamic loading
#if (F){ # In case there is no previous SPADE.RIVM in .libPaths()[1]
#	.onLoad <-
#		function (lib=paste(.libPaths(),"SPADE.RIVM",sep="\\"),
#			pkg="SPADE.RIVM")
#	{
##	cat("\n\n.onLoad: .libPaths =\n")
##	print(.libPaths())
#		library.dynam("SPADE.RIVM","SPADE.RIVM",.libPaths())
#	}
#}