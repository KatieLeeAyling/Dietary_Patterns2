f.spade.subgroups.RDS.tables <-
	function (RDS.file.name = NULL, fun.name, dt.name, y.var.name,
		groups.frml, prb, age.classes, EAR.men = NULL, EAR.women = NULL,
		AI.men = NULL, AI.women = NULL, UL.men = NULL, UL.women = NULL,
		n.prb = NULL, n.EAR = NULL, n.AI = NULL, n.UL = NULL, output.name = NULL,
		dgts = 3, dgts.distr = 0, dgts.dri = 1, boot.alpha = 0.05,
		spade.RDS.path = "R:/Projecten2/VCPTEMP/V050411 VCP Basis/",
		spade.output.path = SPADE.OUTPUT.PATH, verbose = FALSE)
{
	#memory.limit(1E60)
	if (substring(fun.name, 1, 2) == "f.")
		fun.name <- substring(fun.name, 3)
	if (is.null(RDS.file.name))
		file.name <- choose.files(paste0(spade.RDS.path, "boot*.RDS"),
			multi = FALSE)
	else
		file.name <- paste0(spade.RDS.path,RDS.file.name)
	file.name <- strsplit(gsub("\\\\", "/", file.name), "/")
	n.file.name <- length(file.name[[1]])
	spade.RDS.path <- paste0(paste(file.name[[1]][1:(n.file.name -
						2)], collapse = "/"), "/")
	file.name <- file.name[[1]][n.file.name]
	if (Sys.info()[1] == "Windows")
		spade.output.path <- "N:/TempSPADE"
	else if (Sys.info()[1] == "Linux")
		spade.output.path <- spade.output.path
	spade.output.path <- f.set.paths(spade.output.path)
	group.names <- strsplit(as.character(groups.frml)[2], "\\+")[[1]]
	group.names <- gsub("[[:blank:]]", "", group.names)
	if (length(group.names) == 2)
		group.names <- paste(group.names, collapse = "&")
	else group.names <- "sex_only_"
	output.name <- paste(c("boot", fun.name, dt.name,
			y.var.name, group.names), collapse = "_")
	spade.file.name <- paste0(output.name, ".Rds")
	if (file.name != spade.file.name) {
		cat("Name selected file              = ", file.name,
			"\n")
		cat("File name by your function call = ", spade.file.name,
			"\n")
		stop("name selected file does not correspond with your call")
	}
	else if (verbose)
		cat("Names are corresponding\n\n")
#	
		f.sg.output.tables2(file.name, fun.name = fun.name, dt.name = dt.name,
		y.var.name = y.var.name, groups.frml = groups.frml, 
		prb = prb, age.classes = age.classes, 
		EAR.men = EAR.men, EAR.women = EAR.women, AI.men = AI.men, 
		AI.women = AI.women, UL.men = UL.men, UL.women = UL.women,
		n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI, n.UL = n.UL, 
		output.name = output.name, dgts = dgts, dgts.distr = dgts.distr,
		dgts.dri = dgts.dri, boot.alpha = boot.alpha,  
		spade.input.path = spade.RDS.path, spade.output.path = spade.output.path)
	return(invisible())
}
