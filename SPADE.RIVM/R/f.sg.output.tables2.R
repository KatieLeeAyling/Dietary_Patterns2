f.sg.output.tables2 <-
	function (RDS.file.name, fun.name, dt.name, y.var.name, groups.frml,
		prb = c(5, 10, 25, 50, 75, 90, 95)/100, age.classes = NULL, EAR.men = NULL,
		EAR.women = NULL, AI.men = NULL, AI.women = NULL, UL.men = NULL,
		UL.women = NULL, n.prb = NULL, n.EAR = NULL, n.AI = NULL,
		n.UL = NULL, output.name = NULL, dgts = 3, dgts.distr = 0,
		dgts.dri = 1, boot.alpha = 0.05, spade.input.path = spade.output.path,
		spade.output.path = SPADE.OUTPUT.PATH)
{
	#
	# Internal function definition
	#
	add_rownames <- function(res, rownames, n.prb, dgts.distr = dgts.distr,
		dgts.dri = dgts.dri) {
		res[, 1:n.prb] <- round(res[, 1:n.prb], digits = dgts.distr)
		if (ncol(res) > n.prb)
			res[, (n.prb + 1):ncol(res)] <- round(res[, (n.prb +
							1):ncol(res)], dgts.dri)
		return(cbind(data.frame(class = rownames), res))
	}
	#---------------------------------------------------------------------------
	n.amp <- regexpr("&", RDS.file.name)[1]
	if (n.amp == -1)
		only.sex <- TRUE
	else only.sex <- FALSE
	cat("\n\nf.sg.output.tables2")
	if (regexpr(".Rds", RDS.file.name) > 0) {
		flnm <- paste0(spade.input.path, "/", SPADE.FOLDERS[4], "/",
			RDS.file.name)
		if (only.sex) {
			cat("\nf.sg.output.tables2: start reading\n", flnm)
			tmp.sex <- readRDS(paste0(spade.input.path, "/", SPADE.FOLDERS[4], "/",
					RDS.file.name))
		}
		else {
			cat("\nf.sg.output.tables2: start reading\n", flnm)
			tmp.all <- readRDS(paste0(spade.input.path, "/", SPADE.FOLDERS[4], "/",
					RDS.file.name))
			flnm <- paste0(spade.input.path, "/", SPADE.FOLDERS[4], "/",
				paste0(substring(RDS.file.name, 1, n.amp - 1),
					".Rds"))
			cat("\nf.sg.output.tables2: start reading\n", flnm)
			tmp.sex <- readRDS(flnm)
		}
		cat("\nf i n i s h e d\n")
	} else {
		if (only.sex) {
			tmp.sex <- get(RDS.file.name, pos = 1)
		}
		else {
			tmp.sex <- get(paste0(substring(RDS.file.name, 1,
						n.amp - 1), "_LIST"), pos = 1)
			tmp.all <- get(RDS.file.name, pos = 1)
		}
	}
	if (is.null(output.name))
		output.name <- paste0("boot_", fun.name, "_", dt.name,
			"_", y.var.name, "_")
	if (names(tmp.sex)[1] == "orig")
		n.boot <- length(tmp.sex) - 1
	else if (names(tmp.sex)[1] == "men")
		n.boot <- 0
	if (n.boot == 0) {
		if (is.null(output.name))
			output.name <- paste0(fun.name, "_", dt.name, "_",
				y.var.name, "_")
		cat("\nThis file does not contain bootstrap pseudo samples\n")
		bootstrap.ok <- FALSE
	}
	else {
		if (n.boot < 100)
			warning("This file contains only ", n.boot, " bootstrap pseudo samples.\n",
				"  For real confidence intervals at least 200 samples are needed",
				" (n.boot = 200)")
		if (is.null(output.name))
			output.name <- paste0("boot_", fun.name, "_", dt.name,
				"_", y.var.name, "_")
		bootstrap.ok <- TRUE
	}
	if (is.list(age.classes))
		nms.agecl <- names(age.classes)
	else stop("age.classes should be a named list")
	if (is.character(groups.frml))
		group.names <- groups.frml
	else {
		group.names <- all.vars(groups.frml)
	}
	if (length(grep("sex", group.names)) == 0)
		stop("No \"sex\" in groups.frml")
	else if (grep("sex", group.names) > 1)
		group.names <- c("sex", group.names[-grep("sex", group.names)])
	n.groups <- length(group.names)
	if (bootstrap.ok) {
		if (n.boot == 0)
			data_age <- tmp.sex[["men"]][, "age"]
		else data_age <- tmp.sex[[1]][[1]][, "age"]
	}
	if (is.null(n.prb))
		n.prb <- 1 + length(prb)
	if (is.null(EAR.men))
		n.EAR <- 0
	else 
		n.EAR <- length(EAR.men)
	f.dri.check.list(EAR.men, EAR.women, dri.type = "EAR", data.age = data_age, 
		y.var.name = y.var.name)
	if (is.null(AI.men))
		n.AI <- 0
	else 
		n.AI <- length(AI.men)
	f.dri.check.list(AI.men, AI.women, dri.type = "AI", data.age = data_age, 
		y.var.name = y.var.name)
	if (is.null(UL.men))
		n.UL <- 0
	else 
		n.UL <- length(UL.men)
	f.dri.check.list(UL.men, UL.women, dri.type = "UL", data.age = data_age, 
		y.var.name = y.var.name)
	for (ii in 1:length(nms.agecl)) {
		cat("\n ===  Start calculation tables for ", nms.agecl[ii],
			" ===\n")
		table.tmp <- f.sg.construct.table.template(age.classes[[ii]],
			prb, EAR.men, EAR.women, AI.men, AI.women, UL.men,
			UL.women, n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI,
			n.UL = n.UL)
		if (n.groups == 2)
			flnm_out <- paste0(output.name, paste(group.names, collapse = "&"),
				"_", nms.agecl[ii])
		else flnm_out <- paste0(output.name, nms.agecl[ii])
		e.flnm <- paste0(spade.output.path, "/", SPADE.FOLDERS[3], "/",
			flnm_out, ".xlsx")
		# _AI.csv output file name
		fln.compl <- paste0(spade.output.path, "/", SPADE.FOLDERS[2], "/",
			flnm_out, "__AI.csv")
		if (file.exists(fln.compl))
			file.remove(fln.compl)
		
		info.df <- cbind(data.frame(
				SPADE.RIVM = gsub("\\.", "_", packageVersion("SPADE.RIVM")),
				SPADE.function = paste0("f.", fun.name), 
				data = dt.name, compound = y.var.name,
				groups = paste(group.names, collapse = " , "),
				#			nr.levels = n.lvls, all.levels = paste(nms.lvls,	collapse = " , "), 
				name.age.class = paste(nms.agecl[ii],	collapse = " , "), 
				age.classes = paste(paste0("(",
						age.classes[[ii]][1:(length(age.classes[[ii]]) -
									1)]), paste0(age.classes[[ii]][-1], "]"), collapse = " , "), 
				names.EAR.men = paste(names(EAR.men),	collapse = " , "), 
				names.EAR.women = paste(names(EAR.women),	collapse = " , "), 
				names.AI.men = paste(names(AI.men),	collapse = " , "), 
				names.AI.women = paste(names(AI.women),	collapse = " , "), 
				names.UL.men = paste(names(UL.men),	collapse = " , "), 
				names.UL.women = paste(names(UL.women),	collapse = " , "), 
				Prod.Date = date()))
		
		wb.HI <- createWorkbook()
		addWorksheet(wb.HI,   sheet = "Info")
		writeDataTable(wb.HI, sheet = "Info", t(info.df))
		
		if (n.boot > 0) {
			wb.LB <- createWorkbook()
			addWorksheet(wb.LB,   sheet = "Info")
			writeDataTable(wb.LB, sheet = "INFO", t(info.df))
			wb.UB <- createWorkbook()
			addWorksheet(wb.UB,   sheet = "Info")
			writeDataTable(wb.UB, sheet = "INFO", t(info.df))
		}
		
		for (nm in group.names) {
			cat("Starting for", nm, "\n")
			if (nm == "sex")
				nm.levels <- ""
			else {
				nm.levels <- levels(factor(get(dt.name, pos = 1)[,
							nm]))
				missings.in.factor <- length(grep("999", nm.levels))
				if (missings.in.factor & nm != "sex")
					nm.levels <- nm.levels[-grep("999", nm.levels)]
				nm.levels <- paste0(nm, "=", nm.levels)
			}
			for (lvl in nm.levels) {
				if (only.sex || nm == "sex") {
					lvl.m <- "Men"
					lvl.f <- "Women"
				}
				else {
					lvl.m <- paste0("Men_&_", lvl)
					lvl.f <- paste0("Women_&_", lvl)
				}
				if (n.boot == 0) {
					addWorksheet(wb.HI, sheet = paste("Total",	lvl))
					addWorksheet(wb.HI, sheet = paste("Men", lvl))
					addWorksheet(wb.HI, sheet = paste("Women", lvl))
					writeDataTable (wb.HI, sheet = paste("Total",	lvl), 
						f.sg.table.both(HIps = {
								if (only.sex || nm == "sex")
									do.call(rbind, tmp.sex)
								else do.call(rbind, list(tmp.all[[paste0("men&",
													lvl)]], tmp.all[[paste0("women&", lvl)]]))
							}, age.classes = age.classes[[ii]], prb = prb,
							EAR.men = SP.EAR.men, EAR.women = SP.EAR.women,
							AI.men = SP.AI.men, AI.women = SP.AI.women,
							UL.men = SP.UL.men, UL.women = SP.UL.women,
							n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI,
							n.UL = n.UL, res = table.tmp, spade.output.path = spade.output.path,
							output.name = flnm_out, level.name = paste("Total",	lvl)))
					writeDataTable (wb.HI, sheet = paste("Men", lvl), 
						f.sg.table.one(HIps = {
								if (only.sex || nm == "sex")
									tmp.sex[["men"]]
								else do.call(rbind, list(tmp.all[[paste0("men&",
													lvl)]]))
							}, age.classes = age.classes[[ii]], prb = prb,
							EAR = SP.EAR.men, AI = SP.AI.men, UL = SP.UL.men,
							n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI,
							n.UL = n.UL, res = table.tmp, spade.output.path = spade.output.path,
							output.name = flnm_out, level.name = lvl.m))
					writeDataTable (wb.HI, sheet = paste("Women", lvl), 
						f.sg.table.one(HIps = {
								if (only.sex || nm == "sex")
									tmp.sex[["women"]]
								else do.call(rbind, list(tmp.all[[paste0("women&",
													lvl)]]))
							}, age.classes = age.classes[[ii]], prb = prb,
							EAR = SP.EAR.women, AI = SP.AI.women, UL = SP.UL.women,
							n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI,
							n.UL = n.UL, res = table.tmp, spade.output.path = spade.output.path,
							output.name = flnm_out, level.name = lvl.f))
				}	else {
					for (kk in 1:3) {
						switch(kk, {
								sheet.name <- paste("Total", lvl)
								addWorksheet(wb.HI, sheet = sheet.name)
								addWorksheet(wb.LB, sheet = sheet.name)
								addWorksheet(wb.UB, sheet = sheet.name)
								if (only.sex || nm == "sex") {
									HIps <- lapply(tmp.sex, function(X) rbind(X[["men"]],
												X[["women"]]))
								} else {
									HIps <- lapply(tmp.all, function(X) rbind(X[[paste0("men&",
														lvl)]], X[[paste0("women&", lvl)]]))
								}
								tables.list <- lapply(HIps, f.sg.table.both,
									age.classes = age.classes[[ii]], prb = prb,
									EAR.men = SP.EAR.men, EAR.women = SP.EAR.women,
									AI.men = SP.AI.men, AI.women = SP.AI.women,
									UL.men = SP.UL.men, UL.women = SP.UL.women,
									n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI,
									n.UL = n.UL, res = table.tmp, spade.output.path = spade.output.path,
									output.name = flnm_out, level.name = sheet.name, bootstrap.ok = TRUE)
								table.sd <- apply(X = array(unlist(tables.list[-1]),
										dim = c(dim(table.tmp), n.boot)), MARGIN = c(1,
										2), FUN = sd)
								cat("\n", sheet.name, "\n")
							}, {
								sheet.name <-
								addWorksheet(wb.HI, sheet = sheet.name)
								addWorksheet(wb.LB, sheet = sheet.name)
								addWorksheet(wb.UB, sheet = sheet.name)
								if (only.sex || nm == "sex") {
									HIps <- lapply(tmp.sex, function(X) X[["men"]])
								} else {
									HIps <- lapply(tmp.all, function(X) X[[paste0("men&",
													lvl)]])
								}
								tables.list <- lapply(HIps, f.sg.table.one,
									age.classes = age.classes[[ii]], prb = prb,
									EAR = SP.EAR.men, AI = SP.AI.men, UL = SP.UL.men,
									n.prb = n.prb, n.EAR = n.EAR, n.AI = n.AI,
									n.UL = n.UL, res = table.tmp, spade.output.path = spade.output.path,
									output.name = flnm_out, level.name = paste("Men",
										lvl), bootstrap.ok = TRUE)
								table.sd <- apply(X = array(unlist(tables.list[-1]),
										dim = c(dim(table.tmp), n.boot)), MARGIN = c(1,
										2), FUN = sd)
								cat("\n", paste("Men", lvl), "\n")
								sheet.name <- paste("Men", lvl)
							}, {
								sheet.name <- paste("Women", lvl) 
								addWorksheet(wb.HI, sheet = sheet.name)
								addWorksheet(wb.LB, sheet = sheet.name)
								addWorksheet(wb.UB, sheet = sheet.name)
								if (only.sex || nm == "sex") {
									HIps <- lapply(tmp.sex, function(X) X[["women"]])
								} else {
									HIps <- lapply(tmp.all, function(X) X[[paste0("women&",
													lvl)]])
								}
								tables.list <- lapply(HIps, f.sg.table.one,
									age.classes = age.classes[[ii]], prb = prb,
									EAR = SP.EAR.women, AI = SP.AI.women,
									UL = SP.UL.women, n.prb = n.prb, n.EAR = n.EAR,
									n.AI = n.AI, n.UL = n.UL, res = table.tmp,
									spade.output.path = spade.output.path,
									output.name = flnm_out, level.name = sheet.name, bootstrap.ok = TRUE)
								table.sd <- apply(X = array(unlist(tables.list[-1]),
										dim = c(dim(table.tmp), n.boot)), MARGIN = c(1,
										2), FUN = sd)
								cat("\n", sheet.name, "\n")
							})
						rowNames <- c(paste0("(", min(age.classes[[ii]]),
								",", max(age.classes[[ii]]), "]"), levels(cut(1:100,
									age.classes[[ii]], include = FALSE)))
						writeDataTable(wb.HI, sheet = sheet.name, 
							add_rownames(tables.list[["orig"]],
								rownames = rowNames, n.prb = n.prb, dgts.distr = dgts.distr,
								dgts.dri = dgts.dri), rowNames = FALSE)
						writeDataTable(wb.LB, sheet = sheet.name, 
							add_rownames(tables.list[["orig"]] +
									qnorm(boot.alpha/2) * table.sd, rownames = rowNames,
								n.prb = n.prb, dgts.distr = dgts.distr,
								dgts.dri = dgts.dri), rowNames = FALSE)
						writeDataTable(wb.UB, sheet = sheet.name, 
							add_rownames(tables.list[["orig"]] +
									qnorm(1 - boot.alpha/2) * table.sd, rownames = rowNames,
								n.prb = n.prb, dgts.distr = dgts.distr,
								dgts.dri = dgts.dri), rowNames = FALSE)
					}
				}
			}
		}
		saveWorkbook(wb.HI, e.flnm,    overwrite = TRUE)
		if (n.boot > 0){
			saveWorkbook(wb.LB, file = paste0(spade.output.path, "/", 
					SPADE.FOLDERS[3], "/",	flnm_out, "_LB.xlsx"), overwrite = TRUE)
			saveWorkbook(wb.UB, file = paste0(spade.output.path, "/", 
					SPADE.FOLDERS[3], "/",	flnm_out, "_UB.xlsx"), overwrite = TRUE)
		}
	}
	return(invisible())
}
