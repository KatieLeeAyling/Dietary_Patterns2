#' Produces for f.spade.subgroups(.bootstrap) the first part of the output name 
#' 
#' @param fun.name string with one of the fun names "spade", "spade3", "spade4
#' @param dt.name string, name of the data
#' @param y.var.name name of the compound or (micro)nutrient
#' @param output.name string with the user defied output name
#' @param group.names vector with the names of the groups in the model
#' @param bootstrap.ok boolean, default F, indicating if the function is used
#'        in a bootstrap function
#' 
#' This function makes the first part of the output.name based on the model
#' parameters in case the user doesn't use output.name.
#' The first mart means : (boot_)(funname)SUB(data.name)((y.var.name)(xyz)
#' where xyz  = sex_only in case groups.frml ~ sex
#'       xya  = sex      in case there is also a second group variable
#' This output name will b extended with the 'name' of each subgroup
#' during the calculations or extended with the name of the age classe
#' for which the output Excel file is made
#' 
#' @return returns a string which is the first part of the output name
#' @examples 
#' f.sg.set.output.name(fun.name = "spade", dt.name = "VCP", y.var.name = "vit_d",
#' output.name = NULL, bootstrap.ok = FALSE)  # "spade_VCP_vit_d_"
#' 
#' f.sg.set.output.name(fun.name = "spade", dt.name = "VCP", y.var.name = "vit_d",
#' output.name = NULL, bootstrap.ok = TRUE)  # "boot_spade_VCP_vit_d_"
#'
#' f.sg.set.output.name(fun.name = "spade", dt.name = "VCP", y.var.name = "vit_d",
#' output.name = "TEST", bootstrap.ok = FALSE)  # "spade_TEST_"
#'  
#' f.sg.set.output.name(fun.name = "spade", dt.name = "VCP", 
#' y.var.name = "vit_d", output.name = "TESTvit_d", 
#' group.names = c("sex", "edu_level"), bootstrap.ok = TRUE)  
#' "boot_spade_TESTvit_d_"
#' @export
f.sg.set.output.name <- function (fun.name, dt.name, y.var.name, output.name, 
	group.names, bootstrap.ok){
	
	if (length(group.names) > 2)
		stop("Byond sex only one other grouping variable is allowed.")
	
	user.output.name <- output.name
	
	if (is.null(user.output.name)){
		output.name <- paste0(fun.name, "SUB_", dt.name, "_", y.var.name, "_")
	} else if (substring(output.name, nchar(output.name)) != "_")
		output.name <- paste0(output.name, "_")
	
	# Check if output.name starts with name in FUN
	if (!bootstrap.ok){
		if (substring(output.name,1,5) != "spade")
			output.name <- paste0(fun.name, "SUB_", output.name)
	} else if (substring(output.name, 1, 10) != "boot_spade"){
		if (substring(output.name, 1, 8) == "spadeSUB" || 
			substring(output.name, 1, 9) 	== "spade3SUB" || 
			substring(output.name, 1, 9) 	== "spade4SUB")
			output.name <- paste0("boot_", output.name)
		else
			output.name <- paste0("boot_", fun.name, "SUB_", output.name)
	}
	
	if (is.null(user.output.name)) {
		nchar_o.n <- nchar(output.name)
		if (length(group.names) == 1 && 
			substring(output.name, nchar_o.n-8, nchar_o.n)	!=  "sex_only_")
			output.name <- paste0(output.name, "sex_only_")
		# The last part is added by f.spade.subgroups itself 
	}
	
	if (substring(output.name, nchar(output.name),nchar(output.name)) != "_")
		output.name <- paste0(output.name, "_")
	
	return (output.name)
}