#' Produces for f.spade and f.spade.bootstraps the output.name 
#' 
#' @param fun.name string with one of the fun names "spade", "spade3", "spade4
#' @param dt.name string, name of the data
#' @param y.var.name name of the compound or (micro)nutrient
#' @param min.age integer with minimum age
#' @param max.age integer with maximum age
#' @param sex.label string for sex.labelel
#' @param output.name string with the user defied output name
#' @param bootstrap.ok boolean, default F, indicating if the function is used
#'        in a bootstrap function
#'
#' @return returns a string which is the first part of the output name
#' @examples 
#' f.set.output.name(fun.name = "spade", dt.name = "VCP", y.var.name = "vit_d",
#' output.name = NULL, bootstrap.ok = FALSE)  # "spade_VCP_vit_d_"
#' 
#' f.set.output.name(fun.name = "spade", dt.name = "VCP", y.var.name = "vit_d",
#' output.name = NULL, bootstrap.ok = TRUE)  # "boot_spade_VCP_vit_d_"
#'
#' f.set.output.name(fun.name = "spade", dt.name = "VCP", y.var.name = "vit_d",
#' output.name = "TEST", bootstrap.ok = FALSE)  # "spade_TEST_"
#'  
#' f.put.name(fun.name = "spade", dt.name = "VCP", y.var.name = "vit_d",
#' output.name = "TESTvit_d", bootstrap.ok = TRUE)  # "boot_spade_TESTvit_d_"
#' @export
f.set.output.name <- function (fun.name, dt.name, y.var.name, min.age, max.age,
	sex.label, output.name = NULL, bootstrap.ok = FALSE){
	# If output.name is given, check the name on dots
	if (!is.null(output.name)) {
		if (length(grep("[\\.]", output.name)) > 0) 
			stop("output.name may not contain a dot (.), but is ", output.name)
	}	
	if (fun.name == "spade.neverconsumers" || fun.name == "f.spade.neverconsumers")
		fun.name <- "spadeNEVER"
	else if (fun.name == "spade.multiple" || fun.name == "f.spade.multiple")
		fun.name <- "spadeMULT"
	else if (fun.name == "spade.supplement" || fun.name == "f.spade.supplement")
		fun.name <- "spadeSUPP"
	else if (fun.name == "spade.maxfort" || fun.name == "f.spade.maxfort")
		fun.name <- "spadeMAXFORT"
	
	if (sex.label == "women")
		sex.label <- "female"
	else if (sex.label == "men")
		sex.label <- "male"
	if (sex.label == "female"){
		sex.label.txt <- "women"
	} else if (sex.label == "male") {
		sex.label.txt <- "men"
	} else if (sex.label == "both") {
		sex.label.txt <- "both"
	} else {
		stop("sex.label is not correct, options:\n",
			"\"male\"/\"men\",\"female\"/\"women\" or \"both\"")
	}
	if (is.null(output.name)){
		output.name <- paste0(fun.name, "_", dt.name, "_", y.var.name, "_",
			substring(sex.label, 1, 1), "_", min.age, "_", max.age)
	} else if (substring(output.name, 1, 4) != "boot" &
		substring(output.name, 1, 5) != "spade")
		output.name <- paste0(fun.name, "_", output.name)
		
		if (substring(output.name, nchar(output.name)) == "_")
		output.name <- substring(output.name, 1, nchar(output.name) - 1)

	# Check if output.name starts with name in FUN or boot_FUN

	if (!bootstrap.ok){
		if (substring(output.name,1,5) != "spade" & 
			substring(output.name,1,4) != "boot")
			output.name <- paste0(fun.name, "_", output.name)
	} else if (substring(output.name,1,4) != "boot"){
		if (substring(output.name,1,5) == "spade")
			output.name <- paste0("boot_", output.name)
		else
			output.name <- paste0("boot_", fun.name, "_", output.name)
	}

	if (substring(output.name, nchar(output.name),nchar(output.name)) == "_")
		output.name <- substring(output.name, 1, nchar(output.name) - 1)
	
	if (length(grep("[\\.]", output.name)) > 0) 
		stop("output.name may not contain a dot (.), but would be ", output.name)
	
	return (output.name)
}