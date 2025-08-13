#' This function 
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.sg.construct.table.template <- function (age.classes, prb, EAR.men, 
	EAR.women, AI.men, AI.women,	UL.men, UL.women, n.prb, n.EAR, n.AI, n.UL)
{
	add.p <- c("",".p")
	table.tmplt <- data.frame( matrix(0, nrow = length(age.classes), 
			ncol = n.prb + 2 * (n.EAR + n.AI + n.UL)) )
	names (table.tmplt)[1:n.prb] <- c("AM", paste0("P", 100 * prb))
	if (n.EAR > 0) {
		if (!is.null(names(EAR.men)))
			nms.EAR <- names(EAR.men)
		else 
			nms.EAR <- paste0("t", 1:n.EAR)
		names (table.tmplt)[n.prb+(1:(2*n.EAR))] <- 
			paste0(rep(paste0(nms.EAR, ".EAR"), each=2),add.p)
	}
	if (n.AI > 0){
		if (!is.null(names(AI.men)))
			nms.AI <- names(AI.men)
		else 
			nms.AI <- paste0("t", 1:n.AI)
		names (table.tmplt)[(n.prb+2*n.EAR)+(1:(2*n.AI))] <- 
			paste0(rep(paste0(nms.AI, ".AI"), each=2),add.p)
	}
	if (n.UL > 0){
		if (!is.null(names(UL.men)))
			nms.UL <- names(UL.men)
		else 
			nms.UL <- paste0("t", 1:n.UL)
		names (table.tmplt)[(n.prb+2*(n.EAR+n.AI))+(1:(2*n.UL))] <- 
			paste0(rep(paste0(nms.UL, ".UL"), each=2),add.p)
		
	}
	return(table.tmplt)
}