f.join2 <-
function (data, nw.intake.name, old.intake.nms, other.col.names = "id")
{
    dt.new <- rbind(data[, other.col.names], data[, other.col.names])
    dt.new$tmp <- c(data[, old.intake.nms[1]], data[, old.intake.nms[2]])
    dt.new <- dt.new[order(dt.new$id), ]
    dimnames(dt.new) = list(1:nrow(dt.new), c(other.col.names, 
        nw.intake.name))
    return(dt.new)
}
