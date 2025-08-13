f.split <-
function (dt.join, intake.column.name) 
{
    lst <- seq(1, by = 2, length = nrow(dt.join)/2)
    lst2 <- names(dt.join) != intake.column.name
    dt.basic <- dt.join[lst, lst2]
    if (sum(names(dt.join) == "total.weights") > 0) {
        lst2 <- lst2[lst != "total.weights"]
        dt.intake <- data.frame(tot.w1 = dt.join[lst, "total.weights"], 
            tot.w2 = dt.join[lst + 1, "total.weights"], intake1 = dt.join[lst, 
                intake.column.name], intake2 = dt.join[lst + 
                1, intake.column.name])
    }
    else dt.intake <- data.frame(intake1 = dt.join[lst, intake.column.name], 
        intake2 = dt.join[lst + 1, intake.column.name])
    assign("dt.intake", dt.intake, , pos = 1)
    assign("dt.basic", dt.basic, pos = 1)
    return(invisible())
}
