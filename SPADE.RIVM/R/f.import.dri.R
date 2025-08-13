f.import.dri <-
function (drive = "N:", path = "/Rdata/vcp/") 
{
    nm1 <- paste0(drive, path, "dri_AI_men.csv")
    nm2 <- paste0(drive, path, "dri_AI_women.csv")
    nm3 <- paste0(drive, path, "dri_EAR_men.csv")
    nm4 <- paste0(drive, path, "dri_EAR_women.csv")
    nm5 <- paste0(drive, path, "dri_UL_men.csv")
    nm6 <- paste0(drive, path, "dri_UL_women.csv")
    nm7 <- paste0(drive, path, "midyear20092010pop.csv")
    population <- read.csv(nm7, header = TRUE, sep = ",", na.strings = ".")
    names(population)[2:3] <- c("pop.male", "pop.female")
    assign("population", population, pos = 1)
    dri.AI.male <- read.csv(nm1, header = TRUE, sep = ";", skip = 1, 
        dec = ".", na.strings = ".")
    dri.AI.female <- read.csv(nm2, header = TRUE, sep = ";", skip = 1, 
        dec = ".", na.strings = ".")
    dri.EAR.male <- read.csv(nm3, header = TRUE, sep = ";", skip = 1, 
        dec = ".", na.strings = ".")
    dri.EAR.female <- read.csv(nm4, header = TRUE, sep = ";", skip = 1, 
        dec = ".", na.strings = ".")
    dri.UL.male <- read.csv(nm5, header = TRUE, sep = ";", skip = 1, 
        dec = ".", na.strings = ".")
    dri.UL.female <- read.csv(nm6, header = TRUE, sep = ";", skip = 1, 
        dec = ".", na.strings = ".")
    names(dri.AIEAR.male) <- c("age", tolower(names(dri.AIEAR.male)[-1]))
    names(dri.AIEAR.female) <- c("age", tolower(names(dri.AIEAR.female)[-1]))
    names(dri.UL.male) <- c("age", tolower(names(dri.UL.male)[-1]))
    names(dri.UL.female) <- c("age", tolower(names(dri.UL.female)[-1]))
    assign("dri.AI.male", dri.AI.male, pos = 1)
    assign("dri.AI.female", dri.AI.female, pos = 1)
    assign("dri.EAR.male", dri.EAR.male, pos = 1)
    assign("dri.EAR.female", dri.EAR.female, pos = 1)
    assign("dri.UL.male", dri.UL.male, pos = 1)
    assign("dri.UL.female", dri.UL.female, pos = 1)
    return(ls(pos = 1))
}
