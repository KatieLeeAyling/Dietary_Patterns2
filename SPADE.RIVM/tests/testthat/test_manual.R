
vnum.new <- "4.0.018" 
vdat.new <- "20170720"
vnum.old <- "3.1"
vdat.old <- "20150916"

pth.basic <- 	"R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE test/"

# Note since version 3.2.09 the csv-files are in 00_SPADE.OUTPUTxyz/2_Tables
nm.new <- paste0 (pth.basic,"00_SPADE.OUTPUT_v",vnum.new,"_",vdat.new,
	"/2_Tables/man_",vnum.new)
nm.old <- paste0 (pth.basic,"01_CSV.OUTPUT_v",vnum.old,"_",vdat.old,"/man_")
print(nm.new)
TOL = .55
TOL2 = 0.5
context(paste("SPADE.RIVM test version",vnum.new,"with version",vnum.old))
context(" SPADE 1-part model (including bootstrap)")
# CHange in output tables 4.0.13 w.r.t 3.1
test_that("SPADE: 1-part corresponds",
	{
		expect_equal( #1
			read.csv(paste0(nm.new,"_p057_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p057_HI.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
		expect_equal( #2 
			read.csv(paste0(nm.new,"_p070_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p070_HI.csv"),head=T,skip=1,sep=";"),	
			tolerance=TOL)
		expect_equal( #3
			read.csv(paste0(nm.new,"_p073_HI.csv"),head=T,skip=1,sep=";"),
			read.table(paste0(nm.old,vnum.old,"_p073_HI.csv"),head=T,skip=0,
				sep=";",na.strings="."),	tolerance=TOL)
		expect_equal( #4 remove from old version AI and AI.p
			read.csv(paste0(nm.new,"_p074_HI.csv"),head=T,skip=1,sep=";"),
			read.table(paste0(nm.old,vnum.old,"_p074_HI.csv"),	head=T,skip=1,
				sep=";",na.strings=".")[,-c(12,13)],	tolerance=TOL)
		# Bootstrap
		expect_equal( #5
			read.csv(paste0(nm.new,"_p158.boot_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p158.boot_HI.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
		expect_equal( #6
			read.csv(paste0(nm.new,"_p158.boot_LB.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p158.boot_LB.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
		expect_equal( #7
			read.csv(paste0(nm.new,"_p158.boot_UB.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p158.boot_UB.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
	}
)

context(" SPADE 2-part model (except non-consumers and ")
test_that("SPADE: 2-part corresponds",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p078_amnt.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p078_amnt.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p078_freq.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p078_freq.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p078_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p078_HI.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
#		expect_equal(
#			read.csv(paste0(nm.new,"_p092_HI.csv"),head=T,skip=1,sep=";"),
#			read.csv(paste0(nm.old,vnum.old,"_p092_HI.csv"),head=T,skip=1,sep=";"),
#			tolerance=TOL)
		expect_equal( 
			read.csv(paste0(nm.new,"_p175b_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p175b_HI.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL2)
	}
)

context(" SPADE supplements model")
test_that("SPADE:supplements corresponds",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p098_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p098_HI.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p101_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p101_HI.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
	}
)

context(" SPADE 3-part model")
test_that("SPADE: 3-part corresponds",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p121.part1_amnt.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p121.part1_amnt.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p121.part1_freq.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p121.part1_freq.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p121.part2_amnt.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p121.part2_amnt.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p121.part2_freq.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p121.part2_freq.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL)
	}
)

context(" SPADE 4-part model")
test_that("SPADE: 4-part corresponds",
	{		
		expect_equal(
			read.csv(paste0(nm.new,"_p145_HI.csv"),head=T,skip=1,sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p145.table_HI.csv"),head=T,skip=1,sep=";"),
			tolerance=TOL)
	}
)

context(" SPADE Excercises 1-part")
test_that("SPADE: Excercises",
	{		
		expect_lt( #8   ##### ATTENTION  expect_lt tests agains only ONE value #####
			max(
				read.csv(paste0(nm.new,"_p173_HI.csv"),header=T,skip=1,
						sep=";")[,-1]-
					read.csv(paste0(nm.old,vnum.old,"_p173_HI.csv"),header=T,skip=1,
						sep=";")[,-1],na.rm=T),0)		
		expect_lt( #9   ##### ATTENTION  expect_lt tests agains only ONE value ##### 
			max(
				read.csv(paste0(nm.new,"_p173b_HI.csv"),header=T,skip=1,
						sep=";")[1,-1] -
					read.csv(paste0(nm.old,vnum.old,"_p173b_HI.csv"),header=T,skip=1,
						sep=";")[1,-1],na.rm=T),0)	
		expect_gt( #10  ##### ATTENTION  expect_lt tests agains only ONE value ##### 
			read.csv(paste0(nm.new,"_p174_HI.csv"),header=T,skip=1,
				sep=";")[1,"EAR1.p"],
			read.csv(paste0(nm.old,vnum.old,"_p174_HI.csv"),header=T,skip=1,
				sep=";")[1,"EAR1.p"])	
		expect_lt( #11  ##### ATTENTION  expect_lt tests agains only ONE value ##### 
			max(
				read.csv(paste0(nm.new,"_p175_HI.csv"),header=T,skip=1,
						sep=";")[,2:4] -
					read.csv(paste0(nm.old,vnum.old,"_p175_HI.csv"),header=T,skip=1,
						sep=";")[,2:4],na.rm=T),0)	
		expect_equal( #11  ##### ATTENTION  expect_lt tests agains only ONE value ##### 
			read.csv(paste0(nm.new,"_p175_HI.csv"),header=T,skip=1,
				sep=";")[,"AI.p"],
			read.csv(paste0(nm.old,vnum.old,"_p175_HI.csv"),header=T,skip=1,
				sep=";")[,"AI.p"])
	}
)

context(" SPADE Excercises 2-part (met TOL2 = 0.5)")
test_that("SPADE: Excercises",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p175b_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p175b_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p175b_amnt.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p175b_amnt.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p175b_freq.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p175b_freq.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p176_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p176_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p177_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p177_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p177b_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p177b_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
	}
)

context(" SPADE Excercises 2-part with non-consumers (met TOL2 = 0.5)")
test_that("SPADE: Excercises 2-part with non-consumers",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p178_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p178_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p181_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p181_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=TOL2)
	}
)

context(" SPADE Excercises 2-part with supplements (met TOL = 1)")
test_that("SPADE: Excercises 2-part with supplements",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p182_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p182_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=1)
	}
)

context(" SPADE Excercises 3- and 4-part (met TOL = 0.5)")
test_that("SPADE: Excercises 3- and 4-part",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p184_HI.csv"),head=T,skip=1,	sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p184_HI.csv"),head=T,skip=1,	sep=";"),	
			tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p186_HI.csv"),head=T,skip=1,	sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p186_HI.csv"),head=T,skip=1,sep=";"),	
			tolerance=TOL2)
		expect_equal(
			read.csv(paste0(nm.new,"_p186b_HI.csv"),head=T,skip=1,	sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p186b_HI.csv"),head=T,skip=1,	sep=";"),	
			tolerance=TOL2)
	}
)

context(" SPADE Excercises bootstrap female (met TOL = 0.0001)")
test_that("SPADE: Excercises bootstrap (female)",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p189.boot_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p189.boot_HI.csv"),head=T,skip=1,
				sep=";")[,c("class","AM","p.0.1","p.0.9","AI","AI.p")],	tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p189.boot_LB.csv"),head=T,skip=1,
				sep=";"),
			read.table(paste0(nm.old,vnum.old,"_p189.boot_LB.csv"),head=T,skip=1,
				sep=";",na.strings=".")[,c("class","AM","p.0.1","p.0.9","AI","AI.p")],	
			tolerance=TOL)
		expect_equal(
			read.csv(paste0(nm.new,"_p189.boot_UB.csv"),head=T,skip=1,
				sep=";"),
			read.table(paste0(nm.old,vnum.old,"_p189.boot_UB.csv"),head=T,skip=1,
				sep=";",,na.strings=".")[,c("class","AM","p.0.1","p.0.9","AI","AI.p")],	
			tolerance=TOL)
	}
)

context(" SPADE Excercises bootstrap male (met TOL = 4)")
test_that("SPADE: Excercises bootstrap (male)",
	{
		expect_equal(
			read.csv(paste0(nm.new,"_p190.boot_HI.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p190.boot_HI.csv"),head=T,skip=1,
				sep=";"),	tolerance=5)
		expect_equal(
			read.csv(paste0(nm.new,"_p190.boot_LB.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p190.boot_LB.csv"),head=T,skip=1,
				sep=";"),	tolerance=5)
		expect_equal(
			read.csv(paste0(nm.new,"_p190.boot_UB.csv"),head=T,skip=1,
				sep=";"),
			read.csv(paste0(nm.old,vnum.old,"_p190.boot_UB.csv"),head=T,skip=1,
				sep=";"),	tolerance=5)
	}
)

TOL=0.001
context(paste0(" SPADE EXTRA:zeros in 1-part model with TOL = ",TOL))
test_that(paste0(" SPADE zeros in 1-part model",
		" the table from version from 3.2"),{
		expect_equal(
			read.csv(paste0("R:/IVO/Afd SIM/SIMHOME/DekkersA/Eclipse/SPADE test/",
					"01_CSV.OUTPUT_v3.2_20170519/Z_EXTRA_zeros1part_v3.2_HI.csv"),header=T,
				skip=1,	sep=";"),
			read.csv(paste0 (pth.basic,"00_SPADE.OUTPUT_v",vnum.new,"_",vdat.new,
					"/2_Tables/Z_EXTRA_zeros1part_v",vnum.new,"_",vdat.new,
					"_HI.csv"),header=T,		skip=1,	sep=";"),tolerance=TOL)
	}
)



