#
# TEST f.spade.sampling dd2017, April 11
#

testdata <- data.frame(
	id  = c(1, 1, 2, 2, 2, 3,4,4,5,5,5,6,6,7,8,8,9,9,9,9,10,10,10,10,10), 
	x   = 1:25,
	sex = c(0,0,1,1,1,1,0,0,0,0,0,1,1,1,1,1,0,0,0,0,0,0,0,0,0),
	strat = as.factor(c("a","a","b","b","b","c","d","d","a","a","a","c","c","d",
			"c","c","a","a","a","a","b","b","b","b","b")))
testdata$sexstrat <- interaction(testdata$strat,testdata$sex,drop=T)

# 10 individuals, so each new bootstrap sample should have 10 different id's
assign("testdataOne",f.data.one.obs.pp(testdata),pos=1)
if(F){
	print(testdataOne)
	table(testdataOne$sex)
# 0 1 
# 5 5 
	table(testdataOne$strat)
# a b c d 
# 3 2 3 2 
	table(sort(testdataOne$sexstrat))
# a.0 b.0 d.0 b.1 c.1 d.1 
#   3   1   1   1   3   1  
}
testthat::test_that("f.spade.sample generates the right number of persons",
	for(ii in 1:10){
		tmp  <- f.spade.sampling(testdata)
		testthat::expect_identical (
			length(unique(tmp$id)),length(unique(testdata$id)))
		testthat::expect_identical (ncol(tmp),ncol(testdata))
	})

testthat::test_that("f.spade.sample generates right number of persons per sex",
	for(ii in 1:10){
		tmp <- f.spade.sampling(testdata,"sex")
		tmpOne <- f.data.one.obs.pp(tmp)
		testthat::expect_identical (
			length(unique(tmp$id)),length(unique(testdata$id)))
		testthat::expect_identical (table(tmpOne$sex),table(testdataOne$sex))
		testthat::expect_identical(ncol(tmp),ncol(testdata))
	}
)

testthat::test_that("f.spade.sample generates right number of persons per strat",
	for(ii in 1:10){
		tmp  <- f.spade.sampling(testdata,"strat")
		tmpOne <- f.data.one.obs.pp(tmp)
		testthat::expect_identical (
			length(unique(tmp$id)),length(unique(testdata$id)))
		testthat::expect_identical (table(tmpOne$strat),table(testdataOne$strat))
	}
)

testthat::test_that(
	"f.spade.sample generates right number of persons per sexstrat",
	for(ii in 1:10){
		tmp  <- f.spade.sampling(testdata,"sexstrat")
		tmpOne <- f.data.one.obs.pp(tmp)
		testthat::expect_identical (
			length(unique(tmp$id)),length(unique(testdata$id)))
		testthat::expect_identical (table(tmpOne$sexstrat),table(testdataOne$sexstrat))
	}
)