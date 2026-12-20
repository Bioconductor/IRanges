test_AtomicList_Summary <- function() {
    vec1 <- c(1L,2L,3L,5L,2L,8L)
    vec2 <- c(15L,45L,20L,1L,15L,100L,80L,5L)
    for (compress in c(TRUE, FALSE)) {
        for (type in c("IntegerList", "RleList")) {
            list1 <- do.call(type, list(one = vec1, vec2, compress = compress))
            checkIdentical(min(list1), sapply(list1, min))
            checkIdentical(max(list1), sapply(list1, max))
            checkIdentical(sum(list1), sapply(list1, sum))
            checkIdentical(mean(list1), sapply(list1, mean))
        }
    }
}

test_CompressedIntegerList_sum_integer_overflow <- function() {
    ## See https://github.com/Bioconductor/IRanges/issues/68
    big <- .Machine$integer.max - 1L

    ## A group whose sum overflows the int range must match base R's own
    ## sum() on an integer vector, which silently promotes to a double
    ## instead of wrapping around.
    x <- IntegerList(a = c(big, big), b = 1:3)
    sx <- as(x, "SimpleIntegerList")
    checkIdentical(sum(x), sapply(sx, sum))
    checkTrue(is.double(sum(x)))
    checkIdentical(unname(sum(x)[["a"]]), 2 * as.double(big))
    checkIdentical(unname(sum(x)[["b"]]), 6)

    ## Groups that don't overflow still get an integer result.
    y <- IntegerList(a = 1:3, b = 4:6)
    sy <- as(y, "SimpleIntegerList")
    checkTrue(is.integer(sum(y)))
    checkIdentical(sum(y), sapply(sy, sum))

    ## NAs are still handled correctly in both branches.
    z <- IntegerList(a = c(big, big, NA), b = c(1L, NA, 3L))
    checkIdentical(sum(z, na.rm=TRUE),
                   sapply(as(z, "SimpleIntegerList"), sum, na.rm=TRUE))
    checkIdentical(sum(z, na.rm=FALSE),
                   sapply(as(z, "SimpleIntegerList"), sum, na.rm=FALSE))
}

test_AtomicList_other_summarization <- function() {
    vec1 <- c(1L,2L,NA,3L,NA,5L,2L,8L)
    vec2 <- c(NA,15L,45L,20L,NA,1L,15L,100L,80L,5L,NA)
    for (compress in c(TRUE, FALSE)) {
        for (type in c("IntegerList", "RleList")) {
            list1 <- do.call(type, list(one = vec1, vec2, compress = compress))
            checkIdentical(mean(list1, na.rm=TRUE),
                           sapply(list1, mean, na.rm=TRUE))
            checkIdentical(var(list1, na.rm=TRUE),
                           sapply(list1, var, na.rm=TRUE))
            checkIdentical(sd(list1, na.rm=TRUE),
                           sapply(list1, sd, na.rm=TRUE))
            checkIdentical(median(list1, na.rm=TRUE),
                           sapply(list1, median, na.rm=TRUE))
            checkIdentical(quantile(list1, na.rm=TRUE),
                           do.call(rbind, lapply(list1, quantile, na.rm=TRUE)))
            checkIdentical(mad(list1, na.rm=TRUE),
                           sapply(list1, mad, na.rm=TRUE))
            checkIdentical(IQR(list1, na.rm=TRUE),
                           sapply(list1, IQR, na.rm=TRUE))
        }
    }
}

