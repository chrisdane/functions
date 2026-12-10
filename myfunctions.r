# r

# my collection of  R functions that I need again and again

# section 1 of 2: geo-physical stuff

# days per month
dpm <- c(Jan=31, Feb=28, Mar=31, Apr=30, May=31, Jun=30, Jul=31, Aug=31, Sep=30, Oct=31, Nov=30, Dec=31)
dpml <- dpm
dpml["Feb"] <- 29

# leap years
is.leap <- function(years) {
    return(((years %% 4 == 0) & (years %% 100 != 0)) | (years %% 400 == 0))
}

ymdhms_to_yearsdec <- function(ymdhms) {

    if (is.character(ymdhms) || is.Date(ymdhms)) { # try to convert to posix
        message("input ymdhms is of type ", typeof(ymdhms), " --> try to convert to POSIX ...")
        ymdhms <- as.POSIXlt(ymdhms, tz="UTC")
        message("-->"); print(head(ymdhms))
        if (length(ymdhms) > 10) print(tail(ymdhms))
    }
    if (all(is.na(match(class(ymdhms), c("Date", "POSIXct", "POSIXlt", "POSIXt"))))) {
        stop("ymdhms must be POSIX*, Date, or character that can be converted to the first two")
    }
    is.leap <- function(years) {
        return(((years %% 4 == 0) & (years %% 100 != 0)) | (years %% 400 == 0))
    }

    years <- ymdhms$year + 1900
    yday <- ymdhms$yday # 0 for January 1; 364 for non-leap December 31
    yearsdec <- years + yday/365
    leapinds <- which(is.leap(years))
    if (length(leapinds) > 0) {
        yearsdec[leapinds] <- years[leapinds] + yday[leapinds]/366
    }
    return(yearsdec)

} # ymdhms_to_yearsdec

# convert positive or negative decimal year (-)yyyy.f  to (-)YYYY-MM-DD HH:MM:SS
yearsdec_to_ymdhms <- function(yearsdec, verbose=F) {
    # - lubridate::date_decimal() is supposed to do the same thing but has a bug (see below)
    # - zoo::yearmon() works well except a slight difference in HH:MM:SS, and only works for years >= 0
    if (F) { # debug
        library(lubridate); library(zoo)
        years <- seq(2000, by=1/12, length.out=12) # positive
        data.frame(lubri=lubridate::date_decimal(years), zoo=as.POSIXct(zoo::yearmon(years)), my=yearsdec_to_ymdhms(years)$text)
        #                 lubri                 zoo                  my
        #1  2000-01-01 00:00:00 2000-01-01 01:00:00 2000-01-01 00:00:00
        #2  2000-01-31 11:59:59 2000-02-01 01:00:00 2000-02-01 00:00:00
        #3  2000-03-02 00:00:00 2000-03-01 01:00:00 2000-03-01 00:00:00
        #4  2000-04-01 12:00:00 2000-04-01 02:00:00 2000-04-01 00:00:00
        #5  2000-05-01 23:59:59 2000-05-01 02:00:00 2000-05-01 00:00:00
        #6  2000-06-01 12:00:00 2000-06-01 02:00:00 2000-06-01 00:00:00
        #7  2000-07-02 00:00:00 2000-07-01 02:00:00 2000-07-01 00:00:00
        #8  2000-08-01 11:59:59 2000-08-01 02:00:00 2000-08-01 00:00:00
        #9  2000-09-01 00:00:00 2000-09-01 02:00:00 2000-09-01 00:00:00
        #10 2000-10-01 12:00:00 2000-10-01 02:00:00 2000-10-01 00:00:00
        #11 2000-10-31 23:59:59 2000-11-01 01:00:00 2000-11-01 00:00:00
        #12 2000-12-01 12:00:00 2000-12-01 01:00:00 2000-12-01 00:00:00
        years <- seq(-1, by=1/12, length.out=24) # negative
        data.frame(lubri=lubridate::date_decimal(years), my=yearsdec_to_ymdhms(years)$text)
        #               lubri                my
        #1  -1-01-01 00:00:00 -1-01-01 00:00:00
        #2  -1-01-30 12:00:00 -1-02-01 00:00:00
        #3  -1-03-02 00:00:00 -1-03-01 00:00:00
        #4  -1-04-01 12:00:00 -1-04-01 00:00:00
        #5  -1-05-02 00:00:00 -1-05-01 00:00:00
        #6  -1-06-01 12:00:00 -1-06-01 00:00:00
        #7  -1-07-02 00:00:00 -1-07-01 00:00:00
        #8  -1-08-01 12:00:00 -1-08-01 00:00:00
        #9  -1-09-01 00:00:00 -1-09-01 00:00:00
        #10 -1-10-01 12:00:00 -1-10-01 00:00:00
        #11 -1-11-01 00:00:00 -1-11-01 00:00:00
        #12 -1-12-01 12:00:00 -1-12-01 00:00:00
        #13  0-01-01 00:00:00  0-01-01 00:00:00
        #14  0-01-31 12:00:00  0-02-01 00:00:00
        #15  0-03-02 00:00:00  0-03-01 00:00:00
        #16  0-04-01 12:00:00  0-04-01 00:00:00
        #17  0-05-02 00:00:00  0-05-01 00:00:00
        #18  0-06-01 12:00:00  0-06-01 00:00:00
        #19  0-07-02 00:00:00  0-07-01 00:00:00
        #20  0-08-01 12:00:00  0-08-01 00:00:00
        #21  0-09-01 00:00:00  0-09-01 00:00:00
        #22  0-10-01 12:00:00  0-10-01 00:00:00
        #23  0-11-01 00:00:00  0-11-01 00:00:00
        #24  0-12-01 12:00:00  0-12-01 00:00:00
    } # debug

    # check
    if (missing(yearsdec)) stop("yearsdec missing")
    if (!is.numeric(yearsdec)) stop("yearsdec must be numeric")
    nonNAinds <- which(!is.na(yearsdec))
    if (length(nonNAinds) == 0) stop("all yearsdec are NA")
    yearsf <- yearsdec[nonNAinds]

    # rounding issue: https://github.com/tidyverse/lubridate/issues/833
    round <- 13 # round necessary; todo: somehow possible without round?
    #yearsf <- round(as.numeric(yearsf), 13)
    yearsf <- round(yearsf, round)

    # shift negative years by -1 but not e.g. -1.0, -2.0
    inds <- which(yearsf < 0 & yearsf %% 1 != 0)
    if (length(inds) > 0) yearsf[inds] <- yearsf[inds] - 1

    years <- trunc(yearsf)
    yearsrel <- yearsf - years
    yearsrel[yearsrel < 0] <- 1 - abs(yearsrel[yearsrel < 0])
    yearsrel <- round(yearsrel, round)
    monthsrel_lookup <- round((0:11)/12, round)
    months <- findInterval(x=yearsrel, vec=monthsrel_lookup)
    monthsrel <- monthsrel_lookup[months]
    dayspm <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
    dayspm <- dayspm[months]
    inds <- which(((years %% 4 == 0) & (years %% 100 != 0)) | (years %% 400 == 0)) # leap
    inds <- inds[which(dayspm[inds] == 28)]
    dayspm[inds] <- 29
    dmons <- yearsrel
    dmons <- dmons - monthsrel
    dmons[months < 12] <- dmons[months < 12]/
        (monthsrel_lookup[months[months < 12]+1] - monthsrel_lookup[months[months < 12]])
    dmons[months == 12] <- dmons[months == 12]/(1 - monthsrel_lookup[months[months == 12]])
    daysf <- dmons*dayspm + 1 # + 1 since day must be > 0 for POSIX*
    days <- trunc(daysf); daysrel <- daysf - days
    if (any(daysrel < 0)) stop("should not happen")
    hoursf <- 24*daysrel; hours <- trunc(hoursf); hoursrel <- hoursf - hours
    minsf <- 60*hoursrel; mins <- trunc(minsf); minsrel <- minsf - mins
    secsf <- 60*minsrel; secs <- trunc(secsf)
    if (verbose) {
        print(head(data.frame(yearsdec, yearsf, years, yearsrel,
                              months, monthsrel, dayspm, dmons,
                              daysf, days, daysrel, hoursf, hours, hoursrel,
                              minsf, mins, minsrel, secsf, secs), n=37))
    }
    text <- paste0(years, "-", sprintf("%02i", months), "-", sprintf("%02i", days), " ",
                   sprintf("%02i", hours), ":", sprintf("%02i", mins), ":", sprintf("%02i", secs))
    if (length(nonNAinds) != length(yearsdec)) {
        years2 <- months2 <- days2 <- hours2 <- mins2 <- secs2 <- text2 <- rep(NA, times=length(yearsdec))
        years2[nonNAinds] <- years
        months2[nonNAinds] <- months
        days2[nonNAinds] <- days
        hours2[nonNAinds] <- hours
        mins2[nonNAinds] <- mins
        secs2[nonNAinds] <- secs
        text2[nonNAinds] <- text
        years <- years2; months <- months2; days <- days2
        hours <- hours2; mins <- mins2; secs <- secs2
        text <- text2
    }
    return(list(ymdhms=list(year=years, mon=months, day=days, hour=hours, min=mins, sec=secs), text=text))
} # yearsdec_to_ymdhms

# make POSIX time with negative years
make_posixlt_origin <- function(years, origin_in=0, origin_out,
                                allow_sticky=T, verbose=0) {

    # simpler: lubridate::date_decimal() but this function has a bug:
    # as.POSIXlt(lubridate::date_decimal(seq(2000, by=1/12, length.out=12)))$mon+1 =
    # 1  1  3  4  5  6  7  8  9 10 10 12

    # input:
    #   years (numeric; negative for "before `origin_in`")
    #   origin_in (numeric; origin of input years; default: 0 CE)
    #   origin_out (numeric; origin of output years; default: same as `origin_in`)
    # output:
    #   dates (POSIXlt; date values with respect to `origin_out`)

    # optional dependency: `sticky::sticky()` keeps the attribute
    # `origin` also after subset of the returned POSIXlt object

    # check
    if (missing(years)) stop("must provide years (integer, numeric or POSIX*)")
    if (!is.integer(years) &&
        !is.numeric(years) &&
        !any(grepl("posix", class(years), ignore.case=T))) {
        stop("years must be integer, numeric or POSIX*")
    }
    if (!is.numeric(origin_in)) stop("origin_in must be numeric")
    if (missing(origin_out)) origin_out <- origin_in
    if (!is.numeric(verbose)) stop("verbose must be numeric")

    nyearsin <- length(years)
    nonNAinds <- which(!is.na(years))
    nnonNA <- length(nonNAinds)
    years <- years[nonNAinds]

    if (verbose > 0) {
        message(nnonNA, "/", nyearsin, " non-NA years:")
        print(head(years))
        print(tail(years))
        message("origin_in = ", origin_in, "\n",
                "origin_out = ", origin_out)
    }

    # capture yyyy.f if input is numeric
    if (is.integer(years) || is.numeric(years)) {
        ymdhms <- yearsdec_to_ymdhms(years)
        if (verbose > 0) {
            message("ymdhms:")
            print(head(ymdhms$text))
            print(tail(ymdhms$text))
        }
        years <- ymdhms$ymdhms$year
        months <- ymdhms$ymdhms$mon
        days <- ymdhms$ymdhms$day
    } else if (any(grepl("posix", class(years), ignore.case=T))) {
        if (any(class(years) == "POSIXct")) years <- as.POSIXlt(years)
        months <- years$mon + 1L
        days <- years$mday
        years <- years$year + 1900L
    }

    # capture different cases
    years_ge_zero_lt_10000 <- which(years >= 0 & years < 10000) # case 1
    years_ge_zero_ge_10000 <- which(years >= 0 & years >= 10000) # case 2
    years_lt_zero <- which(years < 0) # case 3

    # case 1
    # as.POSIXlt("0-1-1") to as.POSIXlt("9999-12-31") -> ok
    if (length(years_ge_zero_lt_10000) > 0) {
        if (verbose > 0) {
            message("case 1 years[years_ge_zero_lt_10000]:")
            cat(capture.output(str(years[years_ge_zero_lt_10000])), sep="\n")
        }
        lt_ge_zero_lt_10000 <- as.POSIXlt(paste0(years[years_ge_zero_lt_10000], "-",
                                                 months[years_ge_zero_lt_10000], "-",
                                                 days[years_ge_zero_lt_10000]), tz="UTC")
        if (verbose > 0) {
            message("case 1 lt_ge_zero_lt_10000:")
            cat(capture.output(str(lt_ge_zero_lt_10000)), sep="\n")
        }
    } # case 1

    # case 2
    # as.POSIXlt("10000-1-1") and above -> error "not in a standard unambiguous format"
    if (length(years_ge_zero_ge_10000) > 0) {
        lt_ge_zero_ge_10000 <- as.POSIXlt(paste0("1337-06-30"), tz="UTC") # placeholder for saving results
        for (yeari in seq_along(years_ge_zero_ge_10000)) {
            by <- paste0(years[years_ge_zero_ge_10000][yeari], " years")
            tmp <- seq.POSIXt(from=as.POSIXlt(paste0("0000-",
                                                     months[years_ge_zero_ge_10000][yeari], "-",
                                                     days[years_ge_zero_ge_10000][yeari]),
                                              tz="UTC"), length.out=2, by=by, tz="UTC")[2]
            lt_ge_zero_ge_10000[yeari] <- as.POSIXlt(tmp)
            if (verbose > 1) message("case 2 year ", years[years_ge_zero_ge_10000][yeari], ": from 0 by ", by, " --> ",
                                     lt_ge_zero_ge_10000[yeari], " since ", origin_in)
        } # for yeari
        if (verbose > 0) {
            message("case 2 lt_ge_zero_ge_10000:")
            cat(capture.output(str(lt_ge_zero_ge_10000)), sep="\n")
        }
    } # case 2

    # case 3
    # below or equal as.POSIXlt("-1-1-1") --> negative year gives error "not in a standard unambiguous format"
    if (length(years_lt_zero) > 0) {
        lt_lt_zero <- as.POSIXlt(paste0("1337-06-30"), tz="UTC") # placeholder for saving results
        for (yeari in seq_along(years[years_lt_zero])) {
            by <- paste0(years[years_lt_zero][yeari], " years")
            tmp <- seq.POSIXt(from=as.POSIXlt(paste0("0000-",
                                                     months[years_lt_zero][yeari], "-",
                                                     days[years_lt_zero][yeari]),
                                              tz="UTC"), length.out=2, by=by, tz="UTC")[2]
            lt_lt_zero[yeari] <- as.POSIXlt(tmp)
            if (verbose > 1) message("case 3 year ", years[years_lt_zero][yeari], ": from 0 by ", by, " --> ",
                                     lt_lt_zero[yeari], " since ", origin_in)
        } # for yeari
        if (verbose > 0) {
            message("case 3 lt_lt_zero:")
            cat(capture.output(str(lt_lt_zero)), sep="\n")
        }

    } # if any negative years since origin_in

    # combine all cases
    posixlt <- as.POSIXlt(seq.POSIXt(as.POSIXlt("0-1-1", tz="UTC"), by="1 day",
                                     l=nyearsin)) # placeholder
    if (length(years_ge_zero_lt_10000) > 0) {
        posixlt[nonNAinds[years_ge_zero_lt_10000]] <- lt_ge_zero_lt_10000
    }
    if (length(years_ge_zero_ge_10000) > 0) {
        posixlt[nonNAinds[years_ge_zero_ge_10000]] <- lt_ge_zero_ge_10000
    }
    if (length(years_lt_zero) > 0) {
        posixlt[nonNAinds[years_lt_zero]] <- lt_lt_zero
    }
    if (length(nonNAinds) != nyearsin) {
        posixlt[seq_len(nyearsin)[-nonNAinds]] <- NA
    }
    if (verbose > 0) {
        message("posixlt:")
        cat(capture.output(str(posixlt)), sep="\n")
    }

    # shift to new origin
    if (origin_out != origin_in) {

        shift_by <- origin_in - origin_out
        if (verbose > 0) message("shift\n   ", min(posixlt), " to ", max(posixlt), " since ", origin_in, "\n",
                             "by ", shift_by, " years:")
        posixlt$year <- posixlt$year + shift_by
        if (verbose > 0) {
            message("   ", min(posixlt), " to ", max(posixlt), " since ", origin_out)
            message("class(posixlt) = ", class(posixlt))
        }

    } # if origin_out != origin_in or not

    # append origin
    attributes(posixlt)$origin <- origin_out
    if (verbose > 0) message("class(posixlt) = ", paste(class(posixlt), collapse=", "))

    # fix time zone
    #posixlt$zone <- rep("UTC", times=length(posixlt)) # todo: this breaks if input `years` is of length 1
    #if (verbose > 0) message("6 class(posixlt) = ", class(posixlt))

    # sort
    #posixlt <- sort(posixlt)

    # make own `origin` attribute sticky
    if (allow_sticky) {
        if (verbose > 0) message("load sticky package and make `origin` attribute permanent. ",
                                 "set `allow_sticky=F` if you do not want that.")
        if (!any(search() == "package:sticky")) library(sticky)
        posixlt <- sticky::sticky(posixlt)
    } # if allow_sticky

    return(posixlt)

} # make_posixlt_origin

doy2date <- function(doys=1:366, year=2004) {
    if (!is.numeric(doys)) stop("provided doy must be numeric")
    if (any(min(doys) < 1)) stop("provided doys must be >= 1")
    if (any(max(doys) > 366)) stop("provided doys must be <= 366")
    if (!is.numeric(year)) stop("provided year must be numeric")
    if (length(year) != 1) stop("provided year must be of length 1")
    is.leap <- function(years) {
        return(((years %% 4 == 0) & (years %% 100 != 0)) | (years %% 400 == 0))
    }
    if (!is.leap(year)) {
        if (any(doys > 365)) {
            stop("provided year ", year, " is not a leap-year but some provided doys are > 365")
        }
        ndays_per_year <- 356
    } else {
        ndays_per_year <- 366
    }
    dates <- seq.POSIXt(from=as.POSIXct(paste0(year, "-1-1"), "UTC"),
                        to=as.POSIXct(paste0(year, "-12-31"), "UTC"),
                        l=ndays_per_year)
    doys_all <- as.POSIXlt(dates)$yday + 1
    inds <- match(doys, doys_all)
    if (any(is.na(inds))) stop("this case should be captured in the check above. implement!")
    return(data.frame(date=dates[inds], doy=doys_all[inds]))
} # doy2date

difftime_yr <- function(from, to) {
    # the first- and current-year-problem:
    # calc age from e.g. 1992-05-02 (leap year) to 2022-05-02 (non-leap year)
    # wrong method:
    # age_a <- 1 - from[datei]$yday/366 # rest of first year = 0.6666667
    # age_a <- age_a + to[datei]$yday/365 # first part of current year = 0.3342466
    # --> age_a = 0.6666667 + 0.3342466 = 1.000913 != 1 --> wrong
    # --> this method only works if first and current year are both either non-leap or leap years
    # correct method:
    # age_a <- 1 - (from[datei]$mon/12 + from[datei]$mday/31/12) # rest of first year = 0.6612903
    # age_a <- age_a + to[datei]$mon/12 + to[datei]$mday/31/12 # first part of current year = 0.3387097
    # --> age_a = 0.6612903 + 0.3387097 = 1 --> correct
    if (missing(from)) {
        message("`from` is missing --> use 1970-1-1")
        from <- base::as.POSIXct("1970-1-1", tz="UTC")
    }
    if (missing(to)) {
        to <- base::as.POSIXct(Sys.time(), tz="UTC")
        message("`to` is missing --> use today: ", format(to, "%Y-%m-%d"))
    }
    for (i in seq_len(2)) {
        if (i == 1) arg <- from
        if (i == 2) arg <- to
        class <- class(arg)
        if (length(class) == 2 && class[2] == "POSIXt") {
        } else if (length(class) == 1 && class == "Date") {
            # nothing to do
        } else {
            message("class of `", ifelse(i == 1, "from", "to"), "` (\"",
                    paste(class, collapse="\", \""), "\") must be \"Date\" or \"POSIX*t\" --> run `base::as.POSIXct()` ...")
            if (is.character(arg) && arg == "today" ) arg <- Sys.Date()
            arg <- base::as.POSIXct(arg)
            message("arg = ", arg)
            if (i == 1) from <- arg
            if (i == 2) to <- arg
        }
    }
    if (length(from) != length(to)) {
        if (length(from) == 1 && length(to) != 1) { # repeat from
            from <- rep(from, times=length(to))
        } else if (length(from) != 1 && length(to) == 1) { # repeat to
            to <- rep(to, times=length(from))
        } else {
            stop("`from` and `to` must either be of same length or, if not, one of both must be of length 1")
        }
    }

    # ignore hour, min, sec
    fromlt <- base::as.POSIXlt(from); tolt <- base::as.POSIXlt(to)
    fromlt$hour <- fromlt$min <- fromlt$sec <- tolt$hour <- tolt$min <- tolt$sec <- 0
    from <- base::as.POSIXct(fromlt); to <- base::as.POSIXct(tolt) # update

    dpms <- c("Jan"=31, "Feb"=28, "Mar"=31, "Apr"=30, "May"=31, "Jun"=30, # days per month of non-leap year
              "Jul"=31, "Aug"=31, "Sep"=30, "Oct"=31, "Nov"=30, "Dec"=31)
    mpy <- 12 # 12 months per year
    ages_yr <- ages_day <- rep(NA, times=length(from)) # todo: ages_day
    for (datei in seq_along(ages_yr)) {
        dpm_start <- unname(dpms[fromlt[datei]$mon + 1]) # days per month of start month
        if (fromlt[datei]$mon + 1 == 2 && # if start mon is Feb and start year is leap year
            (((fromlt[datei]$year+1900) %% 4 == 0) & ((fromlt[datei]$year+1900) %% 100 != 0)) | ((fromlt[datei]$year+1900) %% 400 == 0)) {
            dpm_start <- 29
        }
        # decimal of start date:
        age_a <- fromlt[datei]$mon/mpy + fromlt[datei]$mday/dpm_start/mpy # 0.3387097
        if (to[datei] > from[datei]) { # current date is after start date (hour, min, sec ignored)
            if (tolt[datei]$year > fromlt[datei]$year) { # current date is already next year
                age_a <- 1 - age_a # rest of first year: 1 - 0.3387097 = 0.6612903 yrs
                dpm_current <- unname(dpms[tolt[datei]$mon + 1]) # days per month of current month
                if (tolt[datei]$mon + 1 == 2 && # if current mon is Feb and current year is leap year
                    (((tolt[datei]$year+1900) %% 4 == 0) & ((tolt[datei]$year+1900) %% 100 != 0)) | ((tolt[datei]$year+1900) %% 400 == 0)) {
                    dpm_current <- 29
                }
                # rest of first year + decimal of current date:
                age_a <- age_a + tolt[datei]$mon/mpy + tolt[datei]$mday/dpm_current/mpy # 0.6612903 + (0 < x <= 1)
                # add 1 year for every year between start year and current year:
                nyears <- tolt[datei]$year - fromlt[datei]$year
                age_a <- age_a + nyears - 1
            } else { # current date is in the same year as first date
                age_a <- (tolt[datei]$mon/mpy + tolt[datei]$mday/dpm_start/mpy) - age_a # (0.3413978 <= x <= 1) - 0.3387097
                # -> age_a = 0.3413978 - 0.3387097 = 0.0026881 yrs if current date only one day later than start date
            }
        } else if (to[datei] == from[datei]) { # current date and start date are identical
            if ((((fromlt[datei]$year+1900) %% 4 == 0) & ((fromlt[datei]$year+1900) %% 100 != 0)) | ((fromlt[datei]$year+1900) %% 400 == 0)) {
                age_a <- 1/366 # 0.00273224 yrs
            } else {
                age_a <- 1/365 # 0.002739726 yrs
            }
        } else { # current date is before start date
            stop("datei ", datei, ": from ", from[datei], " to ", to[datei], " --> `from` > `to`")
        }
        ages_yr[datei] <- age_a
    } # for datei
    return(data.frame(from=from, to=to, dyr=ages_yr, dmon=ages_yr*12))
} # difftime_yr()

if (F) { # todo: seq(from, to, by=non-integer-month)
    origin <- as.POSIXlt("2015-1-1 00:00:00") # from nc1$dim$time$units = "months since 2015-1-1 00:00:00"
    dts <- nc1$dim$time$vals # 0.5 12 24 ... 984 996 1007 months since 2015-1-1
    # integer months can be understood by `seq`, non-integer months not:
    time <- rep(origin, times=length(dts)) # placeholder
    month_of_origin <- origin$mon+1 # e.g. 1 for January
    for (ti in seq_along(time)) {
        if (dts[ti] %% 1 == 0) { # dt in months is integer, e.g. 12 --> `seq` can be used
            time[ti] <- seq(origin, by=paste0(dts[ti], " months"), length.out=2)[2]
        } else if (F) { # dt in months is not integer, e.g. 0.5 --> `seq` can not be used
            full_month <- floor(dts[i]) # e.g. 0 or 12
            rest <- dts[ti] %% 1 # e.g. 0.5
            if (full_month == 0) { # use only origin + rest
                time[ti] <- a
            } else { # full_month is not 0
               a <- seq(origin, by=paste0(dts[ti], " months"), length.out=2)[2]
            }
        }
    }
}

# get dt from file
get_dt_from_file <- function(files, year_from, year_to) {
    steps_per_year <- NA_real_

    ts <- suppressWarnings(system(paste0(cdo, " -s showtimestamp ", files[1]), intern=T))
    ts <- trimws(strsplit(paste(ts, collapse=" "), "[[:space:]]+")[[1]])
    ts <- ts[nzchar(ts)]
    ts <- tryCatch(as.POSIXct(ts, tz="UTC"), error=function(e) NULL)
    if (!is.null(ts) && length(ts) >= 2 && !anyNA(ts)) {
        step_days <- stats::median(diff(as.numeric(ts)))/86400
        if (step_days > 0) steps_per_year <- 365.25/step_days
    }

    if (is.na(steps_per_year)) { # tier 2: 1st file's ntime * nfiles, over the requested years
        ntime1 <- suppressWarnings(as.integer(system(paste0(cdo, " -s ntime ", files[1]), intern=T)))
        n_years <- year_to - year_from + 1
        if (length(ntime1) == 1 && !is.na(ntime1) && ntime1 > 0 && n_years > 0) {
            steps_per_year <- ntime1*length(files)/n_years
        }
    }
    if (is.na(steps_per_year) || steps_per_year <= 0) return("unknown")

    known <- c(year=1, mon=12, day=365.25, "6hr"=4*365.25, "3hr"=8*365.25, hr=24*365.25)
    ratios <- abs(log(steps_per_year/known))
    besti <- which.min(ratios)
    if (ratios[besti] <= log(1.15)) names(known)[besti] else paste0(round(steps_per_year), "ts_yr-1")
} # get_dt_from_file

# business days
business_days <- function(where="Germany/BR", weekend_days=c("Saturday", "Sunday"), year=2025) {

    # holiday(Holiday="Germany", year=2024) --> object 'Germany' of mode 'function' was not found
    # bizdays::bizdays("2013-01-02", "2013-01-31", "Germany") --> Error in check_calendar(cal) : Invalid calendar name: Germany
    # --> bizdays:::check_calendar::calendars():
    # Calendars:
    # Brazil/ANBIMA, Brazil/B3, Brazil/BMF, actual, weekends

    known_locations <- c("Germany/BR") # notation from `holiday` package
    if (!any(where == known_locations)) stop("`where` must be one of ", paste(known_locations, collapse=", "))
    dt_day_seconds <- 86400L

    # get holidays
    message("define holiday days for location ", where, " of year ", year, " ...")
    holidays <- c()
    if (grepl("Germany", where)) {
        library(timeDate)
        ostersonntag <- as.character(timeDate::Easter(year))
        holidays <- c("neujahr"=paste0(year, "-01-01"),
                      "ostersonntag"=ostersonntag,
                      "tag_der_arbeit"=paste0(year, "-05-01"),
                      "tag_der_dt_einheit"=paste0(year, "-10-03"),
                      "weihnachtstag1"=paste0(year, "-12-25"),
                      "weihnachtstag2"=paste0(year, "-12-26"))
        holidays <- as.POSIXct(holidays)
        holidays <- c(holidays,
                      "karfreitag"=unname(holidays["ostersonntag"]) - 2L*dt_day_seconds,
                      "ostermontag"=unname(holidays["ostersonntag"]) + 1L*dt_day_seconds,
                      "christi_himmelfahrt"=unname(holidays["ostersonntag"]) + 39L*dt_day_seconds,
                      "pfingstmontag"=unname(holidays["ostersonntag"]) + 50L*dt_day_seconds)
    }
    if (where == "Germany/BR") {
        if (year >= 2018) {
            holidays <- c(holidays,
                          "reformationstag"=as.POSIXct(paste0(year, "-10-31")))
        }
    }
    holidays <- sort(holidays)
    message("--> defined ", length(holidays), " holidays:")
    print(format(holidays, "%a, %Y-%m-%d"))

    # get all days of year
    message("\nget all days of year ", year, " ...")
    week_days <- seq.POSIXt(from=as.POSIXct(paste0(year, "-1-1")), to=as.POSIXct(paste0(year, "-12-31")), by="day")
    week_days <- as.POSIXlt(week_days)
    week_days$hour <- 0 # set all %H to zero: "2025-03-30 00:00:00 CET"  "2025-03-31 01:00:00 CEST"
    week_days <- as.POSIXct(week_days)
    message("--> ", length(week_days), " days")

    # remove holidays
    if (length(holidays) > 0) {
        inds <- match(holidays, week_days)
        if (anyNA(inds)) stop("this should not happen") # maybe wrong HH:MM:SS?
        message("\n--> remove ", length(inds), " holidays ...")
        business_days <- week_days[-inds]
        if (length(business_days) == 0) stop("removed all possible week_days")
    }

    # remove weekends
    message("\nidentify all weekend days based on `weekend_days` = ", paste(weekend_days, collapse=", "), " via base::weekdays() ...")
    inds <- which(!is.na(match(base::weekdays(business_days), weekend_days)))
    if (length(inds) > 0) {
        message("--> remove ", length(inds), " weekend days ...")
        business_days <- business_days[-inds]
    }
    if (length(business_days) == 0) stop("removed all possible business_days")

    message("\nreturn ", length(business_days), " business_days")
    return(business_days)

} # business_days

# radian to degree
rad2deg <- function(rad) {
    rad * 180 / base::pi
} # rad2deg

# degree to radian
deg2rad <- function(deg) {
    deg / 180 * base::pi
} # rad2deg

# minute/second degree to decimal degree longitude/latitude
deg2dec <- function(deg=0.0, min=0.0, sec=0.0, verbose=F) {
    if (verbose) {
        if (length(deg) == 1 && length(min) == 1 && length(sec) == 1) {
            message("deg2dec(): dec = deg + min/60 + sec/3600 = ", deg, " + ", min, "/60 + ", sec, "/3600")
        } else {
            message("deg2dec(): dec = deg + min/60 + sec/3600")
        }
    }
    dec <- deg + min/60 + sec/3600
    return(dec)
} # deg2dec

m2lon <- function(dm, alat) {
    # American Practical Navigator, 2002 Bicentennial Edition
    # Appendix: Tables (p. 557, pdf p. 567)
    # --> Cartographic tables (p. 558, pdf p. 568)
    #     --> Table 7 Explanation: Length of a Degree of Lat and Lon (p. 558, pdf p. 568)
    #     --> Table 7: p. 672, pdf p. 682
    # > This table gives the length of one degree of lat and lon at intervals of 1° lat.
    #   In case of lat, the values given are the lengths of the arcs extending half a deg
    #   on each side of the tabulated lats.
    #   The values were computed using the World Geodetic System ellipsoid of 1972:
    #      M = 111,132.92 - 559.82 cos 21L + 1.175 cos 4L - 0.0023 cos 6L + ...
    #      P = 111,412.84 cos L - 93.5 cos 3L + 0.118 cos 5L - ...
    #   in which M is the length of 1° of the meridian (latitude), L is the latitude,
    #   and P is the length of 1° of the parallel (longitude).

    # http://www.movable-type.co.uk/scripts/latlong.html

    # dm = distance in meters
    # alat = average latitude between the two fixes

    semi_major_axis_wgs84_m <- 6378137 # a
    semi_minor_axis_wgs84_m <- 6356752.3142 # b
    # flattening of wgs84 ellipsoid = (a-b)/a ~ 0.003352811 ~ 1/298.257223563
    flattening <- (semi_major_axis_wgs84_m - semi_minor_axis_wgs84_m)/semi_major_axis_wgs84_m

    rlat <- alat * pi/180 # alat in radian
    p <- 111415.13 * cos(rlat) - 94.55 * cos(3 * rlat)
    dlon <- dm / p
    return(dlon)
} # m2lon

m2lat <- function(dm, alat) {
    # dm = meters
    # alat = average latitude between the two fixes
    # American Practical Navigator, Vol II, 1975 Edition, p 5
    # http://www.movable-type.co.uk/scripts/latlong.html
    rlat <- alat * pi/180 # alat in radian
    m <- 111132.09 - 566.05 * cos(2 * rlat) + 1.2 * cos(4 * rlat)
    dlat <- dm / m
    return(dlat)
} # m2lat

km2deg <- function(dkm=100, lat=45) {
    # modified from https://github.com/omerkara/okara/blob/master/R/spatial_functions.R:km2d
    library(fields)
    if (!is.vector(dkm)) {
        if (length(dim(dkm)) == 1) {
            dkm <- as.vector(dkm)
        } else {
            stop("`dkm` must be vector")
        }
    }
    if (!is.vector(lat)) {
        if (length(dim(lat)) == 1) {
            lat <- as.vector(lat)
        } else {
            stop("`lat` must be vector")
        }
    }
    if (length(dkm) != length(lat)) {
        if (length(dkm) == 1) {
            dkm <- rep(dkm, times=length(lat))
        } else if (length(lat) == 1) {
            lat <- rep(lat, times=length(dkm))
        } else {
            stop("`dkm` and `lat` must either be of same length or one of the two must be of length 1")
        }
    }
    message("convert km to degree at ", length(dkm), " locations ...")
    deg <- rep(NA, times=length(dkm))
    for (di in seq_along(dkm)) {
        one_deg_km <- fields::rdist.earth(cbind(0, lat[di]),
                                          cbind(1, lat[di]),
                                          miles=F)
        deg[di] <- dkm[di]/one_deg_km
    } # for di
    return(data.frame(dkm=dkm, lat=lat, deg=deg))
} # km2deg

# spatial distances
# https://www.r-bloggers.com/great-circle-distance-calculations-in-r/

# Calculates the geodesic distance between two points specified by radian latitude/longitude using the
# Spherical Law of Cosines (slc)
distance_slc <- function(lon1, lat1, lon2, lat2, r_earth_km=6371) {
    pi180 <- pi/180
    lon1 <- lon1*pi180
    lat1 <- lat1*pi180
    lon2 <- lon2*pi180
    lat2 <- lat2*pi180
    d <- acos(sin(lat1)*sin(lat2) + cos(lat1)*cos(lat2) * cos(lon2-lon1)) * r_earth_km
    return(list(dist_km=d, r_km=r_earth_km))
} # distance_slc

# Calculates the geodesic distance between two points specified by radian latitude/longitude using the
# Haversine formula (hf)
distance_hf <- function(lon1, lat1, lon2, lat2, r_earth_km=6371) {
    pi180 <- pi/180
    lon1 <- lon1*pi180
    lat1 <- lat1*pi180
    lon2 <- lon2*pi180
    lat2 <- lat2*pi180
    dlon <- lon2 - lon1
    dlat <- lat2 - lat1
    a <- sin(dlat/2)^2 + cos(lat1) * cos(lat2) * sin(dlon/2)^2
    c <- 2 * asin(min(1,sqrt(a)))
    d <- r_earth_km * c
    return(list(dist_km=d, r_km=r_earth_km))
} # distance_hf

# Calculates the geodesic distance between two points specified by radian latitude/longitude using
# Vincenty inverse formula for ellipsoids (vif)
distance_vif <- function(lon1, lat1, lon2, lat2, globe="WGS-84 ellipsoid") {

    if (globe == "WGS-84 ellipsoid") { # WGS-84 ellipsoid parameters
        a <- 6378137         # length of major axis of the ellipsoid (radius at equator)
        b <- 6356752.314245  # ength of minor axis of the ellipsoid (radius at the poles)
        f <- 1/298.257223563 # flattening of the ellipsoid
    } else {
        stop("globe ", globe, " not implemented")
    }

    pi180 <- pi/180
    lon1 <- lon1*pi180
    lat1 <- lat1*pi180
    lon2 <- lon2*pi180
    lat2 <- lat2*pi180

    L <- lon2 - lon1 # difference in longitude
    U1 <- atan((1-f) * tan(lat1)) # reduced latitude
    U2 <- atan((1-f) * tan(lat2)) # reduced latitude
    sinU1 <- sin(U1)
    cosU1 <- cos(U1)
    sinU2 <- sin(U2)
    cosU2 <- cos(U2)

    cosSqAlpha <- NULL
    sinSigma <- NULL
    cosSigma <- NULL
    cos2SigmaM <- NULL
    sigma <- NULL

    lambda <- L
    lambdaP <- 0
    iterLimit <- 100
    while (abs(lambda-lambdaP) > 1e-12 & iterLimit>0) {
        sinLambda <- sin(lambda)
        cosLambda <- cos(lambda)
        sinSigma <- sqrt( (cosU2*sinLambda) * (cosU2*sinLambda) +
                          (cosU1*sinU2-sinU1*cosU2*cosLambda) * (cosU1*sinU2-sinU1*cosU2*cosLambda) )
        if (sinSigma==0) return(0)  # Co-incident points
        cosSigma <- sinU1*sinU2 + cosU1*cosU2*cosLambda
        sigma <- atan2(sinSigma, cosSigma)
        sinAlpha <- cosU1 * cosU2 * sinLambda / sinSigma
        cosSqAlpha <- 1 - sinAlpha*sinAlpha
        cos2SigmaM <- cosSigma - 2*sinU1*sinU2/cosSqAlpha
        if (is.na(cos2SigmaM)) cos2SigmaM <- 0  # Equatorial line: cosSqAlpha=0
        C <- f/16*cosSqAlpha*(4+f*(4-3*cosSqAlpha))
        lambdaP <- lambda
        lambda <- L + (1-C) * f * sinAlpha *
                  (sigma + C*sinSigma*(cos2SigmaM+C*cosSigma*(-1+2*cos2SigmaM*cos2SigmaM)))
        iterLimit <- iterLimit - 1
    }
    if (iterLimit==0) return(NA)  # formula failed to converge
    uSq <- cosSqAlpha * (a*a - b*b) / (b*b)
    A <- 1 + uSq/16384*(4096+uSq*(-768+uSq*(320-175*uSq)))
    B <- uSq/1024 * (256+uSq*(-128+uSq*(74-47*uSq)))
    deltaSigma = B*sinSigma*(cos2SigmaM+B/4*(cosSigma*(-1+2*cos2SigmaM^2) -
                             B/6*cos2SigmaM*(-3+4*sinSigma^2)*(-3+4*cos2SigmaM^2)))
    s <- b*A*(sigma-deltaSigma) / 1000

    return(list(dist_km=s, r_eq_km=a/1e3, r_pole_km=b/1e3, f=f))
} # distance_vif

# distance from fields::rdist.earth
distance_fields <- function(lon1, lat1, lon2, lat2) {
    library(fields)
    dist <- fields::rdist.earth(x1=matrix(c(lon1, lat1), ncol=2),
                                x2=matrix(c(lon2, lat2), ncol=2),
                                miles=F)
    return(list(dist_km=dist, r_km=6378.388))
}

# distance from raster::pointDistance
# uses `raster:::.geodist`:  a = 6378137, f = 1/298.257223563
distance_raster <- function(lon1, lat1, lon2, lat2) {
    library(raster)
    p1 <- c(lon1, lat1)
    p2 <- c(lon2, lat2)
    dist <- raster::pointDistance(p1, p2, lonlat=T)
    return(list(dist_km=dist/1e3, r_km=6378137/1e3, f=1/298.257223563))
} # distance_raster

# http://www.teos-10.org/pubs/gsw/html/gsw_distance.html
# converted from matlab to r form https://github.com/TEOS-10/GSW-Matlab
distance_teos10 <- function(lon1, lat1, lon2, lat2, pres1=0, pres2=0, r_earth_m=6371000) {

    pi180 <- pi/180
    lon1 <- lon1*pi180
    lat1 <- lat1*pi180
    lon2 <- lon2*pi180
    lat2 <- lat2*pi180

    dlon <- lon2 - lon1
	dlat <- lat2 - lat1
	a <- (sin(0.5*dlat))^2 + cos(lat1)*cos(lat2)*(sin(0.5*dlon))^2
	angles <- 2 * atan2(sqrt(a), sqrt(1 - a))
    p_mid <- 0.5*(pres1 + pres2)
	if (p_mid != 0) {
        lat_mid <- 0.5*(lat1 + lat1)
        library(gsw)
        z <- gsw::gsw_z_from_p(p=p_mid, latitude=lat_mid) # z is height and is negative in the ocean
    } else {
        z <- p_mid # = 0
    }
	distance <- (r_earth_m + z)*angles

    return(list(dist_km=distance/1e3, r_km=r_earth_m/1e3))
} # distance_teos10

# fesom1 gen_support.F90:dist_on_earth
distance_fesom1 <- function(lon1, lat1, lon2, lat2, r_earth_km=6367.5) {
    pi180 <- pi/180
    lon1 <- lon1*pi180
    lat1 <- lat1*pi180
    lon2 <- lon2*pi180
    lat2 <- lat2*pi180
    alpha <- acos(cos(lat1)*cos(lat2)*cos(lon1-lon2)+sin(lat1)*sin(lat2))
    dist <- r_earth_km*abs(alpha)
    return(list(dist_km=dist, r_km=r_earth_km))
} # distance_fesom1

#library(SDMTools) # for grid.info()
#area_m2 <- grid.info(lats=lat, cellsize=diff(lon)[1])$area

# Calculates the geodesic distance between two points specified by degrees latitude/longitude
# using different methods
dists <- function(lon1=8.38, lat1=45.80, lon2=8.38+1, lat2=45.80+1, pres1=0, pres2=0) {
	slc <- distance_slc(lon1, lat1, lon2, lat2)
    hf <- distance_hf(lon1, lat1, lon2, lat2)
	vif <- distance_vif(lon1, lat1, lon2, lat2)
	fields <- distance_fields(lon1, lat1, lon2, lat2)
	raster <- distance_raster(lon1, lat1, lon2, lat2)
    teos10 <- distance_teos10(lon1, lat1, lon2, lat2)
    fesom1 <- distance_fesom1(lon1, lat1, lon2, lat2)
    df <- data.frame(slc=slc$dist_km, hf=hf$dist_km, vif=vif$dist_km,
                     fields=fields$dist_km, raster=raster$dist_km, teos10=teos10$dist_km,
                     fesom1=fesom1$dist_km)
    return(df)
} # dists

# convert longitudes from 0,360 to -180,180
convert_lon_360_to_180 <- function(nc_file, nc_out, nc_varname, lon360, data360, londimind) {
    # input:
    #   if `nc_file` and `nc_out` (and optionally nc_varname`):
    #       load lon360 from nc dims (and optionally data360 form `nc_varname`) from nc file
    #   else if `lon360`:
    #       work on provided numeric lon360 (and optionally data360) data directly
    if (missing(nc_file) && missing(lon360)) {
        stop("provide either `nc_file` or `lon360`")
    }
    if (!missing(nc_file)) { # case 1: user provided nc file and not data
        if (missing(nc_out) || is.null(nc_out)) stop("`nc_file` was provided but not `nc_out`")
        dir.create(dirname(nc_out), recursive=T, showWarnings=F)
        if (file.access(dirname(nc_out), mode=2) == -1) { # not writeable
            stop("directory of `nc_out` = \"", nc_out, "\" not writable")
        }
        if (file.exists(nc_file) && file.access(nc_file, mode=4) != -1) { # file exists and is readable
            message("load ncdf4 package and run ncdf4::nc_open() on `nc_file` = \"", nc_file, "\" ...")
            library(ncdf4)
            nc <- ncdf4::nc_open(nc_file)
            known_lon_dimnames <- c("lon", "lons", "longitude")
            message("check nc dims for \"lon\", \"lons\", \"longitude\" ...")
            # find and load lons
            if (any(!is.na(match(known_lon_dimnames, names(nc$dim))))) {
                lonind <- which(!is.na(match(known_lon_dimnames, names(nc$dim))))
                if (length(lonind) != 1) {
                    stop("found ", length(lonind), " matching dims: ",
                         "\"", paste(known_lon_dimnames[lonind], collapse="\", \""), "\"",
                         " --> only one allowed")
                }
                lonind <- which(names(nc$dim) == c(known_lon_dimnames[lonind]))
                message("--> use \"", names(nc$dim)[lonind], "\" dim with ", nc$dim[[lonind]]$len, " values from ",
                        paste(head(nc$dim[[lonind]]$vals), collapse=", "), " to ",
                        paste(tail(nc$dim[[lonind]]$vals), collapse=", "), " as lon360 dim ...")
                lon360 <- nc$dim[[lonind]]$vals
            } else {
                stop("found not any dimension having one of those names")
            }

            # check nc_varname
            if (missing(nc_varname) || is.null(nc_varname)) {
                message("`nc_varname` not provided --> use all variables from nc file")
                nc_varname <- names(nc$var)
            } else {
                if (typeof(nc_varname) != "character") stop("provided `nc_varname` must be of type \"character\"")
                nc_varname <- strsplit(nc_varname, ",")[[1]] # if provided as "var1,var2"
            }

            # load nc_varname from nc_file
            data360 <- vector("list", length=length(nc_varname))
            for (vi in seq_along(nc_varname)) {
                message("check if `nc_varname[", vi, "]` \"", nc_varname[vi], "\" has lon dim ...")
                varind <- which(nc_varname[vi] == names(nc$var))
                if (length(varind) != 1) {
                    stop("this varname was not identified once from available nc varnames \"",
                         paste(names(nc$var), collapse="\", \""), "\"")
                }
                lonid <- nc$dim[[lonind]]$id
                dims_of_var <- nc$var[[varind]]$dimids
                londimind <- which(dims_of_var == lonid)
                if (length(londimind) == 0) { # not any dim of current var is the lon dim
                    message("--> did not find lon id ", lonid, " in ", nc_varname[vi],
                            " dimids ", paste(dims_of_var, collapse=", "), " --> skip this var")
                } else if (length(londimind) == 1) { # current var has a dim that is the lon dim
                    message("--> dims(", nc_varname[vi], ") = ", paste(dim(data360), collapse=", "),
                            " --> londimind = ", londimind)
                    message("--> load ", nc_varname[vi], " from nc file via ncdf4::ncvar_get() ...")
                    data360[[vi]] <- ncdf4::ncvar_get(nc, nc_varname[vi])
                    names(data360)[vi] <- nc_varname[vi]
                    attributes(data360[[vi]]) <- list(varind=varind, dim=dim(data360[[vi]]))
                } else {
                    stop("--> found ", length(londimind), " lon dims with id ", lonid, " in ", nc_varname[vi],
                         " dimids ", paste(dims_of_var, collapse=", "), ". should only be one lon dim.")
                }
            } # for vi in nc_varname

            # remove variables without lon dim
            inds <- which(sapply(data360, is.null))
            if (length(inds) > 0) {
                if (length(inds) == length(data360)) {
                    stop("non of the variables ", paste(nc_varname, collapse=", "),
                         " has a lon dim")
                } else {
                    data360 <- data360[-inds]
                }
            }

        } else { # provided nc file not readable
            stop("provided `nc_file` = \"", nc_file, "\" does not exist as file or is not readable")
        }

    } else { # case 2: user provided lon360 (and data360) data and not nc file
        # check input data
        if (!is.numeric(lon360)) stop("`lon360` must be numeric")
        if (!missing(data360)) { # if data360 was provided
            if (!is.list(data360)) data360 <- list(data360)
            for (vi in seq_along(data360)) {
                if (!is.numeric(data360[[vi]])) stop("`data360[[", vi, "]]` is not numeric")
                if (missing(londimind)) { # londimind not provided
                    message("`londimind` not provided --> try to determine from ",
                            "length(lon360) = ", length(lon360), "; dims(data360) = (",
                            paste(dim(data360[[vi]]), collapse=","), ") ... ", appendLF=F)
                    londimind <- which(dim(data360[[vi]]) == length(lon360))
                    if (length(londimind) != 1) {
                        stop("number of longitudes was found ", length(ind), " times in data dims")
                    } else {
                        message("--> londimind = ", londimind)
                    }
                } else { # if londimind was provided
                    if (!is.numeric(londimind)) stop("`londimind` must be numeric")
                }
            } # for vi variables
        } else { # if data360 was not provided
            data360 <- NULL
        }
    } # if nc_file or data360 was provided

    # start converting from 0,360 --> -180,180
    ge0_and_lt180_inds <- which(lon360 >= 0 & lon360 < 180)
    ge180_and_lt360_inds <- which(lon360 >= 180 & lon360 < 360)
    ge360_inds <- which(lon360 >= 360)
    lon180 <- c()
    if (length(ge180_and_lt360_inds) > 0) lon180 <- c(lon180, lon360[ge180_and_lt360_inds] - 360)
    if (length(ge360_inds) > 0) lon180 <- c(lon180, lon360[ge360_inds] - 360)
    if (length(ge0_and_lt180_inds) > 0) lon180 <- c(lon180, lon360[ge0_and_lt180_inds])
    if (length(lon180) != length(lon360)) stop("length(lon180) != length(lon360). sth wrong")
    if (all(lon180 == lon360)) message("--> lon180 = lon360. no conversion necessary")
    ret <- list(lon180=lon180)
    if (!is.null(data360)) {
        if (all(lon180 == lon360)) { # no conversion necessary
            ret$data180 <- data360
        } else { # conversion necessary
            data180 <- vector("list", length=length(data360))
            names(data180) <- names(data360)
            for (vi in seq_along(data180)) {
                arr360 <- as.array(data360[[vi]]) # any dims
                cmd <- paste0("data180[[", vi, "]] <- abind::abind(")
                cmd1 <- cmd2 <- cmd3 <- NA
                verbose <- list()
                if (length(ge180_and_lt360_inds) > 0) {
                    tmp <- rep(",", times=length(dim(arr360)))
                    tmp[londimind] <- "ge180_and_lt360_inds"
                    tmp <- paste(tmp, collapse="")
                    cmd1 <- paste0("arr360[", tmp, "]")
                    verbose[[length(verbose)+1]] <- ge180_and_lt360_inds
                }
                if (length(ge360_inds) > 0) {
                    tmp <- rep(",", times=length(dim(arr360)))
                    tmp[londimind] <- "ge360_inds"
                    tmp <- paste(tmp, collapse="")
                    cmd2 <- paste0("arr360[", tmp, "]")
                    verbose[[length(verbose)+1]] <- ge360_inds
                }
                if (length(ge0_and_lt180_inds) > 0) {
                    tmp <- rep(",", times=length(dim(arr360)))
                    tmp[londimind] <- "ge0_and_lt180_inds"
                    tmp <- paste(tmp, collapse="")
                    cmd3 <- paste0("arr360[", tmp, "]")
                    verbose[[length(verbose)+1]] <- ge0_and_lt180_inds
                }
                if (!is.na(cmd1)) cmd <- paste0(cmd, cmd1, ", ")
                if (!is.na(cmd2)) cmd <- paste0(cmd, cmd2, ", ")
                if (!is.na(cmd3)) cmd <- paste0(cmd, cmd3, ", ")
                cmd <- paste0(cmd, "along=", londimind, ")")
                message("run `", cmd, "`")
                if (vi == 1) {
                    library(abind)
                    for (i in seq_along(verbose)) {
                        if (!is.null(verbose[[i]])) {
                            message(length(lon360[verbose[[i]]]), " lons ",
                                    paste(head(lon360[verbose[[i]]]), collapse=","), ",...,",
                                    paste(tail(lon360[verbose[[i]]]), collapse=","),
                                    " (inds ", paste(head(verbose[[i]]), collapse=","), ",...,",
                                    paste(tail(verbose[[i]]), collapse=","), ")")
                        }
                    } # for i lon chunks
                } # if vi == 1
                eval(parse(text=cmd))
                dimnames(data180[[vi]]) <- NULL
            } # for vi nc_varname
            ret$data180 <- data180
        } # if lon180 == lon360 or not
    } # if !is.null(data)

    # save converted data180 as nc file
    if (!missing(nc_file)) {
        message("save `nc_out` = \"", nc_out, "\" ...")
        ncdims <- nc$dim
        ncdims[[lonind]]$vals <- lon180
        ncvars <- nc$var # save at least all input variables
        if (!is.null(data360)) {
            for (vi in seq_along(data360)) { # replace old 360 with new 180 lon vals
                varind <- attributes(data360[[vi]])$varind
                ncvars[[varind]]$dim[[londimind]]$vals <- lon180
            }
        }

        # put variables to nc
        outnc <- ncdf4::nc_create(filename=nc_out, force_v4=T, vars=ncvars)
        for (vi in seq_along(ncvars)) { # for all vars of input file
            if (!is.null(data360) && any(names(ncvars)[vi] == names(data360))) { # save converted data
                message("variable ", names(ncvars)[vi], ": save converted values")
                ind <- which(names(ncvars)[vi] == names(data360))
                ncdf4::ncvar_put(nc=outnc, varid=ncvars[[vi]], vals=data180[[ind]])
            } else { # keep all other untouched
                message("variable ", names(ncvars)[vi], ": save original values")
                ncdf4::ncvar_put(nc=outnc, varid=ncvars[[vi]], vals=ncdf4::ncvar_get(nc, names(ncvars)[vi]))
            }
        }

        # copy all variable/global attributes from input
        for (vi in seq_along(ncvars)) {
            atts <- ncdf4::ncatt_get(nc, names(ncvars)[vi])
            if (length(atts) > 0) {
                for (i in seq_along(atts)) {
                    #message(names(atts)[i])
                    if (names(atts)[i] == "_FillValue") {
                        # Error in ncatt_put, while writing attribute _FillValue with value 1.00000002004088e+20
                        # was already set earlier
                    } else {
                        ncdf4::ncatt_put(outnc, names(ncvars)[vi], names(atts)[i], atts[[i]])
                    }
                }
            }
        }
        global_atts <- ncdf4::ncatt_get(nc, 0)
        if (length(global_atts) > 0) {
            for (i in seq_along(global_atts)) {
                ncdf4::ncatt_put(outnc, 0, names(global_atts)[i], global_atts[[i]])
            }
        }
        ncdf4::nc_close(outnc)

        # select correct grid
        cmd <- paste0("cdo selgrid,2 ", nc_out, " ",
                      dirname(nc_out), "/", basename(nc_out), ".tmp && ",
                      "mv ", dirname(nc_out), "/", basename(nc_out), ".tmp ", nc_out)
        message("run `", cmd, "` ...")
        system(cmd)

    # return converted data180
    } else {
        return(ret)
    }
} # convert_lon_360_to_180

# cumsum that ignores NA values
mycumsum <- function(x) {
    if (F) x <- c(1:5, NA, 1:2)
    base::cumsum(base::ifelse(base::is.na(x), 0, x)) + x*0
}

# running mean
myma <- function(x, order, verbose=F, ...) {
    if (verbose) {
        message("yields the same result as\n,
                forecast::ma(x, order=order, centre=ifelse(order %% 2 == 0, F, T))\n
                monthly ts --> order=36 --> 3a ma\n
                daily   ts --> order=\n")
    }
    y <- stats::filter(x, filter=rep(1/order, times=order))
}

# centered running mean of odd width n whose window is truncated at both ends (no NA at start/end)
# = zoo::rollapply(x, width=n, FUN=mean, na.rm=na.rm, align="center", partial=T), but much faster
# (data.table::frollmean(adaptive=T) only works with align="right")
# start: mean(x[1:(i+h)]); interior: mean(x[(i-h):(i+h)]); end: mean(x[(i-h):N]); h = (n-1)/2
# matrix: applied column-wise (time = 1st dim)
froll_center_partial <- function(x, n, na.rm=T) {
    if (is.null(x)) return(NULL)
    if (length(n) != 1 || n < 1 || n %% 2 != 1) stop("`n` = ", paste(n, collapse=", "), " must be one odd number")
    if (!is.null(dim(x)) && length(dim(x)) > 2) stop("implement")
    X <- if (!is.null(dim(x)) && length(dim(x)) == 2) x else matrix(as.vector(x), ncol=1)
    y <- .froll_center_partial_mat(X, n=n, na.rm=na.rm)
    .froll_restore_shape(y, x)
} # froll_center_partial

# internal: froll_center_partial of all columns of matrix X (time = rows) with only 3 data.table::frollmean calls
# (frollmean of a list of vectors runs all columns in one call; avoids the per-call overhead of apply())
.froll_center_partial_mat <- function(X, n, na.rm=T) {
    N <- nrow(X); K <- ncol(X); h <- (n - 1) / 2
    if (N == 0 || K == 0) return(X)
    # thread start-up dominates for these small problems (e.g. 1000 x 1: 4.8 ms with 128 threads vs 0.5 ms with 8)
    nthreads_old <- data.table::getDTthreads()
    if (nthreads_old > 8) {
        data.table::setDTthreads(8)
        on.exit(data.table::setDTthreads(nthreads_old), add=T)
    }
    cols <- lapply(seq_len(K), function(k) X[,k])
    y <- matrix(unlist(data.table::frollmean(cols, n=n, align="center", na.rm=na.rm)), nrow=N) # interior; NA at h first/last
    if (h > 0) {
        nadapt <- pmin(seq_len(N), n) # 1, 2, ..., n, n, ...
        fwd <- matrix(unlist(data.table::frollmean(cols, n=nadapt, align="right", adaptive=T, na.rm=na.rm)), nrow=N) # fwd[j,] = mean(X[max(1,j-n+1):j,])
        bwd <- matrix(unlist(data.table::frollmean(lapply(cols, rev), n=nadapt, align="right", adaptive=T, na.rm=na.rm)), nrow=N)[N:1,,drop=F] # bwd[k,] = mean(X[k:min(N,k+n-1),])
        i <- seq_len(min(h, N))
        y[i,] <- fwd[pmin(i + h, N),,drop=F] # start
        i <- seq(max(1, N - h + 1), N)
        y[i,] <- bwd[pmax(i - h, 1),,drop=F] # end
    }
    y
} # .froll_center_partial_mat

# internal: give result matrix y (time x columns) the shape of the input x (vector, 1d array or matrix)
.froll_restore_shape <- function(y, x) {
    if (!is.null(dim(x)) && length(dim(x)) == 2) {
        dimnames(y) <- dimnames(x)
        return(y)
    }
    y <- as.vector(y)
    if (!is.null(dim(x))) y <- array(y, dim=dim(x), dimnames=dimnames(x)) # keep 1d array
    y
} # .froll_restore_shape

# centered local linear regression (1st order loess/savitzky-golay) over the truncated window max(1,i-h):min(N,i+h), evaluated at i:
# y[i] = mean(x) + b * (t[i] - mean(t)) with b = cov(t, x)/var(t) in the window; h = (n-1)/2
# - interior with symmetric window (and no NA): mean(t) = t[i] --> y = centered mean = froll_center_partial
# - start/end (one-sided window): the slope corrects the trend bias of the one-sided mean
# - window means of x, t, x*t, t^2 (same valid (non-NA) set) of all columns in one .froll_center_partial_mat() call
# - needs odd n; matrix: applied column-wise (time = 1st dim)
# - check: = coef(lm(x[w] ~ t[w])) %*% c(1, t[i]) per window w (incl. NA)
froll_center_partial_linear <- function(x, n, na.rm=T) {
    if (is.null(x)) return(NULL)
    if (length(n) != 1 || n < 1 || n %% 2 != 1) stop("`n` = ", paste(n, collapse=", "), " must be one odd number")
    if (!is.null(dim(x)) && length(dim(x)) > 2) stop("implement")
    X <- if (!is.null(dim(x)) && length(dim(x)) == 2) unname(x) else matrix(as.vector(x), ncol=1)
    N <- nrow(X); K <- ncol(X)
    tfull <- seq_len(N) - (N + 1)/2 # centered index to limit cancellation in t^2
    Tm <- matrix(tfull, nrow=N, ncol=K)
    Tm[is.na(X)] <- NA # same valid set for all window means
    M <- .froll_center_partial_mat(cbind(X, Tm, X*Tm, Tm^2), n=n, na.rm=na.rm)
    ik <- seq_len(K)
    mx <- M[,ik,drop=F]; mt <- M[,K+ik,drop=F]; mxt <- M[,2*K+ik,drop=F]; mtt <- M[,3*K+ik,drop=F]
    vart <- mtt - mt^2
    b <- (mxt - mx*mt) / vart
    b[!is.finite(b) | vart <= .Machine$double.eps * pmax(1, mtt)] <- 0 # window with < 2 valid values: no slope
    y <- mx + b * (tfull - mt) # tfull recycled along rows
    .froll_restore_shape(y, x)
} # froll_center_partial_linear

# standard deviation = sqrt(variance)
# variance = standard deviation^2
mysd <- function(x) {
    sqrt(sum((x - mean(x))^2) / length(x))
}
mysd1 <- function(x) { # = stats::sd
    sqrt(sum((x - mean(x))^2) / (length(x) - 1))
}

# Get the proportion variation explained. See this website for more details: http://goo.gl/jte8X
# http://www.gettinggeneticsdone.com/2011/08/sync-your-rprofile-across-multiple-r.html
get_rsq <- function(actual, predicted) {
    # "goodness of fit" =
    # "coefficient of determination" =
    # "fraction of variance explained by the model" =
    # "Multiple R-squared:"-result of lm()
    1-sum((predicted-actual)^2)/sum((actual-mean(actual))^2)
}

get_rmsq <- function(actual, predicted) {
    sqrt(mean((actual - predicted)^2, na.rm=T))
}

# get p-value of linear model; from 3.2.1 of faraways book
get_pval <- function(model) {

    # lm calculation: https://madrury.github.io/jekyll/update/statistics/2016/07/20/lm-in-R.html
    # 1: lm() calls lm.fit()
    # 2: from lm.fit(): z <- .Call(C_Cdqrls, x, y, tol, FALSE)
    #                   coef <- z$coefficients
    # 3: C_Cdqrls is defined in src/library/stats/src/lm.c:
    #        SEXP Cdqrls(SEXP x, SEXP y, SEXP tol, SEXP chk)
    #            F77_CALL(dqrls)(REAL(qr), &n, &p, REAL(y), &ny, &rtol,
    #                            REAL(coefficients), REAL(residuals), REAL(effects),
    #                            &rank, INTEGER(pivot), REAL(qraux), work);
    # 4: fortrans dqrls is defined src/appl/dqrls.f:
    #        subroutine dqrls(x,n,p,y,ny,tol,b,rsd,qty,k,jpvt,qraux,work)
    #            call dqrdc2(x,n,n,p,tol,k,qraux,jpvt,work)
    # 5: fortrans dqrdc2 is defined src/appl/dqrdc2.f:
    #        subroutine dqrdc2(x,ldx,n,p,tol,k,qraux,jpvt,work)
    #        --> linpack's subroutine dqrdc: https://www.netlib.org/linpack/dqrdc.f

    if (F) { # run lm example
        if (F) {
            ctl <- c(4.17,5.58,5.18,6.11,4.50,4.61,5.17,4.53,5.33,5.14)
            trt <- c(4.81,4.17,4.41,3.59,5.87,3.83,6.03,4.89,4.32,4.69)
            group <- gl(2, 10, 20, labels = c("Ctl","Trt"))
            weight <- c(ctl, trt)
            model <- lm(weight ~ group)
            predictors <- as.matrix(cbind(1, group))
        } else if (T) {
            library(faraway)
            data(gala)
            model <- lm(Species ~ Area + Elevation + Nearest + Scruz + Adjacent, data=gala)
            predictors <- as.matrix(cbind(1, gala[,-c(1, 2)]))
        }
        rss <- sum(model$residuals^2) # residual standard error
        resvar <- rss/model$df.residual # df.residual =? n - npredictors
        se <- summary(model)$coefficients[,2]
        # summary of lm:
        # `summary(model)` calls `summary.lm(model)`
        if (F) { # get "std. error", se, of the parameters:
            if (F) { # from summary.lm:
                Qr <- model$qr # actually: stats:::qr.lm(model)
                p1 <- seq_len(model$rank) # 1:rank of the fitted linear model (rank =? number of predictors)
                R <- chol2inv(Qr$qr[p1, p1, drop = FALSE])
                se <- sqrt(diag(R) * resvar) # this is the standard error of the estimated coefficients/parameters
            } else if (F) { # or
                var_cov_mat <- vcov(model) # variance-covariance matrix = model$qr
                se <- sqrt(diag(var_cov_mat))
            } else if (F) { # or
                xtxi <- solve(t(predictors) %*% predictors)
                se <- sqrt(diag(xtxi))*sqrt(resvar)
            }
        }
    } # run lm example

    if (class(lm) != "lm") stop("input must be of class \"lm\"")
    lms <- summary(lm)

    # from ?lm.summary:
    # fstatistic: (for models including non-intercept terms) a 3-vector with
    #             the value of the F-statistic with its numerator and
    #             denominator degrees of freedom.

    # coefficient of determination r2
    #r_adj_lm.summary <- 1 - (1 - lms$r.squared) * ((n - df.int)/rdf)

    # correlation r = sqrt(r2)

    # pval
    # model[[1]] and model[[2..]] are predictant y and predictor(s) x1, ..., respectively
    yss <- sum((lm$model[[1]] - mean(lm$model[[1]]))^2) # sum of squares corrected for the mean
    rss <- sum(lm$res^2) # residual sum of squares
    n_pred <- lm$rank - 1 # = lms$fstatistic[2] 'numdf' --> numerator dof
    n_df <- lm$df.residual # = lms$fstatistic[3] 'dendf' --> denumerator dof
    Fstatistic <- (yss - rss)/n_pred/(rss/n_df) # the larger Fstatistic the more likely the null-hypothesis gets rejected (= significant result)
                                                # --> gets smaller with increasing n_pred (=1 in the default case `lm(y ~ x)`)
                                                # --> gets larger with increasing n_df
                                                # = lms$fstatistic[1]
    pval <- 1 - stats::pf(q=Fstatistic, df1=n_pred, df2=n_df) # distribution function of F-distribution (q: quantiles; df1, df2: degrees of freedom)
                                                              # --> pf() gets larger with larger Fstatistic
                                                              # --> pval = 1 - pf() gets smaller with larger Fstatistic
                                                              # = stats::pf(lms$fstatistic[1], lms$fstatistic[2], lms$fstatistic[3], lower.tail=F)
    return(list(yss=yss, rss=rss, n_pred=n_pred, n_df=n_df, Fstatistic=Fstatistic, pval=pval))
} # get_pval

# test time series for normality
is_normal <- function(x, significance=0.05, verbose=T) {
    if (missing(x)) x <- stats::rnorm(30)
    if (!is.numeric(x)) stop("`x` must be numeric")
    if (!is.vector(x)) stop("`x` must be vector")
    if (!is.numeric(significance)) stop("`significance` must be numeric")
    if (!is.vector(significance)) stop("`significance` must be vector")
    if (length(significance) != 1) stop("length of `significance` must be 1")

    res <- rep(T, times=2) # default: distribution of x is not significantly different from normal distribution

    # 1. shapiro
    st <- stats::shapiro.test(x)
    if (verbose) {
        message("p-value of \"", st$method, "\" of time series of length ", length(x), " is ", st$p.value, "\n",
                "--> ", st$p.value, " ", ifelse(st$p.value > significance, ">", "<="), " ", significance,
                " --> x distribution is ", ifelse(st$p.value > significance, "not ", ""),
                "significantly different from normal distribution")
    }
    if (st$p.value <= significance) res[1] <- F
    names(res)[1] <- "shapiro"

    # 2. Kolmogorov-Smirnov (K-S)
    ks <- stats::ks.test(x=x, y="pnorm", mean=mean(x), sd=sd(x))
    if (verbose) {
        message("p-value of \"", ks$method, "\" of time series of length ", length(x), " is ", ks$p.value, "\n",
                "--> ", ks$p.value, " ", ifelse(ks$p.value > significance, ">", "<="), " ", significance,
                " --> x distribution is ", ifelse(ks$p.value > significance, "not ", ""),
                "significantly different from normal distribution")
    }
    if (ks$p.value <= significance) res[2] <- F
    names(res)[1] <- "kolmogorov-smirnov"

    crit <- paste0(format(c(st$p.value, ks$p.value), digits=3), " > ", significance)
    inds <- which(!res)
    if (length(inds) > 0) crit[inds] <- paste0(format(c(st$p.value, ks$p.value)[inds], digits=3), " <= ", significance)
    attributes(res) <- list(method=c(st$method, ks$method),
                            p.value=c(st$p.value, ks$p.value),
                            crit=crit)
    return(res)
} # is_normal

# test data for equality
are_equal <- function(x, y, significance=0.05, verbose=T) {
    if (missing(x)) x <- stats::rnorm(30)
    if (missing(y)) y <- stats::rnorm(30)
    if (!is.numeric(x)) stop("`x` must be numeric")
    if (!is.numeric(y)) stop("`y` must be numeric")
    if (!is.vector(x)) stop("`x` must be vector")
    if (!is.vector(y)) stop("`y` must be vector")
    if (!is.numeric(significance)) stop("`significance` must be numeric")
    if (!is.vector(significance)) stop("`significance` must be vector")
    if (length(significance) != 1) stop("length of `significance` must be 1")

    res <- rep(T, times=2) # default: x and y are equal

    # 1. t-test
    ttest <- stats::t.test(x, y)
    if (verbose) {
        message("p-value of \"", ttest$method, "\" of stats::t.test() is ", ttest$p.value, "\n",
                "--> ", ttest$p.value, " ", ifelse(ttest$p.value > significance, ">", "<="), " ", significance,
                " --> x and y are ", ifelse(ttest$p.value > significance, "not ", ""),
                "significantly different")
    }
    if (ttest$p.value <= significance) res[1] <- F
    names(res)[1] <- "t-test"

    # 2. wilcox
    wilcox <- stats::wilcox.test(x, y)
    if (verbose) {
        message("p-value of \"", wilcox$method, "\" of stats::wilcox.test() is ", wilcox$p.value, "\n",
                "--> ", wilcox$p.value, " ", ifelse(wilcox$p.value > significance, ">", "<="), " ", significance,
                " --> x and y are ", ifelse(wilcox$p.value > significance, "not ", ""),
                "significantly different")
    }
    if (wilcox$p.value <= significance) res[2] <- F
    names(res)[1] <- "wilcox"

    crit <- paste0(format(c(ttest$p.value, wilcox$p.value), digits=3), " > ", significance)
    inds <- which(!res)
    if (length(inds) > 0) crit[inds] <- paste0(format(c(ttest$p.value, wilcox$p.value)[inds], digits=3), " <= ", significance)
    attributes(res) <- list(method=c(ttest$method, wilcox$method),
                            p.value=c(ttest$p.value, wilcox$p.value),
                            crit=crit)
    return(res)
} # are_equal

# effective sample size
# thiebaux and zwiers 1984:
# > ?
# zwiers and von storch 1995: (after their eq. 2):
# > In this example, and in many applications in climate
#   research, the assumption that the observations are sta-
#   tistically independent is not satisfied. Consequently,
#   the Students's t-test tends to reject that null hgypothesis
#   on weaker evidence than is implied by the significance
#   level² that is specified for the test. Consequently, the
#   Student's t-test will reject the null hypothesis more fre-
#   quently than expected when the null hypothesis is true.
# hannachi et al. 2007 (after their eq. 18):
# > The effective sample
#   size of a time series of length n involves in general
#   the autocorrelation structure of the series. For example,
#   the sum of the autocorrelation function, 1 + 2 k≥1 ρ(k),
#   provides a measure of the decorrelation time, and an
#   estimate of n_eff is given by (Thiébaux and Zwiers, 1984);
# n_eff = thiebaux and zwiers 1984 eq. 2.1
#       = zwiers and von storch 1995 eq. 4
#       = hannachi et al. 2007 after their eq. 18
#       = n * ( 1 + 2 * sum_{k=1}^{n-1} (1-k/n) * rho(k) )^{-1}
# method="sum": sum is truncated at the first lag with rho(k) <= 0, since the sample acf
#               up to lag n-1 sums to -1/2 for a demeaned series and is very noisy at high lags
# method="ar1": n_eff = n * (1 - rho(1)) / (1 + rho(1)) (e.g. santer et al. 2000 eq. 6);
#               rho(1) < 0 is set to 0, i.e. n_eff <= n
# for trend significance, apply to the residuals of the trend fit, not to the raw series
# NA are allowed (e.g. gap years); n is the number of non-NA values
n_eff <- function(ts, method="sum") {
    if (missing(ts)) ts <- stats::rnorm(n=100, mean=0, sd=1) # random normal distributed
    if (!is.null(dim(ts))) stop("ts must be vector")
    if (!any(method == c("sum", "ar1"))) stop("`method` must be \"sum\" or \"ar1\"")
    n <- length(which(!is.na(ts)))
    rho <- stats::acf(ts, lag.max=length(ts)-1, plot=F, na.action=stats::na.pass) # autocorrelation rho
    rho <- rho$acf[-1] # drop lag 0
    if (method == "ar1") {
        # correlation of consecutive non-NA pairs; stats::acf with na.pass is unstable for gappy series
        pairs_ok <- which(!is.na(ts[-1]) & !is.na(ts[-length(ts)]))
        rho1 <- NA
        if (length(pairs_ok) > 2) rho1 <- stats::cor(ts[-length(ts)][pairs_ok], ts[-1][pairs_ok])
        rho1 <- max(rho1, 0, na.rm=T)
        return(n*(1 - rho1)/(1 + rho1))
    }
    k <- which(!(rho > 0))[1] - 1 # last lag before first rho(k) <= 0
    if (is.na(k)) k <- length(rho)
    if (k == 0) return(n)
    fac <- 1 - seq_len(k)/length(ts)
    n*(1 + 2 * sum(fac*rho[seq_len(k)]))^-1 # n_eff
} # n_eff function

# eigenvalue and -vector uncertainty after north et al. 1982
# --> formulated as in hannachi et al. 2007: eigenval.err = eigenval * sqrt(2/n_eff)
# n_eff is the effective number of independent time samples of the data the eofs were computed from:
#   n:  provide n_eff (or the number of time steps if they are independent) directly, or
#   ts: time series vector or matrix (time x series, e.g. the pcs) to estimate n_eff from via
#       n_eff(..., method=method); for a matrix the smallest n_eff of all columns is used (conservative)
north_etal_1982_rule <- function(eigenval, n=NULL, ts=NULL, method="ar1", eigenvec=NULL) {
    if (missing(eigenval)) stop("must provide eigenval")
    if (is.null(n) && is.null(ts)) stop("provide either `n` or `ts` to get the effective sample size")
    if (!is.null(n) && !is.null(ts)) stop("provide either `n` or `ts`, not both")
    if (!is.null(n)) {
        neff <- n
    } else {
        if (is.null(dim(ts))) ts <- as.matrix(ts)
        neff <- min(apply(ts, 2, n_eff, method=method))
    }
    eigenval.err <- eigenval * sqrt(2/neff)
    # rest from sinkr::northTest
    upper.lim <- eigenval + eigenval.err
    lower.lim <- eigenval - eigenval.err
    sig <- rep(1, length(eigenval))
    for (i in seq(sig)) {
        if ((i - 1) %in% seq(sig)) {
            if (upper.lim[i] > lower.lim[i - 1])
                sig[i] <- 0
        }
        if ((i + 1) %in% seq(sig)) {
            if (lower.lim[i] < upper.lim[i + 1])
                sig[i] <- 0
        }
    }
    result <- list(eigenval = eigenval, eigenval.err = eigenval.err, n_eff = neff,
        upper.lim = upper.lim, lower.lim = lower.lim, sig = sig,
        n.sig = if (any(sig == 0)) min(which(sig == 0)) - 1 else length(sig))
    if (!missing(eigenvec)) { # calc uncerstaintied of eigenvectors
        # todo
    }
    result
} # north_etal_1982_rule function

# detrend ts
detrend <- function(y=rnorm(10)) {
    okinds <- !is.na(y)
    if (length(okinds) < 3) stop("need at least 3 non-NA points")
    x <- seq_along(okinds)
    tr <- stats::lm(y[okinds] ~ x)
    y[okinds] - tr$fitted.values # todo: mask !okinds
} # detrend

# model resolutions
nx_ny_to_km <- function(nx, ny) {
    # from introduction of boucher et al. 2020: https://agupubs.onlinelibrary.wiley.com/doi/abs/10.1029/2019MS002010
    Rearth <- 6371 # km
    sqrt(4*pi*Rearth^2/(nx*ny)) # km
}

# convert velocities with units package
speeds <- function(x=1, unit="cm/s") {
    library(units) # valid_udunits()
    x <- set_units(x=x, value=unit, mode="standard")
    lengths <- c("0.1mm", "mm", "cm", "10cm", "m", "10m", "100m", "km", "3km", "10km", "100km", "1000km")
    times <- c("s", "min", "h", "day", "month", "year", "kyear", "Myear")
    vec <- as.vector(outer(lengths, times, paste, sep="/"))
    for (i in seq_along(vec)) vec[i] <- set_units(x, value=vec[i], mode="standard")
    mat <- matrix(as.numeric(vec), nrow=length(lengths))
    rownames(mat) <- lengths; colnames(mat) <- times
    oo <- getOption("scipen") # oldoption
    options("scipen"=100); message("scipen=", getOption("scipen"))
    print(mat)
    options("scipen"=oo); message("scipen=", getOption("scipen"))
    invisible(mat)
} # speeds function

# convert masses with units package
masses <- function(x=1, unit="g") {
    library(units) # valid_udunits()
    x <- units::set_units(x=x, value=unit, mode="standard")
    # kiloton -> U.S. short tons -> 907,184.7 kg
    # kilotonne ->  metric tons -> 1,000,000 kg
    units <- data.frame(unit=c("g", "kg", "t", "kilotonne", "Mt",               "Gt",                                    "Tg",                                     "Pg",      "Tt"),
                        note=c("",  "",   "",  "",          "mega 6 (million)", "giga 9 (billion short, milliard long)", "tera 12 (trillion short, billion long)", "peta 15", "tera 12"))
    vals_char <- units$unit # result stays character
    for (i in seq_along(vals_char)) vals_char[i] <- units::set_units(x, value=units$unit[i], mode="standard")
    vals <- as.numeric(vals_char)
    df <- data.frame(val=vals, vals_char=vals_char, unit=units$unit, note=units$note, stringsAsFactors=F)
    print(df, width=300)
    invisible(df)
} # masses function

# convert freshwater units
#      rho_fw = 1e3 kg m-3
# --> mass_fw = rho_fw * vol = 1e3 kg m-3 * 1 m3 = 1e3 kg
#          Sv = 1e6 m3 s-1
kgFW_m2_s1_to_mFW_s1 <- function(kgFW_m2_s1) {
    kgFW_m2_s1 / 1e3 # kg m-2 --> m-1
}
kgFW_m2_s1_to_GtFW_yr1 <- function(kgFW_m2_s1) {
    Aearth <- 5.100656e14 # m2
    kgFW_m2_s1 * Aearth / 1e12 * (365.25*86400) # m-2 -> fldint; kg -> Gt; s-1 -> yr-1
}
kgFW_s1_to_GtFW_yr1 <- function(kgFW_s1) {
    kgFW_s1 / 1e12 * (365.25*86400) # kg -> Gt; s-1 -> yr-1
}
GtFW_yr1_to_kgFW_m2_s1 <- function(GtFW_yr1=31557.6) { # 1 Sv
    Aearth <- 5.100656e14 # m2
    GtFW_yr1 / Aearth * 1e12 / (365.25*86400) # global -> m-2; Gt -> kg; yr-1 -> s-1
}
GtFW_yr1_to_kgFW_s1 <- function(GtFW_yr1=31557.6) {
    GtFW_yr1 * 1e12 / (365.25*86400) # Gt -> kg; yr-1 -> s-1
} # gtFW_yr1_to_kgFW_s1
km3_yr1_to_m3_s1 <- function(km3_yr1) {
    km3_s1 * 1e9 / 365.25 / 86400 # (km)3 -> m3; yr-1 -> s-1
}
SvFW_to_GtFW_yr1 <- function(SvFW=NULL, GtFW_yr1=NULL, ndpy=365.25, verbose=T) {
    if (is.null(SvFW) && is.null(GtFW_yr1)) stop("one of `SvFW` or `GtFW_yr1` must be numeric")
    fac_m3_s1 <- 1e9*1e3/(ndpy*86400*1e3) # 1e9 from giga; 1e3 from t
    # 1 yr = 360    days:         31104   m3 s-1
    # approximation used by some: 31500   m3 s-1
    # 1 yr = 365    days:         31536   m3 s-1
    # approximation used by some: 31540   m3 s-1
    # 1 yr = 365.25 days:         31557.6 m3 s-1
    # 1 yr = 366    days:         31622.4 m3 s-1
    if (verbose) {
        message("rho_freshwater = 1e3 kg m-3\n",
                "ndpy = ", ndpy, "\n",
                "--> volume_freshwater = mass_freshwater/rho_freshwater = 1 kg / (1e3 kg m-3) = 1/1e3 m3\n",
                "    Gt freshwater   1e9 * 1e3 kg freshwater   1e9 * 1e3        m3\n",
                "    ------------- = ----------------------- = -------------------- = ", fac_m3_s1, " m3 s-1\n",
                "    yr              ", ndpy, " * 86400 s          ", ndpy, " * 86400 s 1e3\n",
                "<=> m3 s-1 = 1/", fac_m3_s1, " Gt yr-1 = ", 1/fac_m3_s1, " Gt yr-1\n",
                "--> Sv = 1e6 m3 s-1 = 1e6/", fac_m3_s1, " Gt yr-1 = ", 1e6/fac_m3_s1, " Gt yr-1")
    }
    if (is.null(GtFW_yr1)) {
        res <- SvFW * 1e6 / fac_m3_s1
        attributes(res) <- list("units"="Gt freshwater yr-1")
    } else if (is.null(SvFW)) {
        res <- GtFW_yr1 / 1e6 * fac_m3_s1
        attributes(res) <- list("units"="Sv freshwater")
    }
    return(res)
} # SvFW_to_GtFW_yr1

Pa_to_atm <- function(Pa) {
    Pa / 101325
}
atm_to_Pa <- function(atm) {
    atm * 101325
}

# convert carbon units
# Gt = Pg
# 1 mole C = 1 mole CO2; 1 mole = 6.02214076 * 1e23 particles
# 1 mole C = 12.0107 g C
# --> convert mole C to g C: *12.0107
# 1 mole CO2 = 44.0095 g CO2
# --> convert mole CO2 to g CO2: *44.0095
# --> 12.0107 g C = 44.0095         g CO2
# <=>       1 g C = 44.0095/12.0107 g CO2
# <=>       1 g C = 3.664191        g CO2
# --> convert g C   to g CO2: *3.664191 (or /0.272912)
# --> convert g CO2 to g C  : /3.664191 (or *0.272912)
C_to_CO2 <- function(C) {
    C * 3.664191
}
CO2_to_C <- function(CO2) {
    CO2 * 0.272912
}
CO2ppm_to_kgCO2 <- function(CO2ppm) {
    # 2.124 from Tab. 1 from Friedlingstein et al. 2023
    CO2ppm * 2.124 * 1e12 / 0.272912 # ppm --> PgC; Pg -> kg; kgC -> kgCO2
}
CO2ppm_to_kgCO2_kg <- function(CO2ppm) {
    # volume mixing ratio in ppm -> mass mixing ratio in kg kg-1
    molar_mass_co2_g_mol <- 44.0095 # g mol-1
    molar_mass_dry_air_g_mol <- 28.9652 # g mol-1
    CO2ppm / 1e6 * molar_mass_co2_g_mol/molar_mass_dry_air_g_mol # 1.519392
}
gC_s1_to_PgC_yr1 <- function(gC_s1) {
    gC_s1 * 365.25*86400 / 1e15 # s-1 --> yr-1; g --> Pg
}
gC_s1_to_PgCO2_yr1 <- function(gC_s1) {
    gC_s1 * 365.25*86400 * 3.664191 / 1e15 # s-1 --> yr-1; gC --> gCO2; g --> Pg
}
gC_to_kgC <- function(gC) {
    gC / 1e3 # g --> kg
}
kgC_d1_to_kgCO2_s1 <- function(kgC_d1) {
    kgC_d1 * 3.664191 / 86400 # C -> CO2; day-1 -> s-1
}
kgC_m2_s1_to_PgC_yr1 <- function(kgC_m2_s1) {
    Aearth <- 5.100656e14 # m2
    kgC_m2_s1 * Aearth * 365.25*86400 / 1e12 # m2 -> fldint; s-1 -> yr-1; kg -> Pg
}
kgC_s1_to_gC_yr1 <- function(kgC_s1) {
    kgC_s1 * 365.25*86400 * 1e3 # s-1 -> yr-1; kg -> g
}
kgC_s1_to_PgC_yr1 <- function(kgC_s1) {
    kgC_s1 * 365.25*86400 / 1e12 # s-1 -> yr-1; kg -> Pg
}
kgCO2_kg_to_CO2ppm <- function(kgCO2_kg) {
    # mass mixing ratio in kg kg-1 -> volume mixing ratio in ppm
    molar_mass_co2_g_mol <- 44.0095 # g mol-1
    molar_mass_dry_air_g_mol <- 28.9652 # g mol-1
    kgCO2_kg * 1e6 * molar_mass_dry_air_g_mol/molar_mass_co2_g_mol # 1e6 * 0.6581579 = 658157.9
}
kgCO2_m2_s1_to_PgC_yr1 <- function(kgCO2_m2_s1) {
    Aearth <- 5.100656e14 # m2
    kgCO2_m2_s1 * Aearth * 0.272912 * 365.25*86400 / 1e12 # m2 -> fldint; kgCO2 -> kgC; s-1 -> yr-1; kg -> Pg
}
kgCO2_m2_to_CO2ppm <- function(kgCO2_m2) {
    Aearth <- 5.100656e14 # m2
    kgCO2_m2 * Aearth * 0.272912 / 1e12 / 2.124 # m2 -> fldint; kgCO2 -> kgC; kg -> Pg ; PgC --> ppm
}
kgCO2_m2_to_PgC <- function(kgCO2_m2) {
    Aearth <- 5.100656e14 # m2
    kgCO2_m2 * Aearth * 0.272912 / 1e12 # m2 -> fldint; kgCO2 -> kgC; kg -> Pg
}
kgCO2_s1_to_gC_yr1 <- function(kgCO2_s1) {
    kgCO2_s1 * 365.25*86400 / 3.664191 * 1e3 # s-1 -> yr-1; kgCO2 -> kgC; kgC -> gC
}
kgCO2_s1_to_PgC_yr1 <- function(kgCO2_s1) {
    kgCO2_s1 * 0.272912 * 365.25*86400 / 1e12 # kgCO2 -> kgC; s-1 -> yr-1; kg -> Pg
}
kgCO2_to_CO2ppm <- function(kgCO2) {
    kgCO2 * 0.272912 / 1e12 / 2.124 # kgCO2 -> kgC; kg -> Pg ; PgC --> ppm
}
kgCO2_to_kgC <- function(kgCO2) {
    kgCO2 * 0.272912
}
kgCO2_to_PgC <- function(kgCO2) {
    kgCO2 * 0.272912 / 1e12 # kgCO2 -> kgC; kg -> Pg
}
mmolC_d1_to_gC_yr1 <- function(mmolC_d1) {
    mmolC_d1 / 1e3 * 12.0107 * 365.25 # mmolC --> molC; molC --> gC; d-1 --> yr-1
}
mmolC_d1_to_kgCO2_s1 <- function(mmolC_d1) {
    mmolC_d1 / 1e3 * 12.0107 * 3.664191 / 1e3 / 86400 # mmolC --> molC; molC --> gC; gC --> gCO2; gCO2 --> kgCO2; d-1 --> s-1
    # = 5.0936919957986123898e-10
}
mmolC_d1_to_mmol_s1 <- function(mmolC_d1) {
    mmolC_d1 / 86400 # d-1 --> s-1
}
mmolC_d1_to_PgC_yr1 <- function(mmolC_d1) {
    mmolC_d1 / 1e3 * 12.0107 / 1e15 * 365.25 # mmolC --> molC; molC --> gC; gC --> PgC; d-1 --> yr-1; -setunit,'PgC yr-1' -divc,1e3 -mulc,12.0107 -divc,1e15 -mulc,365.25
}
mmolC_m2_d1_to_gC_m2_s1 <- function(mmolC_m2_d1) {
    mmolC_m2_d1 / 1e3 * 12.0107 / 86400 # mmolC --> molC; molC --> gC; d-1 --> s-1
}
mmolC_to_kgC <- function(mmolC) {
    mmolC / 1e3 * 12.0107 / 1e3 # mmolC --> molC; molC --> gC; gC --> kgC
}
mmolC_to_kgCO2 <- function(mmolC) {
    mmolC / 1e3 * 12.0107 * 3.664191 / 1e3 # mmolC --> molC; molC --> gC; gC --> gCO2; gCO2 --> kgCO2
}
mmolC_to_PgC <- function(mmolC) {
    mmolC / 1e3 * 12.0107 / 1e15 # mmolC --> molC; molC --> gC; gC --> PgC
}
mmolCO2_s1_to_kgCO2_s1 <- function(mmolCO2_s1) {
    mmolCO2_s1 / 1e3 * 44.0095 / 1e3 # mmolCO2 --> molCO2; molCO2 --> gCO2; gCO2 --> kgCO2
}
mmolCO2_to_kgCO2 <- function(mmolCO2) {
    mmolCO2 / 1e3 * 44.0095 / 1e3 # mmolCO2 --> molCO2; molCO2 --> gCO2; gCO2 --> kgCO2
}
molC_m2_yr1_to_gC_m2_s1 <- function(molC_m2_yr1) {
    molC_m2_yr1 * 12.0107 / (365.25*86400) # molC --> gC; yr-1 --> s-1
}
molC_s1_to_kgC_yr1 <- function(molC_s1) {
    molC_s1 * 12.0107 * 365.25*86400 / 1e3 # molC --> gC; s-1 -> yr-1; g -> kg
}
molC_s1_to_PgC_yr1 <- function(molC_s1) {
    molC_s1 * 12.0107 * 365.25*86400 / 1e15 # molC --> gC; s-1 -> yr-1; g -> Pg
}
molC_to_gC <- function(molC) {
    molC * 12.0107 # molC --> gC
}
molC_to_kgC <- function(molC) {
    molC * 12.0107 / 1e3 # molC --> gC; gC --> kgC
}
molC_to_kgCO2 <- function(molC) {
    molC * 12.0107 * 3.664191 / 1e3 # molC --> gC; gC --> gCO2; gCO2 --> kgCO2
}
molC_to_PgC <- function(molC) {
    molC * 12.0107 / 1e15 # molC --> gC; g -> Pg
}
molC_yr1_to_gC_yr1 <- function(molC_yr1) {
    molC_yr1 * 12.0107 # molC --> gC
}
molCO2_m2_s1_to_PgC_yr1 <- function(molCO2_m2_s1) {
    Aearth <- 5.100656e14 # m2
    molCO2_m2_s1 * Aearth * 44.0095 * 0.272912 * 365.25*86400 / 1e15 # m2 -> fldint; molCO2 -> gCO2; gCO2 -> gC; s-1 -> yr-1; g -> Pg
}
molCO2_s1_to_PgC_yr1 <- function(molCO2_s1) {
    molCO2_s1 * 44.0095 * 0.272912 * 365.25*86400 / 1e15 # molCO2 -> gCO2; gCO2 -> gC; s-1 -> yr-1; g -> Pg
}
molCO2_to_kgC <- function(molCO2) {
    molCO2 * 44.0095 * 0.272912 / 1e3 # molCO2 -> gCO2; gCO2 -> gC; gC -> kgC
}
ppm_to_PgC <- function(ppm) {
    ppm * 2.124 # Tab.1 Friedlingstein et al. 2023; ref: Ballantyne et al. 2012
}
uatm_to_ppm <- function(uatm, p_atm=1, pH2O_atm=0.02) {
    # approximate surface pCO2 in uatm -> dry air mole fraction xCO2 in ppm
    # pCO2 = xCO2 * (p - pH2O); eq. C.2.4 in Zeebe and Wolf-Gladrow 2001 (p. 282)
    # defaults: sea level pressure and 100% humidity at about 18 deg C
    # --> pH2O is about 0.006 atm at 0 deg C and 0.04 atm at 30 deg C, i.e. up to +-2% error
    # --> pass local p_atm and pH2O_atm for better values; fugacity correction (~0.3%) neglected
    uatm / (p_atm - pH2O_atm)
}

# flux ctrl vs anomaly confusion
flux_signs <- function(convention="downward_negative") {

    fs <- c(-2, 2)
    dfs <- c(-1, -3, 1, 3)
    fs_all <- dfs_all <- fs_new_all <- rep(NA, times=length(fs)*length(dfs))
    cnt <- 0
    for (fi in seq_along(fs)) {
        for (ai in seq_along(dfs)) {
            cnt <- cnt + 1
            fs_all[cnt] <- fs[fi]
            dfs_all[cnt] <- dfs[ai]
            fs_new_all[cnt] <- fs[fi] + dfs[ai]
        } # for ai
    } # for fi
    fs_all_text <- rep("sink", times=length(fs_all))
    fs_all_text[which(fs_all >= 0)] <- "source"
    fs_new_all_text <- rep("sink", times=length(fs_new_all))
    fs_new_all_text[which(fs_new_all >= 0)] <- "source"
    dfs_text_all <- rep(NA, times=length(fs_new_all_text))
    for (i in seq_along(dfs_text_all)) {
        if (fs_all_text[i] == "sink" && fs_new_all_text[i] == "sink") {
            if (fs_new_all[i] < fs_all[i]) {
                dfs_text_all[i] <- "stronger sink"
            } else {
                dfs_text_all[i] <- "weaker sink"
            }
        } else if (fs_all_text[i] == "sink" && fs_new_all_text[i] == "source") {
            dfs_text_all[i] <- "from sink to source"
        } else if (fs_all_text[i] == "source" && fs_new_all_text[i] == "sink") {
            dfs_text_all[i] <- "from source to sink"
        } else if (fs_all_text[i] == "source" && fs_new_all_text[i] == "source") {
            if (fs_new_all[i] < fs_all[i]) {
                dfs_text_all[i] <- "weaker source"
            } else {
                dfs_text_all[i] <- "stronger source"
            }
        }
    } # for i
    df <- data.frame("F"=fs_all, "Ftext"=fs_all_text, "dF"=dfs_all, "Fnew"=fs_new_all, "Fnew_text"=fs_new_all_text, "dF_text"=dfs_text_all)
    print(df, width=300)

} # flux_sign

# calc enso from monthly anomaly data
calc_enso_from_mon_anom <- function(temp_anom) { # todo: from any time series

    message("temp anomaly time series:")
    cat(capture.output(str(temp_anom)), sep="\n")
    message("\nget enso based on temp anomaly threshold 0.4 °C for at least 6 months or longer ...")

    nino <- base::inverse.rle(base::within.list(rle(temp_anom > 0.4),
                                    expr={
                                        i1 <- values & (lengths >= 6)
                                        values[i1] <- seq_along(values[i1]) + 1 # +1 for excluding vals>0.4 but less than 6 months in next line
                                    }))
    if (any(nino == 1)) nino[nino == 1] <- 0
    if (any(nino == 0)) nino[nino == 0] <- NA
    nino <- nino - 1
    nino_vals <- na.omit(unique(nino))
    nino <- list(n=length(nino_vals), vals=nino_vals, nino=nino)

    nina <- inverse.rle(within.list(rle(temp_anom < -0.4),
                                    expr={
                                        i1 <- values & (lengths >= 6)
                                        values[i1] <- seq_along(values[i1]) + 1 # +1 for excluding vals<-0.4 but less than 6 months in next line
                                    }))
    if (any(nina == 1)) nina[nina == 1] <- 0
    if (any(nina == 0)) nina[nina == 0] <- NA
    nina <- nina - 1
    nina_vals <- na.omit(unique(nina))
    nina <- list(n=length(nina_vals), vals=nina_vals, nina=nina)

    message("\n--> ", nino$n, " el nino, ", nina$n, " la nina events")
    enso <- list(temp_anom=temp_anom, nino=nino, nina=nina)
    return(enso)

} # calc_enso_from_mon_anom

# check available datasets
mydata <- function(pkgname) {
    data <- utils::data()$result
    pkgs <- sort(unique(data[,"Package"]))
    message("there are ", nrow(data), " available data sets from ", length(pkgs), " loaded packages (not showing functions):")
    if (!missing(pkgname)) {
        ind <- match(pkgname, pkgs)
        if (is.na(ind)) {
            stop("provided `pkgname` = ", pkgname, " is not one of ", length(pkgs), " loaded packages that come with datasets:\n",
                 paste(pkgs, collapse=", "), "\n",
                 "--> run `library(", pkgname, ")` to load your wanted package")
        }
        pkgs <- pkgs[ind]
    }
    for (pkgi in seq_along(pkgs)) {
        pkgname <- pkgs[pkgi]
        inds <- which(data[,"Package"] == pkgname)
        if (F) { # problem: _descriptive_ dataset name `data[,"Item"]` = "BJsales.lead (BJsales)" cannot be used
                 #          --> use _programmatic_ name `ls("package:datasets")` --> "BJsales.lead"
            dnames <- data[inds,"Item"]
        } else if (T) { # workaround
            dnames <- base::ls(paste0("package:", pkgname))
        }
        if (length(dnames) == 0) {
            message("found zero data sets via calling `ls(package:", pkgname, ")`\n",
                    "--> use alternative bad option `data[,\"Item\"]` ...")
            dnames <- data[inds,"Item"]
        }
        for (di in seq_along(dnames)) {
            dname <- dnames[di] # problem: data set "processingLog<-" produces error due to "<-" --> escape by ``
            dtitle <- data[inds[di],"Title"]
            if (is.na(dtitle)) dtitle <- "<no title>"
            # check if dataset is already loaded by default when package is loaded or not
            if (!exists(dname)) {
                cmd <- paste0("utils::data(", dname, ")")
                eval(parse(text=cmd))
            }
            cmd <- paste0("class <- class(`", dname, "`)")
            eval(parse(text=cmd))
            if (any(!is.na(match(c("function",
                                   "standardGeneric", "nonstandardGenericFunction", "groupGenericFunction",
                                   "FortranRoutine", "NativeSymbolInfo"), class)))) { # do not print if dataset is a function
                #message("--> dataset of class ", class)
            } else {
                message("***************************************************************************\n",
                        "pkgi ", pkgi, "/", length(pkgs), ": ", pkgname,
                        ", di ", di, "/", length(dnames), ": ", dname, ": ", dtitle)
                cmd <- paste0("cat(capture.output(str(`", dname, "`)), sep=\"\n\")")
                #message("run `", cmd, "` ...")
                eval(parse(text=cmd))
            }
        } # for di
    } # for pkgi
} # mydata


# section 2 of 2: r and system stuff

# return currently running R executable
Rexe <- function() return(paste0(R.home(), "/bin/exec/R"))

tryCatch.W.E <- function(expr) { # from `demo(error.catching)`
    # usage:
    # tc <- tryCatch.W.E(expr=eval(parse(text=paste0("system(cmd, intern=T)"))))
    # if (!is.null(tc$warning)) ...
    W <- NULL
    w.handler <- function(w) { # warning handler
        W <<- w
        base::invokeRestart("muffleWarning")
    }
    list(value=base::withCallingHandlers(base::tryCatch(expr, error=function(e) e),
                                         warning=w.handler),
         warning=W)
} # tryCatch.W.E

# find open brackets (), [], {}-code blocks with a missing open or closed part
# from https://stat.ethz.ch/pipermail/r-help/2014-May/374864.html
find_open_brackets <- function(file) {
    if (!file.exists(file)) {
        stop("`file` = \"", file, "\" does not exist")
    }
    message("check `file` = \"", file, "\" ... ", appendLF=F)
    text <- readLines(file)
    src <- srcfile(file)
    status <- tryCatch(parse(text=text, srcfile=src),
                       error=function(e) e,
                       warning=function(w) w)
    if (typeof(status) != "expression") { # some warning/error
        message("\n", class(status)[1], ": ", conditionMessage(status)) # e.g. "unexpected 'else'" with line:col
        d <- getParseData(src)
        tokens_to_check <- c("'{'", "'}'", "'['", "']'", "'('", "')'")
        message("found some warning/error --> check ", length(tokens_to_check),
                " tokens for missing parents ...")
        for (i in seq_along(tokens_to_check)) {
            message("*****************************************************\n",
                    "token ", i, "/", length(tokens_to_check), ": \"",
                    tokens_to_check[i], "\" ... ", appendLF=F)
            inds <- which(d$token == tokens_to_check[i] & d$parent == 0)
            if (length(inds) > 0) {
                message("--> found ", length(inds), " missing parents:")
                print(d[inds,])
            } else {
                message("--> found zero missing parents")
            }
        }
    } else {
        message("no warning/error found")
    }
} # find_open_brackets

# will never understand this
checkfun <- function() {
    message("myfunctions.r: sys.parent() = ", sys.parent(),
            ", current frame sys.nframe() = ", sys.nframe())
    # copypaste/Rscript: pa0,fr0; checkfun(): pa0,fr1; source("file.r") = pa3,fr4
    f1 <- function() message("f1(): sys.parent() = ", sys.parent(),
                             ", current frame sys.nframe() = ", sys.nframe())
    f2 <- function() f1(); f3 <- function() f2()
    message("run f1"); f1() # copypaste/Rscript: pa0,fr1; checkfun() = pa1,fr2; source("file.r") = pa0,fr5
    message("run f2"); f2() # copypaste/Rscript: pa1,fr2; checkfun() = pa2,fr3; source("file.r") = pa5,fr6
    message("run f3"); f3() # copyüaste/Rscript: pa2,fr3; checkfun() = pa3,fr4; source("file.r") = pa6,fr7
    # --> test if run from file or as function:
    #if (sys.parent() == 3L && sys.nframe() == 4L) { # run `source(file.r")`
    #    me <- "file.r"
    #} else { # run `fun()`
    #    me <- normalizePath(getSrcFilename(fun, full.names=T))
    #}
    if (F) {
        message()
        message("sys.call() = ")
        print(sys.call())
        message("sys.calls() = ")
        print(sys.calls())
        message("sys.frame() = ")
        print(sys.frame())
        message("sys.nframe() = ")
        print(sys.nframe())
        message("sys.frames() = ")
        print(sys.frames())
        message("sys.function() = ")
        print(sys.function())
        message("sys.parent() = ")
        print(sys.parent())
        message("sys.parents() = ")
        print(sys.parents())
        message("parent.frame() = ")
        print(parent.frame())
        message("sys.status() = ")
        print(sys.status())
        message()
    } # F
} # checkfun

# return name of sourced file
# from https://stackoverflow.com/questions/1815606/determine-path-of-the-executing-script
thisFile <- function() {
    cmdArgs <- commandArgs(trailingOnly = FALSE)
    needle <- "--file="
    match <- grep(needle, cmdArgs)
    if (length(match) > 0) {
            # Rscript
            return(normalizePath(sub(needle, "", cmdArgs[match])))
    } else {
            # 'source'd via R console
            return(normalizePath(sys.frames()[[1]]$ofile))
    }
} # thisFile()

# get memory used by current r session
get_memory_used <- function(method="ps", verbose=F) {
    known_methods <- c("ps")
    if (is.na(match(method, known_methods))) {
        stop("`method` must be one of \"", paste(known_methods, collapse="\", \""), "\"")
    }
    pid <- Sys.getpid()
    if (method == "ps") {
        if (Sys.which("ps") == "") stop("program `ps` not found")
        cmd <- paste0("ps -o rss,vsz ", pid)
        if (verbose) message("run `", cmd, "` ...")
        mem <- system(cmd, intern = T)
        mem <- read.table(text=mem, header=T)
        mem <- unlist(mem) * 1024
        prettyMem <- sapply(mem, function(x) {
            class(x) <- "object_size"
            format(x, units = "auto")
        })
        mem <- data.frame(c("RSS physical", "VSZ virtual"), mem,
            prettyMem)
        names(mem) <- c(paste0("`", cmd, "`"), "Mem [B]", "PrettyMem")
        message("pid ", pid, " ", paste(paste0(mem[,1], ": ", mem[,3]), collapse=", "))
    }
    #return(mem)
} # get_memory_used()

# get memory free on current cpu
get_memory_free <- function(format=T) {
  gc()
  if (Sys.info()[["sysname"]] == "Windows") {
    memfree <- 1024^2 * (utils::memory.limit() - utils::memory.size())
  } else {
    # http://stackoverflow.com/a/6457769/6103040
    memfree <- 1024 * as.numeric(system("awk '/MemFree/ {print $2}' /proc/meminfo", intern = TRUE))
  }
  if (format) {
      format(structure(memfree, class="object_size"), units="auto")
  } else {
      memfree
  }
} # get_memory_free()

get_random_number <- function() {
    paste0(Sys.getpid(), "_", format(Sys.time(), "%s"))
}

# base::load cannot give a name for the new loaded data
# --> usage: `myname <- myload("file.RData")`
myload <- function(file_rdata) {
    if (missing(file_rdata)) stop("provide `file_rdata`")
    base::load(file_rdata)
    base::mget(ls()[ls() != "file_rdata"])
} # myload

# check if all elements of a list are identical
# https://stackoverflow.com/questions/4752275/test-for-equality-among-all-elements-of-a-single-vector
identical_list <- function(x) {
    if (length(x) == 1) {
        return(T)
    } else if (length(x) == 0) {
        return(F)
    } else {
        check <- vapply(1:(length(x)-1),
                    function(n) identical(x[[n]], x[[n+1]]),
                    logical(1))
        if (all(check)) T else F
    }
}

# irregular check from graphics::image()'s argument `useRaster` from graphics::image.default
check_irregular <- function(x, y) {
    # as.vector: drop dim attribute (e.g. ncdf4 1d arrays), otherwise all.equal is never TRUE
    dx <- as.vector(diff(x))
    dy <- as.vector(diff(y))
    # all.equal(target, current, ...) returns
    #   TRUE            if d <= tolereance with
    #                       tolerance <- sqrt(.Machine$double.eps)
    #                       d <- (sum(abs(target - current))/length(target))
    #   a character     otherwise, giving the mean relative difference,
    #                   e.g. "Mean relative difference: 0.2"; or other
    #                   information like "Numeric: lengths (18, 1) differ"
    #                   if the lengths of target and current differ
    # isTRUE(x) returns
    #   TRUE if is.logical(x) && length(x) == 1L && !is.na(x) && x
    (length(dx) && !isTRUE(all.equal(dx, rep(dx[1], length(dx))))) ||
    (length(dy) && !isTRUE(all.equal(dy, rep(dy[1], length(dy)))))
}

# reorder legend order from (1:top->bottom,2:left->right) to (1:left->right,2:top->bottom)
reorder_legend <- function(le) {
    if (!any(names(le) == "ncol")) le$ncol <- 1
    n <- length(le$text)
    nrow <- ceiling(n/le$ncol)
    # https://stackoverflow.com/questions/39552682/base-r-horizontal-legend-with-multiple-rows
    inds <- as.vector(matrix(1:(nrow*le$ncol), nrow=nrow, ncol=le$ncol, byrow=T))
    for (i in 1:length(le)) { # reorder every list element of length n
        if (length(le[[i]]) == n) le[[i]] <- le[[i]][inds]
    }
    return(le)
} # reorder_legend

# headtail
ht <- function(x, n=15, transpose=F, ...) {
    # small changes based on FSA::headtail
    if (!(is.matrix(x) | is.data.frame(x)))
        x <- as.data.frame(x)
    if ("tbl_df" %in% class(x))
        x <- as.data.frame(x)
    N <- nrow(x)
    if (n >= N)
        tmp <- x
    else {
        h <- utils::head(x, n=min(N/2, n), ...)
        if (is.null(rownames(x)))
            rownames(h) <- paste0("[", seq_len(n), ",]")
        t <- utils::tail(x, n=min(N/2, n), keepnums=T, ...)
        tmp <- rbind(h, t)
    }
    if (transpose) {
        print(t(tmp))
    } else {
        print(tmp)
    }
} # ht function

# https://stackoverflow.com/questions/19797954/function-to-find-symmetric-difference-opposite-of-intersection-in-r
# `base::setdiff` is asymmetric difference
#symdiff <- function(a, b) base::setdiff(base::union(a, b), base::intersect(a, b))
symdiff <- function(a, b) base::unique(c(base::setdiff(a, b), base::setdiff(b, a))) # quicker

grl_nfigs2nwords <- function(nfigs=1:12, ntabs) {
    # in GRL, 1 paper consists of 12 "publication units" (PU) max.
    pu_max <- 12
    # 1 PU = 500 words = 1 fig = 1 tab
    nwords_per_pu <- 500; nfigs_per_pu <- ntabs_per_pu <- 1
    # -> there is a maximum number of words per paper as a function of the number of figures and tables
    if (missing(ntabs)) ntabs <- rep(0, times=length(nfigs))
    if (length(ntabs) != length(nfigs)) stop("nfigs and ntabs are of different length")
    nwords <- pu_max*nwords_per_pu - (nfigs + ntabs)*nwords_per_pu
    df <- data.frame(nfig=nfigs, ntab=ntabs, nwords=nwords)
    print(df, row.names=F)
    return(df)
}

# color2rgb --> deprecated: base::adjustcolor(..., alpha.f=) is doing the same
col2rgba <- function(cols, alpha) {
    if (missing(cols)) stop("must provide colors")
    if (missing(alpha)) {
        apply(grDevices::col2rgb(cols)/255, 2, function(x) grDevices::rgb(matrix(x, ncol=3)))
    } else {
        apply(grDevices::col2rgb(cols)/255, 2, function(x) grDevices::rgb(matrix(x, ncol=3), alpha=alpha))
    }
}

match_color <- function(cols=c("red", "blue"),
                        table=grDevices::rainbow(10),
                        method="euclidean",
                        tolower=T) {

    if (is.character(cols)) {
        if (!is.vector(cols)) stop("if `cols` is character, it must be vector")
        cols_hex <- cols
        cols_rgb <- t(grDevices::col2rgb(cols_hex)) # int (ncols x 3): rgb from 0 to 255
        if (!is.null(dimnames(cols_hex))) dimnames(cols_rgb)[[1]] <- dimnames(cols_hex)[[1]]
    } else if (is.integer(cols)) {
        if (is.vector(cols) || ncol(cols) != 3) stop("if `cols` is integer, it must be (ncol x 3) rgb matrix (0-255)")
        cols_rgb <- cols
        cols_hex <- grDevices::rgb(red=cols_rgb[,1], green=cols_rgb[,2], blue=cols_rgb[,3], maxColorValue=255)
        if (!is.null(dimnames(cols_rgb))) names(cols_hex) <- dimnames(cols_rgb)[[1]]
    } else {
        stop("`cols` must be character vector or integer (ncols x 3) rgb matrix (0-255)")
    }
    rm(cols)

    if (is.character(table)) {
        if (!is.vector(table)) stop("if `table` is character, it must be vector")
        table_hex <- table
        table_rgb <- t(grDevices::col2rgb(table)) # int (ncols x 3): rgb from 0 to 255
        if (!is.null(dimnames(table_hex))) dimnames(table_rgb)[[1]] <- dimnames(table_hex)[[1]]
    } else if (is.integer(table)) {
        if (is.vector(table) || ncol(table) != 3) stop("if `table` is integer, it must be (ncol x 3) rgb matrix (0-255)")
        table_rgb <- table
        table_hex <- grDevices::rgb(red=table_rgb[,1], green=table_rgb[,2], blue=table_rgb[,3], maxColorValue=255) # capital letters
        if (!is.null(dimnames(table_rgb))) names(table_hex) <- dimnames(table_rgb)[[1]]
    } else {
        stop("`table` must be character vector or integer (ncols x 3) rgb matrix (0-255)")
    }
    rm(table)

    if (tolower) { # lower capital-letter result from grDevices::rgb() when rgb was provided
        cols_hex <- base::tolower(cols_hex)
        table_hex <- base::tolower(table_hex)
    }

    if (F) { # todo: don't understand why doesn't work
        cols_hex_match <- mapply(function(r, g, b) {
                                     #dist <- base::rowSums((table_rgb - c(r, g, b))^2)
                                     dist <- base::rowSums(abs(table_rgb - c(r, g, b)))
                                     print(dist)
                                     table[which.min(dist)]
                               },
                               cols_rgb[,"red"], cols_rgb[,"green"], cols_rgb[,"blue"]) # vector (m*n): cols
    } else if (T) { # loop
        inds <- rep(NA, times=length(cols_hex))
        for (coli in seq_along(inds)) {
            tmp <- t(replicate(cols_rgb[coli,], n=length(table_hex)))
            if (method == "euclidean") {
                dist <- apply((table_rgb - tmp)^2, 1, sum) # = farver::compare_colour(from=cols_rgb, to=table_rgb, from_space="rgb", method="euclidean")
            } else if (method == "mydist") {
                dist <- apply(abs(table_rgb - tmp), 1, sum)
            } else {
                stop("method ", method, " not implemented")
            }
            if (F) {
                message("coli ", coli, ": ", cols_hex[coli], ":\n",
                        paste(paste0(seq_along(dist), ": ", table_hex[order(dist)], " (", dist[order(dist)], ")"), collapse="\n"))
            }
            inds[coli] <- which.min(dist)
        }
        cols_hex_match <- table_hex[inds]
        if (!is.null(table_hex)) names(cols_hex_match) <- names(table_hex)[inds]
    }

    return(cols_hex_match)

} # match_color

# my colors
mycols <- function(n) {
    # default:
    cols_default <- c("#000000", "#DF536B", "#61D04F", "#2297E6", "#28E2E5", "#CD0BBC",
                      "#F5C710", "#9E9E9E")
    if (F) {
        library(RColorBrewer) # https://www.r-bloggers.com/palettes-in-r/
        bp_Dark2 <- RColorBrewer::brewer.pal(8, "Dark2") # "#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666"
    }
    cols_Dark2 <- c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666")
    known_cols <- c(cols_default, cols_Dark2)
    # remove shades of green
    inds <- match(c("#61D04F", "#1B9E77", "#66A61E"), known_cols)
    if (length(inds) > 0) known_cols <- known_cols[-inds]
    cols <- c("#000000"
              # "#FF0000" # red
              #, "#DF536B" # red default
              , "#E41A1C"
              , "#377EB8"
              , "#E6AB02"
              , "#28E2E5"
              , "#CD0BBC"
              , "#7570B3"
              , "#A6761D"
              , "#666666"
              )
    # add missing colors
    inds <- which(!is.na(match(known_cols, cols)))
    if (length(inds) > 0 && length(inds) < length(known_cols)) cols <- c(cols, known_cols[-inds])
    # repeat colors if necessary
    if (n > length(cols)) {
        nmiss <- n - length(cols)
        nrepeat <- ceiling(nmiss/length(cols)) + 1
        cols <- c(cols, rep(cols, times=nrepeat))
    }
    if (n != length(cols)) cols <- cols[seq_len(n)]
    return(cols)
} # mycols

# get coords of clicked points in active plot
mylocator <- function(...) {
    # open plot with world map if no plot is already open
    if (is.null(dev.list())) {
        library(maps)
        message("run maps::map(\"world\", interior=F) ...")
        map("world", interior=F)
        message("par(\"usr\") = ", appendLF=F)
        dput(par("usr"))
    }
    options(locatorBell=F) # turn off system beep
    message("********* mylocator() start *********\n",
            "1. Resize plot window to the size you want.\n",
            "2. Wait for the cursor to appear as cross. If this does not happen, left-click the first wanted location and wait until cursor appear as cross.\n",
            "3. For every wanted location left-click and wait for the cursor to appear as cross. Repeat for all points.\n",
            "4. To exit, right- or middle-click into the plot.\n",
            "Tip: Run `coords <- mylocator()` to save the coords as variable.")
    coords <- locator(type="o", ...)
    message("********* mylocator() end *********")
    return(coords)
} # mylocator

mylocator_list2poly <- function(result_of_mylocator) {
    poly <- cbind(result_of_mylocator$x, result_of_mylocator$y)
    poly <- rbind(poly, poly[1,])
    colnames(poly) <- c("x", "y")
    return(poly)
} # mylocator_list2df

get_coastline_coords_from_maps <- function(database="world") {
    library(maps)
    if (grepl("Hires", database)) library(mapdata)
    regions <- "."; exact <- F
    gon <- maps:::mapname(database, regions, exact)
    as.polygon <- F; xlim <- c(-1e+30, 1e+30); ylim <- c(-1e+30, 1e+30); boundary <- T
    line <- maps:::mapgetg(database, gon, as.polygon, xlim, ylim)
    l <- abs(line$number)
    if (boundary) l <- l[!match(l, l[duplicated(l)], F)]
    fill <- F
    coord <- maps:::mapgetl(database, l, xlim, ylim, fill)
    return(coord)
} # get_coastline_coords_from_maps

# get times from `cdo showtimestamp`
cdo_showtimestamp <- function(file, verbose=F) {
    if (missing(file)) stop("provide `file`")
    if (!is.character(file)) stop("`file` arg must be character")
    if (!file.exists(file)) stop("provided `file` = ", file, " does not exist")
    cdo <- Sys.which("cdo")
    if (cdo == "") stop("could not find cdo")
    if (getRversion() < "3.2.0") stop("R must be >= 3.2.0 to have base::trimws()")
    cmd <- paste0(cdo, " -s showtimestamp ", file)
    if (verbose) message("run `", cmd, "` ...")
    dates <- strsplit(trimws(system(cmd, intern=T)), "  ")[[1]]
    if (T) { # todo: this does not work with negative years
        dates <- as.POSIXct(dates, format="%Y-%m-%dT%H:%M:%S", tz="UTC")
    }
    return(dates)
} # cdo_showtimestamp

# get temporal means via `cdo yearmean/monmean/...`
cdo_timstatmean <- function(file, varname, timstats="yearmean") {
    if (missing(file)) stop("provide `file`")
    if (!file.exists(file)) stop("provided `file` = ", file, " does not exist")
    cdo <- Sys.which("cdo")
    if (cdo == "") stop("could not find cdo")
    if (getRversion() < "3.2.0") stop("R must be >= 3.2.0 to have base::trimws()")
    if (!missing(varname)) {
        res <- vector("list", length=1)
        names(res) <- varname
    } else {
        res <- vector("list", length=as.integer(trimws(system(paste0(cdo, " nvar ", file), intern=T))))
        names(res) <- strsplit(trimws(system(paste0(cdo, " showname ", file), intern=T)), " ")[[1]]
    }
    for (vari in seq_along(res)) {
        tmp <- vector("list", length=length(timstats))
        names(tmp) <- timstats
        for (timstati in seq_along(timstats)) {
            fout <- paste0("/tmp/tmp_cdo_r", Sys.getpid(), "_vari_", vari, "_", names(res)[vari], "_timstati_", timstati, "_", timstats[timstati])
            if (file.exists(fout)) stop("tmp file ", fout, " already exists")
            cmd <- paste0(cdo, " -s -L -", timstats[timstati], " -select,name=", names(res)[vari], " ", file, " ", fout)
            message("run `", cmd, "` ...")
            check <- system(cmd)
            if (check != 0) stop("cmd failed")
            tmp[[timstati]] <- data.frame(time=cdo_showtimestamp(fout),
                                          y=as.numeric(trimws(system(paste0(cdo, " -s output ", fout), intern=T))))
            file.remove(fout)
        } # for stati
        res[[vari]] <- tmp
    } # for vari
    return(res)
} # cdo_timstatmean

# get file format
ncdump_get_filetype <- function(fin, ncdump=Sys.which("ncdump"), verbose=T) {
    if (verbose) message("ncdump_get_filetype() start with `verbose`=T ...")
    #fin <- "/work/ba1103/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/historical2/outdata/echam/historical2_201412.01_co2"
    #fin <- "/pool/data/JSBACH/input/r0010/T63/spitfire/population_density_ssp2_T63.nc"
    if (file.access(fin, mode=0) == -1) stop("fin = ", fin, " does not exist")
    if (file.access(fin, mode=4) == -1) stop("fin = ", fin, " not readable")
    if (!is.character(ncdump)) stop("ncdump = ", ncdump, " not of type character")
    if (Sys.which(ncdump) == "") stop("ncdump = ", ncdump, " not found")
    cmd <- paste0(ncdump, " -k ", fin)
    if (verbose) message("ncdump_get_filetype() run `", cmd, "` ...")
    type <- suppressWarnings(system(cmd, intern=T, ignore.stderr=T))
    if (!is.null(attributes(type))) { # no success
        # e.g.: "GRIB", "EXTRA  BIGENDIAN", "EXTRA  LITTLEENDIAN"
        file_type <- "non-nc"
    } else { # success
        # e.g: "classic"
        #      "netCDF", "NetCDF"
        #      "NetCDF2"
        #      "netCDF-4", "NetCDF4", "NetCDF4 zip" "NetCDF4 classic", "NetCDF4 classic zip", "netCDF-4 classic model"
        if (verbose) message("ncdump_get_filetype() --> \"", type, "\"")
        file_type <- "nc"
    }
    if (verbose) {
        message("ncdump_get_filetype() type = ", file_type)
        message("ncdump_get_filetype() finished")
    }
    return(file_type)
} # ncdump_get_filetype

ncdump_showdate <- function(fin, ncdump=Sys.which("ncdump"), verbose=T) {
    if (verbose) message("ncdump_showdate() start with `verbose`=T ...")
    stop("todo")
    years <- 1948:2009
    timevarname <- "time"
    cnt <- 0
    dates_all <- vector("list", length=length(years))
    for (yi in years) {
        message(yi, " ", appendLF=F)
        cnt <- cnt + 1
        dates <- system(paste0("ncdump -v ", timevarname, " Low01.", yi, ".oce.nc | sed -e '1,/data:/d' -e '$d'"), intern=T)
        if (any(dates == "")) dates <- dates[-which(dates == "")]
        if (regexpr(timevarname, dates[1]) == -1) stop("first line should start with ", timevarname)
        dates[1] <- sub(paste0(timevarname, " = "), "", dates[1])
        dates <- gsub(";", "", dates)
        dates <- trimws(dates)
        dates <- paste(dates, collapse=",")
        dates <- gsub(",,", ",", dates)
        dates <- gsub(" ", "", dates)
        dates <- strsplit(dates, split=",")
        if (length(dates) != 1) stop("strsplit should yield list of length 1")
        dates_all[[cnt]] <- as.numeric(dates[[1]])
    }

    npf <- sapply(dates_all, length)
    if (length(unique(npf)) != 1) {
        stop("different number of time points per file detected: ", paste(unique(npf), collapse=", "))
    } else {
        time <- rep(years, each=unique(npf))
    }
    return(dates)
} # ncdump_showdate

ncks_m <- function(file, verbose=F) {
    ncks <- Sys.which("ncks")
    if (ncks == "") stop("could not find ncks")
    warn <- options()$warn

    cmd <- paste0(ncks , " -m ", file)
    if (verbose) message("run `", cmd, "` ...")
    val <- base::system(cmd, intern=T)
    if (verbose) {
        message("-->")
        print(head(val, n=15))
    }

    # get ntime
    # --> search for e.g. "     time = "
    ncks_known_time_dim_names <- c("time", "Time", "TIME", "time_mon", "T", "t")
    inds <- sapply(paste0("    ", ncks_known_time_dim_names, " = "), regexpr, val) == 1 # (n_lines_of_ncks_result x n_ncks_known_time_dim_names)
    if (any(inds)) {
        if (length(which(inds)) != 1) stop("this should not happen")
        ind <- which(inds, arr.ind=T)[1,1] # row of ncks result with any of `ncks_known_time_dim_names`
        tmp <- val[ind]
        # 2 cases so far:
        #    "    time = 12 ;"
        #    "     time = UNLIMITED ; // (1 currently)"
        tmp <- strsplit(tmp, " = ")[[1]][2] # "    time" "12 ;", "UNLIMITED ; // (1 currently)"
        if (verbose) message("\n--> \"", tmp, "\"")
        if (grepl("UNLIMITED", tmp)) { # "UNLIMITED ; // (1 currently)"
            tmp <- strsplit(tmp, "//")[[1]][2] # " (1 currently)"
            tmp <- trimws(gsub("[[:punct:]]", "", tmp)) # "1 currently"
            tmp <- strsplit(tmp, " ")[[1]][1] # "1"
        } else { # "    time" "12 ;"
            tmp <- trimws(gsub("[[:punct:]]", "", tmp)) # "12"
        }
        if (verbose) {
            message("--> \"", tmp, "\"\n",
                    "--> convert to integer ...")
        }
        options(warn=2); tmp <- base::as.integer(tmp); options(warn=warn) # error if as.integer() fails
    } else { # variable has none of `ncks_known_time_dim_names`
        if (verbose) message("\n--> found no time dim based on `ncks_known_time_dim_names` = ", paste(ncks_known_time_dim_names, collapse=", "))
        tmp <- 0
    } # if variable has any of `ncks_known_time_dim_names` or not
    ntime <- tmp

    # todo: add further

    # return
    return(list(ntime=ntime))

} # ncks_m

# summarize nc infos lazily
# --> actual dim values cannot be retrieved lazily
nc_infos <- function(ncfile, short=T) {
    # depends package: RNetCDF
    # if not short: depends on software: cdo
    #ncfile <- system.file("nc/reduced.nc", package="stars")
    if (missing(ncfile)) stop("provide ncfile")
    if (!is.character(ncfile)) stop("ncfile must be character")
    if (file.access(ncfile, mode=0) == -1) stop("ncfile ", ncfile, " does not exist")
    ncfile <- normalizePath(ncfile)
    if (file.access(ncfile, mode=4) == -1) stop("ncfile ", ncfile, " exists but is not readable")
    message(utils:::format.object_size(file.info(ncfile)$size, "auto"), " file ", ncfile, ":")
    library(RNetCDF)
    nc <- RNetCDF::open.nc(ncfile) # lazy open in contast to ncdf4::nc_open()
    if (short) {
        ret <- utils::capture.output(RNetCDF::print.nc(nc)) # just string
        # runs:
        # nc <- .Call(R_nc_open, con, write, share, prefill, diskless,
        #     persist, mpi_comm, mpi_info)
        # attr(nc, "class") <- "NetCDF"
        # return(invisible(nc))
    } else {
        infos <- RNetCDF::file.inq.nc(nc)
        dims <- lapply(seq_len(infos$ndims)-1, function(x) RNetCDF::dim.inq.nc(nc, x))
        vars <- lapply(seq_len(infos$nvars)-1, function(x) RNetCDF::var.inq.nc(nc, x))
        varnames <- sapply(vars, "[[", "name")
        for (vari in seq_along(varnames)) {
            ind <- which(sapply(vars, "[[", "name") == varnames[vari])
            dimids <- vars[[ind]]$dimids
            diminds <- match(dimids, sapply(dims, "[[", "id"))
            dimnames <- sapply(dims[diminds], "[[", "name")
            dimlens <- sapply(dims[diminds], "[[", "length")
            att_names <- sapply(lapply(seq_len(vars[[vari]]$natts)-1, function(x) RNetCDF::att.inq.nc(nc, varnames[vari], x)), "[[", "name")
            att_vals <- sapply(seq_len(vars[[vari]]$natts)-1, function(x) RNetCDF::att.get.nc(nc, varnames[vari], x))
            atts <- as.list(att_vals)
            names(atts) <- att_names
            message("*********************************************************************\n",
                    "varname ", vari, ": \"", varnames[vari], "\" (",
                    paste(paste0("dim", seq_along(dimids), ":", dimnames, ",id=", dimids, ",len=", dimlens), collapse=";"), ")")
            if (length(atts) > 0) cat(capture.output(str(atts)), sep="\n")
        } # for vari
        cdo <- Sys.which("cdo")
        if (cdo != "") {
            if (suppressWarnings(!inherits(try(system(paste0(cdo, " -s showtimestamp ", ncfile), ignore.stderr=T, intern=T), silent=T), "try-error"))) {
                time <- system(paste0(cdo, " -s showtimestamp ", ncfile), ignore.stderr=T, intern=T)
                if (length(time) > 0) {
                    time <- as.POSIXct(strsplit(trimws(time), "  ")[[1]], tz="UTC")
                    dt <- diff(time)
                    message("*********************************************************************\n",
                            length(time), " time points from ", min(time), " to ", max(time),
                            " (mean/median dt = ", round(mean(dt), 3), "/", median(dt), " ", attributes(dt)$units, ")")
                } else {
                    message("(`cdo showtimestamp` on this file yields nothing)")
                }
            } else {
                message("(`cdo showtimestamp` on this file failed")
            }
        } else {
            message("(cdo not found to get time info)")
        }
    } # if short or not
    if (short) { # todo: implement other case
        return(ret)
    }
} # nc_infos

# ncap2 set time
ncap2_settime <- function(fin, fout, timedimname="time", newtimevals, newtimeunits, newtimecalendar=NULL, overwrite=F) {
    if (missing(fin)) stop("provide `fin`")
    if (!is.character(fin)) stop("`fin` must be character")
    if (!file.exists(fin)) stop("provided `fin` = ", fin, " does not exist")
    if (missing(fout)) stop("provide `fout`")
    if (!is.character(fout)) stop("`fout` must be character")
    dir.create(dirname(fout), recursive=T, showWarnings=F)
    if (!dir.exists(dirname(fout))) stop("could not create output dir ", dirname(fout))
    if (!is.character(timedimname)) stop("`timedimname` must be character")
    if (missing(newtimevals)) stop("provide `newtimevals`")
    if (missing(newtimeunits)) stop("provide `newtimeunits`")
    if (!is.character(newtimeunits)) stop("`newtimeunits` must be character")
    if (!is.null(newtimecalendar)) if (!is.character(newtimecalendar)) stop("if provided, `newtimecalendar` must be character")
    if (!is.logical(overwrite)) stop("`overwrite` must be logical")
    ncap2_history <- "-h" # "-h" to turn off
    # 1/3: strip potentially already existing time bnds
    ncks <- Sys.which("ncks")
    if (ncks == "") stop("could not find ncks")
    cmd <- ncks
    if (overwrite) cmd <- paste0(cmd, " -O")
    cmd <- paste0(cmd, " -C -x -v time_bnds ", fin, " ", fout)
    message("run `", cmd, "` ...")
    check <- system(cmd)
    if (check != 0) stop("error")
    # 2/3: apply new time vals
    ncap2 <- Sys.which("ncap2")
    if (ncap2 == "") stop("could not find ncap2")
    cmd <- paste0(ncap2, " ", ncap2_history, " -O -s '", timedimname, "(:)={<newtimevals>}; ",
                  timedimname, "@units=\"", newtimeunits, "\"; ",
                  timedimname, "@calendar=\"", newtimecalendar, "\"' ",
                  fout, " ", fout)
    message("run `", cmd, "` ...")
    cmd <- sub("<newtimevals>", paste(newtimevals, collapse=","), cmd)
    check <- system(cmd)
    if (check != 0) stop("error")
    # 3/3: make new time bnds
    cmd <- paste0(ncap2, " ", ncap2_history, " -O -s 'defdim(\"bnds\",2); time_bnds=make_bounds(",
                  timedimname, ",$bnds,\"time_bnds\")' ",
                  fout, " ", fout)
    message("run `", cmd, "` ...")
    check <- system(cmd)
    if (check != 0) stop("error")
} # ncap_settime

# set my default plot options
myDefaultPlotOptions <- function(plist=list(plot_type="png",
                                            ts_width_in=7, ts_asp=4/3,
                                            ts_mon_width_in=7, ts_mon_asp=1,
                                            depth_width_in=7, depth_asp=0.5,
                                            map_width_in=7, map_asp=4/3,
                                            scatter_width_in=7, scatter_asp=1,
                                            #ts_width=2666, ts_height=1333,
                                            #ts_width_m=2100, ts_height_m=1600,
                                            #depth_width=2666, depth_weight=1600,
                                            #map_width=2666, map_height=2000,
                                            #scatter_width=2666, scatter_height=2666,
                                            pdf_family="sans",
                                            pdf_embed_fun="grDevices::embedFonts",
                                            png_family="sans"
                                            ),
                                 verbose=F, ...) {
    dot_list <- list(...)
    dot_names <- names(dot_list)
    if (length(dot_list) > 0) {
        if (verbose) message("*** myDefaultPlotOptions() start ***")
        for (i in seq_along(dot_list)) {
            if (!is.null(dot_list[[i]])) {
                if (dot_names[i] == "plot_type") {
                    if (!any(dot_list[[i]] == c("png", "pdf", "active"))) {
                        stop("myDefaultPlotOptions(): given plot_type ",
                             dot_list[[i]], " must be one of \"png\", \"pdf\" or \"active\"")
                    }
                    if (dot_list[[i]] == plist$plot_type) { # if wanted is already default
                        next # argument
                    }
                }
                # check if provided pdf family is available
                # -> for png, system falls back to default automatically if wanted font is not available
                # -> for pdf, an error is raised
                if (dot_names[i] == "pdf_family") {
                    # check if wanted font is one of system defaults
                    fonts <- names(grDevices::pdfFonts())
                    if (!any(fonts == dot_list[[i]])) { # if wanted font is not any system default
                        message("wanted pdf_family = \"", dot_list[[i]], "\" is not included in ",
                                length(fonts), " currently loaded grDevices::pdfFonts()")
                        if (!any(search() == "package:extrafont")) { # try to load extrafont package
                            message("run `require(extrafont)`")
                            suppressMessages(require("extrafont"))
                        }
                        if (any(search() == "package:extrafont")) { # try to load extrafont package
                            fonts <- extrafont::fonts()
                            message("wanted pdf_family = \"", dot_list[[i]], "\" ", appendLF=F)
                            if (!any(fonts == dot_list[[i]])) { # wanted font not avilable
                                message("is also not included in ", length(fonts),
                                        " currently loaded extrafont::fonts(). use default \"",
                                        plist$pdf_family, "\" ...")
                                dot_list[[i]] <- plist$pdf_family
                            } else { # wanted font available through extrafont package
                                message("is included in extrafont::fonts()")
                            }
                        } else { # extrafont package not available
                            message("use default \"", plist$pdf_family, "\" ...")
                            dot_list[[i]] <- plist$pdf_family
                        }
                    }
                    # check if embed command needs to be adjusted
                    # -> font provided by `extrafont` package must be imbedded with `extrafont::embed_fonts()`
                    #    instead with default grDevices::embedFonts()`
                    if (dot_list[[i]] != plist$pdf_family) { # if change is applied
                        if (any(search() == "package:extrafont")) { # check if wanted front comes from grDevices or extrafont
                            extrafont_fonts <- fonts()
                            default_fonts <- names(pdfFonts()) # includes default and extrafont-fonts
                            # strange workaround: once extrafont is loaded, one cannot infer the default fonts anymore
                            default_fonts <- setdiff(default_fonts, extrafont_fonts)
                            if (!(dot_list[[i]] %in% default_fonts)) {
                                message("change `pdf_embed_fun` from default \"", plist$pdf_embed_fun,
                                        "\" to \"extrafont::embed_fonts\" ...")
                                plist$pdf_embed_fun <- "extrafont::embed_fonts"
                            }
                        }
                    }
                } # if argument is `pdf_family`
                if (dot_list[[i]] != plist[[dot_names[i]]]) { # if change from default
                    message("argument \"", dot_names[i], "\" provided -> overwrite default \"",
                            plist[[dot_names[i]]], "\" with \"", dot_list[[i]], "\"")
                    plist[[dot_names[i]]] <- dot_list[[i]]
                }
                if (verbose && i == length(dot_list)) message("*** myDefaultPlotOptions() finished ***")
                # Note:
                # print(str(dot_list[[i]]))
                # returns the value AND NULL
                #str(dot_list[[i]])
            } # if !is.null(dot_list[[i]])
        } # for all arguments in dots `...`
    } # if any dots arguments given
    return(plist)
} # myDefaultPlotOptions

# determine plot width, height and pointsize based on wanted ppi and asp.
# main source of confusion: pixel is not a length unit since it
# depends on pixels per inch (ppi), which can be specified for
# png plots:
# 1 inch = 96 pixel if ppi = 96
# 1 inch = 300 pixel if ppi = 300
# default ppi of `grDevices::png()` = 72
plot_sizes <- function(width_in=7, height_in=NULL,
                       width_cm=NULL, height_cm=NULL,
                       png_ppi=300, asp=4/3, verbose=F) {

    if (!is.numeric(width_in) && !is.numeric(height_in) &&
        !is.numeric(width_cm) && !is.numeric(height_cm)) {
        stop("at least one of `width_in`, `height_in`, `width_cm`, `height_cm` must be numeric")
    } else if (is.numeric(width_in) && is.numeric(width_cm)) {
        stop("provide either `width_in` or `width_cm`")
    } else if (is.numeric(height_in) && is.numeric(height_cm)) {
        stop("provide either `height_in` or `height_cm`")
    }
    if (!is.finite(png_ppi)) stop("`png_ppi` must be finite")
    if (!is.finite(asp)) stop("`asp` must be finite")

    # get plot dims
    if (is.numeric(width_in) && !is.numeric(height_in)) height_in <- width_in/asp
    if (!is.numeric(width_in) && is.numeric(height_in)) width_in <- height_in*asp
    if (is.numeric(width_cm) && !is.numeric(height_cm)) height_cm <- width_cm/asp
    if (!is.numeric(width_cm) && is.numeric(height_cm)) width_cm <- height_cm*asp
    if (!is.numeric(width_in)) width_in <- width_cm/2.54
    if (!is.numeric(height_in)) height_in <- height_cm/2.54
    if (!is.numeric(width_cm)) width_cm <- width_in*2.54
    if (!is.numeric(height_cm)) height_cm <- height_in*2.54
    width_px <- width_in*png_ppi
    height_px <- height_in*png_ppi

    # for pdf
    # use same physical size as png so that a given pointsize_* yields the
    # same visual proportions in both png and pdf
    pdf_width_in <- width_in
    pdf_height_in <- height_in

    # update asp
    asp <- width_in/height_in

    # default pointsize
    # png pointsize: the default pointsize of plotted text, interpreted as big
    #                points (1/72 inch) at ‘res’ ppi.
    # pdf pointsize: the default point size to be used.  Strictly speaking, in
    #                bp, that is 1/72 of an inch, but approximately in points.
    #                Defaults to ‘12’.
    # 1 pb = 1/72 inch = 0.01388889 inch = 0.35277780599999997 mm (1 inch = 2.54 cm)
    # 12/72 inch = 0.1666667 inch = 4.233333 mm (1 inch = 2.54 cm)
    #                              300 pixel   1  inch
    # --> at 300 ppi, 1 point uses --------- x ------- = 4.166667 pixel
    #                              1 inch      72
    pointsize <- 12

    # scale pointsize by plot dims
    #base_size_in <- 7 # from grDevices::pdf
    base_size_in <- 5.25 # i find the default font size too small --> decrease base_size_in
    ref <- sqrt(width_in * height_in) # geomean
    pointsize_geomean <- pointsize * ref / base_size_in
    ref <- width_in # width
    pointsize_width <- pointsize * ref / base_size_in
    ref <- height_in # height
    pointsize_height <- pointsize * ref / base_size_in
    ref <- min(width_in, height_in) # min
    pointsize_min <- pointsize * ref / base_size_in
    ref <- max(width_in, height_in) # max
    pointsize_max <- pointsize * ref / base_size_in

    if (verbose) {
        message("png_ppi=", png_ppi, ",\n",
                "png_width_in=", width_in, ", png_height_in=", height_in, "\n",
                "png_width_cm=", width_cm, ", png_height_cm=", height_cm, "\n",
                "png_width_px=", width_px, ", png_height_px=", height_px, "\n",
                "pdf_width_in=", pdf_width_in, ", pdf_height_in=", pdf_height_in, "\n",
                ", asp=", round(asp, 3), "\n",
                "pointsize_geomean=", round(pointsize_geomean, 3), "\n",
                "pointsize_width=", round(pointsize_width, 3), "\n",
                "pointsize_height=", round(pointsize_height, 3), "\n",
                "pointsize_min=", round(pointsize_min, 3), "\n",
                "pointsize_max=", round(pointsize_max, 3))
    }
    return(list(png_ppi=png_ppi,
                png_width_in=width_in, png_height_in=height_in,
                png_width_px=width_px, png_height_px=height_px,
                pdf_width_in=pdf_width_in, pdf_height_in=pdf_height_in,
                asp=asp,
                pointsize_geomean=pointsize_geomean,
                pointsize_width=pointsize_width,
                pointsize_height=pointsize_height,
                pointsize_min=pointsize_min,
                pointsize_max=pointsize_max))
} # plot_sizes

# apply my par() defaults, then call plot(). use instead of plot() directly.
myplot <- function(...) {
    graphics::par(mgp=c(3, 0.5, 0), # mgp 2nd value: distance of labels to ticks (default: 1)
                  tcl=-0.3, # tcl: tick length (default: 0.5)
                  #family="Droid Sans"
                  family="Graphik Regular Trial"
                  )
    graphics::plot(...)
} # myplot

# nicer default pars
# attention: this overwrites the default par()
#par <- function(las=1, ...) {
#    graphics::par(las=las, ..., no.readonly = FALSE)
#} # usage: par(); plot(...)

# auto-crop and embed fonts
my_dev.off <- function(plotname, which=dev.cur(), crop=T) {
    type <- names(which) # "null device", "x11", "X11cairo", "png", "pdf", "cairo_pdf"
    if (F) message("mydev.off(): which = ", which, ", type = ", type)
    if (any(type == c("png", "pdf", "cairo_pdf"))) {
        if (missing(plotname)) stop("type = ", type, " --> provide `plotname`")

        # close
        grDevices::dev.off(which=which)

        # embed fonts to pdf
        if (any(type == c("pdf", "cairo_pdf"))) {
            message("run `my_embedFonts(", plotname, ")` ...")
            my_embedFonts(plotname)
        }

        # crop
        if (crop) {
            cmd <- NULL
            if (type == "png") {
                if (F) { # auto-crop with convert
                    convert <- Sys.which("convert")
                    if (convert == "") {
                        message("could not find convert --> cannot auto-crop")
                    } else {
                        cmd <- paste0(convert, " ", plotname, , "-trim +repage ", plotname)
                    }
                } else if (T) { # auto-crop with mogrify
                    mogrify <- Sys.which("mogrify")
                    if (mogrify == "") {
                        message("could not find mogrify --> cannot auto-crop")
                    } else {
                        cmd <- paste0(mogrify, " -trim +repage ", plotname)
                    }
                }
            } else if (any(type == c("pdf", "cairo_pdf"))) {
                pdfcrop <- Sys.which("pdfcrop") # auto-crop with pdfcrop
                if (pdfcrop == "") {
                    message("could not find pdfcrop --> cannot auto-crop")
                } else {
                    cmd <- paste0(pdfcrop, " --quiet ", plotname, " ", plotname)
                }
            }
            if (!is.null(cmd)) {
                message("run `", cmd, "` ...")
                check <- system(cmd)
                if (check != 0) stop("error")
            }
        } # if crop

    } else { # if not png or pdf; likely x11
        grDevices::dev.off(which=which) # default close

    } # which type
} # my_dev.off()

# paste my relevant plot options
mypar <- function() {
    if (is.null(dev.list())) {
        y <- askYesNo("mypar(): no plot open. would you like to run 'dev.new()'?",
                      default=F, prompts=c("Yes", "No", "Cancel"))
        if (y) {
            dev.new()
        }
    }
    if (!is.null(dev.list())) {
        op <- par()
        message("current device no. ", dev.cur(), " is of type ",
                names(dev.cur()), " with family='", op$family, "'")
        message("character width, height")
        message("   par(\"cin\") = c(", paste0(op$cin, collapse=", "), ") # inch")
        message("   par(\"cra\") = c(", paste0(op$cra, collapse=", "), ") # px; default = 1/72 = 0.01388889 inch")
        message("   --> par(\"cra\")/par(\"cin\") = c(", paste0(op$cra/op$cin, collapse=", "), ") # ppi if device is png")
        message("device width, height (whole plot):")
        message("   par(\"fin\") = c(", paste0(par("fin"), collapse=", "), ") # inch")
        message("   dev.size(\"in\") = c(", paste0(dev.size("in"), collapse=", "), ")")
        message("   dev.size(\"px\") = c(", paste0(dev.size("px"), collapse=", "), ")")
        message("   dev.size(\"cm\") = c(", paste0(dev.size("cm"), collapse=", "), ")")
        message("plot width, height (where data is shown):")
        message("   par(\"pin\") = c(", paste0(op$pin, collapse=", "), ") # inch")
        message("   --> par(\"pin\")*par(\"cra\")/par(\"cin\") = c(",
                paste0(op$pin*op$cra/op$cin, collapse=", "), ") # px")
        message("   --> par(\"pin\")*2.54 = c(",
                paste0(op$pin*2.54, collapse=", "), ") # cm")
        message("plot coordinates:")
        message("   par(\"usr\") = c(", paste0(op$usr, collapse=", "), ") # l r b t")
        message("plot coordinates relative:")
        message("   par(\"plt\") = c(", paste0(op$plt, collapse=", "), ") # l r b t")
        message("margin size:")
        message("   par(\"omi\") = c(", paste0(op$omi, collapse=", "), ") # inch; b l t r")
        message("   --> par(\"omi\")*par(\"cra\")/par(\"cin\") = c(",
                paste0(op$omi*op$cra/op$cin, collapse=", "), ") # px; b l t r")
        message("   --> par(\"omi\")*2.54 = c(",
                paste0(op$omi*2.54, collapse=", "), ") # cm; b l t r")
        message("   par(\"mai\") = c(", paste0(op$mai, collapse=", "), ") # inch; b l t r (default: c(1.02, 0.82, 0.82, 0.42))")
        message("   --> par(\"mai\")*par(\"cra\")/par(\"cin\") = c(",
                paste0(op$mai*op$cra/op$cin, collapse=", "), ") # px; b l t r")
        message("   --> par(\"mai\")*2.54 = c(",
                paste0(op$mai*2.54, collapse=", "), ") # cm; b l t r")
        if (!all(op$oma == 0)) {
            message("sum outer and inner margin sizes")
            message("   c(", paste0(op$omi + op$mai, collapse=", "), ") # inch; b l t r")
            message("   c(", paste0(op$omi*op$cra/op$cin + op$mai*op$cra/op$cin, collapse=", "), ") # px; b l t r")
            message("   c(", paste0((op$omi + op$mai)*2.54, collapse=", "), ") # cm; b l t r")
        }
        message("margin rows:")
        message("   par(\"oma\") = c(", paste0(op$oma, collapse=", "), ") # b l t r")
        message("   par(\"mar\") = c(", paste0(op$mar, collapse=", "), ") # b l t r (default: c(5, 4, 4, 2) + 0.1)")
        if (!all(op$oma == 0)) {
            message("sum outer and inner margins rows")
            message("   c(", paste0(op$oma + op$mar, collapse=", "), ") # b l t r")
            message("   c(", paste0(op$oma*op$cra/op$cin + op$mar*op$cra/op$cin, collapse=", "), ") # b l t r")
            message("   c(", paste0((op$oma + op$mar)*2.54, collapse=", "), ") # b l t r")
        }
    }
} # mypar()

par_px2in <- function(px) {
    if (is.null(dev.list())) {
        stop("par_px2in(): no plot open.")
    } else {
        op <- par()
        inch <- px*op$cin/op$cra
        message("in the current device ", dev.cur(), " (", names(dev.cur()), ")")
        message("   1 px*", op$cin[1], "/", op$cra[1], " = ", op$cin[1]/op$cra[1], " inch wide")
        message("   1 px*", op$cin[2], "/", op$cra[2], " = ", op$cin[2]/op$cra[2], " inch high")
        inch
    }
} # par_px2in

# find largest empty region in plot based on all data points
my_maxempty <- function(x_all, y_all, method="adagio::maxempty", n_interp=0) {

    # todo: unlist(posixlt) does not work

    if (!is.list(x_all)) stop("`x_all` must be list")
    if (!is.list(y_all)) stop("`y_all` must be list")
    if (length(x_all) != length(y_all)) stop("`x_all` and `y_all` must be of same length")
    known_methods <- c("Hmisc::largest.empty", "adagio::maxempty")
    if (!any(method == known_methods)) {
        stop("`method` must be one of \"", paste(known_methods, collapse="\", \""), "\"")
    }

    # interp all data points to get better result, i.e. artifcially increase the resolution
    if (n_interp > 0) {
        message("myfunctions.r:my_maxempty(): `n_interp` = ", n_interp, " > 0 --> interp to ",
                length(x_all), " * ", n_interp, " = ", length(x_all)*n_interp, " points ...")
        for (i in seq_along(x_all)) {
            tmp <- vector("list", length=length(x_all[[i]])-1)
            for (j in seq_along(tmp)) {
                tmp[[j]] <- approx(x=x_all[[i]][c(j, j+1)], y=y_all[[i]][c(j, j+1)], n=n_interp)
            } # for j
            x_all[[i]] <- unlist(lapply(tmp, "[[", "x"))
            y_all[[i]] <- unlist(lapply(tmp, "[[", "y"))
        } # for i
    } # if n_interp > 0

    # do not use list
    x_all <- unlist(x_all)
    y_all <- unlist(y_all)

    # exclude NA
    inds <- c()
    if (anyNA(x_all)) inds <- c(inds, which(is.na(x_all)))
    if (anyNA(y_all)) inds <- c(inds, which(is.na(y_all)))
    if (length(inds) > 0) {
        inds <- unique(inds)
        x_all <- x_all[-inds]
        y_all <- y_all[-inds]
        if (length(x_all) == 0) stop("all points are NA")
    }

    # run method
    message("myfunctions.r:my_maxempty(): get automatic legend position at largest empty area with `method` = ",
            method, "() for ", length(x_all), " (x,y)-points ... ")
    # `legend()`'s default anchor (xjust=0, yjust=1) treats the returned point as the box's own left edge
    # and *top* edge, extending right/down from there -- "top" and "left" in screen terms, which is the
    # *smaller* raw axis value on a reversed axis (e.g. a depth profile, shallow at the top: `usr[3] >
    # usr[4]`) but the *larger* one on a normal axis. Get this backwards (as both branches below used to,
    # unconditionally) and the box anchors at what is actually its *bottom*/*right* edge on a reversed
    # axis, then grows further past the plot's own range instead of into the empty area found for it
    usr <- par("usr")
    y_reversed <- usr[3] > usr[4]
    x_reversed <- usr[1] > usr[2]

    if (method == "Hmisc::largest.empty") { # adagio::maxempty works better
        if (!suppressPackageStartupMessages(require(Hmisc))) stop("could not load Hmisc package")
        method <- "area" # "exhaustive" "area" "maxdim"
        tmp <- Hmisc::largest.empty(x=x_all, y=y_all, method=method)
        #rect(tmp$rect$x[1], tmp$rect$y[1], tmp$rect$x[2], tmp$rect$y[3])
        pos <- c(x=if (x_reversed) max(tmp$rect$x) else min(tmp$rect$x),
                 y=if (y_reversed) min(tmp$rect$y) else max(tmp$rect$y)) # topleft corner of Hmisc result

    } else if (method == "adagio::maxempty") { # works better than Hmisc::largest.empty
        if (!suppressPackageStartupMessages(require(adagio))) stop("could not load adagio package")
        if (is.null(dev.list())) stop("there is no open plot device. cannot run adagio::maxempty ...")
        tmp <- adagio::maxempty(x=x_all, y=y_all, ax=sort(usr[1:2]), ay=sort(usr[3:4])) # `adagio::maxempty`
            # itself always wants its `ax`/`ay` search bounds ascending, regardless of which way the actual
            # axis runs -- `tmp$rect` comes back as c(xmin, ymin, xmax, ymax) in that same ascending sense
        message("adagio solution: ", paste(unname(tmp$rect), collapse=", "))
        #rect(tmp$rect[1], tmp$rect[2], tmp$rect[3], tmp$rect[4])
        pos <- c(x=if (x_reversed) tmp$rect[3] else tmp$rect[1],
                 y=if (y_reversed) tmp$rect[2] else tmp$rect[4]) # topleft corner in screen terms

    } # which method

    # return as named list to be used via `graphics::legend(pos, ...)`
    names(pos) <- c("x", "y")
    message("--> pos = ", paste(pos, collapse=", "))
    return(list(x=pos[1], y=pos[2]))

} # my_maxempty

# try to embed everything
my_embedFonts <- function(plotname) {

    # default grDevices::embedFonts():
    # gs -dNOPAUSE -dBATCH -q -dAutoRotatePages=/None -sDEVICE=pdfwrite -sOutputFile='/tmp/RtmpkdPC8c/Rembed662c878593840' 'embed_pdf.pdf'

    # -dEmbedAllFonts=true # does not solve symbol issue
    # -dSubsetFonts=true # does not solve symbol issue
    # -sFONTPATH='/usr/share/fonts/urw-base35' # path of StandardSymbolsPS.t1; does not solve symbol issue
    # --> `gs -h`: Search path: ...
    # -dPDFSETTINGS=/prepress
    gs <- Sys.which("gs")
    tmpfile <- tempfile("Rembed")
    cmd <- paste0(gs, " -dNOPAUSE -dBATCH -q -dAutoRotatePages=/None -sDEVICE=pdfwrite -dPDFSETTINGS=/prepress -sOutputFile='", tmpfile, "' '", plotname, "'")
    message("run `", cmd, "` ...")
    check <- system(cmd)
    if (check != 0) stop("asd")
    file.copy(tmpfile, plotname, overwrite=T)

} # my_embedFonts

# Get month names in specific locale
mymonth.name <- function(inds, locales=Sys.getlocale("LC_TIME")) {

    # https://stat.ethz.ch/pipermail/r-help/2004-May/051503.html

    if (any(!(inds %in% 1:12))) {
        stop("mymonth.name(): 'inds' must be in 1:12")
    }

    months <- vector("list", length=length(locales))
    names(months) <- locales

    # save system locale for later
    locale.bak <- Sys.getlocale("LC_TIME")

    for (i in 1:length(locales)) {

        # change locale is needed
        if (Sys.getlocale("LC_TIME") != locales[i]) {

            # check if locale can be changed; returns the locale (success) or "" (no success)
            status <- tryCatch(suppressWarnings(Sys.setlocale("LC_TIME", locales[i])),
                               error=function(e) e,
                               warning=function(w) w)
            if (status != "") Sys.setlocale("LC_TIME", locales[i])
        } # if locale change is necessary

        # only evaulate result if system has correct locale
        if (Sys.getlocale("LC_TIME") == locales[i]) {
            months[[i]] <- format(ISOdate(2004, inds, 1), "%B")
        }

    } # for i locales

    if (any(sapply(months, is.null))) {
        locale_avail <- system("localedef --list-archive", intern=T)
        if (length(locale_avail) > 0) {
            months[[i+1]] <- locale_avail
        }
        names(months)[i+1] <- "locale_avail"
    } # if any locales not successful

    # restore original locale if necessary
    if (Sys.getlocale("LC_TIME") != locale.bak) Sys.setlocale("LC_TIME", locale.bak)

    return(months)

} # mymonth.name function

# convert human readable size to bytes
# https://stackoverflow.com/questions/10910688/converting-kilobytes-megabytes-etc-to-bytes-in-r/49380514
# for byte2size use `utils:::format.object_size(<byte_integer>, units="auto")` (or gdata::humanReadable or R.utils::hsize)
size2byte <- function(string, val, unit) {
    if (missing(string)) { # val and unit given
        if (any(!is.finite(val)) || any(!is.character(unit))) stop("val must be finite and unit must be character")
    } else if (missing(val) && missing(unit)) {
        if (!is.character(string)) stop("`string` must be character, e.g. \"2.2T\"")
    } else {
        stop("provide either `string=\"2.2T\"` or `val=2.2, unit=\"T\"`")
    }
    if (missing(val) && missing(unit)) {
        val <- as.numeric(gsub('[[:alpha:]]', "", string))               # "2.2T" --> 2.2
        unit <- gsub("[[:punct:]]", "", gsub("[[:digit:]]", "", string)) # "2.2T" --> "T"; "440" --> ""
        inds <- which(unit == "")
        if (length(inds) > 0) unit[inds] <- "B" # todo: is this correct?!"
    }
    if (any(is.na(match(unit, c("B", "K", "M", "G", "T", "P"))))) {
        stop("`unit` must be one of \"B\", \"K\", \"M\", \"G\", \"T\" or \"P\"")
    }
    mult <- c("B"=1,  "K"=1024,  "M"=1024^2,  "G"=1024^3,  "T"=1024^4,  "P"=1024^5)
    return(val * unname(mult[unit]))
} # size2byte function

myErrorFun <- function() {
    # default: getOption("error") = NULL
    # weird bug: When running a script from the command line you will have to skip one or two traceback() calls
    # https://stackoverflow.com/questions/1445964/r-script-line-numbers-at-error
    # https://stackoverflow.com/questions/13116099/traceback-for-interactive-and-non-interactive-r-sessions
    # #traceback(2) #recover() #rlang::last_trace(); rlang::last_error(); # library(rlang)
    tmp <- base::.traceback(2)
    #tmp <- base::traceback(2)
    #message("str(tmp)")
    #print(str(tmp))
    if (!is.null(tmp) && # if e.g. not ctrl+c
        #regexpr("stop\\(", tmp[[1]]) != -1 && # if stop() was called last
        !is.null(srcref <- attr(tmp[[1]], "srcref"))) { # if attribute exists
        msg <- paste0("in line ", srcref[1], " in ", basename(attr(srcref, "srcfile")$filename))
        #message(msg) # not shown in non-interactive mode
        cat(msg, "\n") # shown in all modes
    } else {
        #message("str(tmp)")
        #print(str(tmp))
    }
}

mynews <- function(version=NULL) {
    if (is.null(version)) { # get current version
        versions <- paste0(R.version$major, ".", R.version$minor) # "4.6.1"
    } else { # version was provided
        if (!is.character(version)) stop("`version` must be character, e.g. \"4.6.1\"")
        message("`version` is null --> run `rversions::r_versions()` ...")
        versions <- rversions::r_versions()$version # "0.0" "0.1" ... "4.6.0" "4.6.1"
        if (version == "all") {
            # use all
        } else {
            ind <- grep(version, versions)
            if (length(ind) == 0) stop("provided `version` ", version, " not one of all available version:\n",
                                       paste(head(versions), collapse=", "), " ... ",
                                       paste(tail(versions), collapse=", "))
        }
    }
    for (vi in seq_along(versions)) {
        message("***********************************************************************\n",
                " version ", vi, "/", length(versions), "\n",
                "run `db <- utils::news(Version == \"", versions[vi], "\")$Text` ...")
        db <- utils::news(Version == versions[vi])$Text
        db <- gsub("\\\n", " ", db)
        message("R ", versions[vi], " news:")
        for (i in seq_along(db)) message(i, "/", length(db), ": ", db[i], "\n")
    } # for vi
} # mynews

get_triangle_height <- function(a=1, b=2, c=3) {
    s <- 1/2*(a+b+c)
    h_a <- 2/a * sqrt(s*(s-a)*(s-b)*(s-c))
    h_b <- 2/b * sqrt(s*(s-a)*(s-b)*(s-c))
    h_c <- 2/c * sqrt(s*(s-a)*(s-b)*(s-c))
    message("a=", a, ",b=", b, ",c=", c, "\n",
            "h_a = ", h_a, "\n",
            "h_b = ", h_b, "\n",
            "h_c = ", h_c)
} # get_triangle_height

# draw secret santa present lists; schrottwichteln
secret_santa_list <- function(persons=c("mat", "mer", "mal", "mec", "vol"), ndraw=1, verbose=F) {

    if (!is.character(persons)) stop("`persons` must be character")
    if (!is.finite(ndraw)) stop("`ndraw` must be finite")

    message("draw santa list ", ndraw, " times ...")
    for (i in seq_len(ndraw)) {

        # draw the samples
        senders <- sample(persons)
        recipients <- sample(persons)
        while (any(senders == recipients)) {
            recipients <- sample(persons)
        }

        # sort as in beginning
        inds <- rep(NA, times=length(persons))
        for (i in seq_along(persons)) {
            inds[i] <- which(recipients == persons[i])
        }
        recipients <- recipients[inds]
        senders <- senders[inds]

        # show result
        res <- paste0(recipients, ": ", senders)
        if (verbose) message(paste(res, collapse="\n"))

        # save result
        if (i == ndraw) {
            fout <- paste0("santa_", substr(paste(substr(persons, 1, 1), collapse=""), 1, 10), "_", format(Sys.time(), "%Y"), ".txt")
            message("save ", fout, ifelse(!verbose, " (if you want to print the result here, run with `verbose=T`)", ""))
            write(res, fout, sep="\n")
            cmd <- paste0("chmod 600 ", fout)
            message("run `", cmd, "` ...")
            system(cmd)
        } # if i == ndraw

    } # for i ndraw

} # secret_santa_list

check_mailhost <- function(mails="bla@example.com") {
    if (!is.character(mails)) stop("`mails` must be character")
    if (!is.vector(mails)) stop("`mails` must be vector")
    nslookup <- Sys.which("nslookup")
    if (nslookup == "") stop("could not find nsloopkup")
    mails <- as.list(mails)

    # get user and host of mail adress
    for (mi in seq_along(mails)) {
        tmp <- strsplit(mails[[mi]], "@")[[1]]
        if (length(tmp) != 2) stop("mails must be of format \"user@host\"")
        mails[[mi]] <- list(user=tmp[1], host=tmp[2])
    } # for mi

    for (mi in seq_along(mails)) {
        cmd <- paste0(nslookup, " -q=mx ", mails[[mi]]$host)
        message("******************************************************\n",
                "mail ", mi, "/", length(mails), ": ",
                mails[[mi]]$user, "@", mails[[mi]]$host,
                " --> run `", cmd, "` ...")
        nsl <- suppressWarnings(system(cmd, intern=T))
        inds <- c(which(nsl == "Non-authoritative answer:"),
                  which(nsl == "Authoritative answers can be found from:"))
        if (length(inds) == 2) { # success
            nsl <- nsl[(inds[1]+1):(inds[2]-1)]
            if (any(nsl == "")) nsl <- nsl[-which(nsl == "")]
            message("--> ok, host ", mails[[mi]]$host, " has ", length(nsl), " mail exchange server:")
            mails[[mi]]$server <- nsl
            mails[[mi]]$status <- T
        } else { # no success
            message("--> error, host ", mails[[mi]]$host, " has no mail exchange server:")
            mails[[mi]]$status <- F
        }
        print(nsl)
    } # for mi
} # check_mailhost

# from dirk eddelbuettel
isConnected <- function(site="https://www.example.com") {
    uoc <- function(site) {
        con <- url(site)                # need to assign so that we can close
        open(con)                       # in case of success we have a connection
        close(con)                      # ... so we need to clean up
    }
    suppressWarnings(!inherits(try(uoc(site), silent=T), "try-error"))
} # isConnected

# work time recording
work_time <- function(time_come=Sys.time()) {
    # 8:40 +7.8+0.5h = 16:58
    # 8:59 +7.8+0.5h = 17:17
    if (is.character(time_come)) {
        message("provided `time_come` = \"", time_come, "\" is character")
        if (grepl(":", time_come) && !grepl("-", time_come)) { # if only H:M was given, not y-m-d
            message("--> includes \":\" but no \"-\" --> assume that only %H:%M was given --> add current %Y-%m-%d to get full date --> ", appendLF=F)
            time_come <- paste0(format(Sys.time(), "%Y-%m-%d"), " ", time_come)
            message("\"", time_come, "\"")
        }
        message("--> try to convert \"", time_come, "\" to posix ...")
        time_come <- as.POSIXct(time_come)
    }
    if (!any(!is.na(match(class(time_come), "POSIXt")))) {
        stop("`time_come` must be of class `POSIXt`")
    }
    dt_0.5h <- difftime(as.POSIXct("2000-1-1 0:30"), as.POSIXct("2000-1-1 0:0"))
    dt_6h <- difftime(as.POSIXct("2000-1-1 6:00"), as.POSIXct("2000-1-1 0:0"))
    dt_7.8h <- difftime(as.POSIXct("2000-1-1 7:48"), as.POSIXct("2000-1-1 0:0"))
    time_go_6h <- seq.POSIXt(time_come, by=dt_6h, length.out=2)[2]
    time_go_6.5h <- seq.POSIXt(time_come, by=dt_6h+dt_0.5h, length.out=2)[2]
    time_go_7.8h <- seq.POSIXt(time_come, by=dt_7.8h, length.out=2)[2]
    time_go_8.3h <- seq.POSIXt(time_come, by=dt_7.8h+dt_0.5h, length.out=2)[2]
    message("come --> ", format(time_come, usetz=T), "\n",
            "--> go after 6h                 --> ", format(time_go_6h, usetz=T), "\n",
            "--> go after 6h + 0.5h          --> ", format(time_go_6.5h, usetz=T), "\n",
            "--> go after 7.8h               --> ", format(time_go_7.8h, usetz=T), "\n",
            "--> go after 7.8h + 0.5h = 8.3h --> ", format(time_go_8.3h, usetz=T))
} # work_time

# paste stuff that I always forget
myhelp <- function() {
	tmp <- c("   Built-in constants ...",
             "      LETTERS, letters, month.abb, month.name, pi",
             "   default fonts/encodings ...",
             "      pdfFonts(); encodings <- list.files(system.file(\"enc\", package=\"grDevices\"))",
             "      embed: grDevices::embedFonts(plotname, outfile=plotname)",
             "   non-default fonts: package \"extrafont\"",
             "      font_import() (loadfonts()), fonts(), font_install(\"fontcm\"), \"CM *\"",
             "      embed: extrafont::embed_fonts(plotname, outfile=plotname)",
             "      evince -> File -> Properties -> Fonts -> \"Embedded subset\"",
             "      library(extrafontdb) (reset)",
             "   available locales ...",
             "      locs <- system(\"locale -a\", intern=T)",
             "   read file with specific encoding ...",
             "      iconvlist <- iconvlist()",
             "   POSIX ...",
             "      d <- as.POSIXct(\"2000-01-30\", format=\"%Y-%m-%d\", tz=\"CET\") # = \"2000-01-30 CET\"",
             "      n <- as.numeric(d) # = 949186800",
             "      dd <- as.POSIXct(n, origin=\"1970-01-01\",tz=\"CET\") # = \"2000-01-30 CET\"",
             "          %d	Day of the month (decimal number)",
             "          %m	Month (decimal number)",
             "          %b	Month (abbreviated)",
             "          %B	Month (full name)",
             "          %y	Year (2 digit)",
             "          %Y	Year (4 digit)",
             "   Package options ...",
             "      install: install.packages(\"pkg\", lib=\"/path/\", configure.args=\"--help\")",
             "               install.packages(\"pkg\", lib=\"/path/\", configure.args=\"--with-pkg-lib=/path/ --with-pkg-include=\")",
             "               devtools::install_github(\"user/package\", args=\"--with-keep.source\")",
             "               withr::with_libpaths(new=\"libpath\", install_github(\"user/package\"))",
             "               https://cran.r-project.org/web/checks/check_summary_by_package.html",
             "               colorout:",
             "                  https://github.com/jalvesaq/colorout/releases or",
             "                  devtools::install_github(\"jalvesaq/colorout\")",
             "               ncdf.tools:",
             "                  install.packages(\"https://cran.r-project.org/src/contrib/Archive/ncdf.tools/ncdf.tools_0.7.1.295.tar.gz\", dependencies=T)",
             "               proj4:",
             "                  install.packages(\"proj4\", configure.args=\"--with-proj-include=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/include\")",
             "               rgdal:",
             "                  export LD_LIBRARY_PATH=/sw/rhel6-x64/gdal-2.1.3-gcc48/lib/:$LD_LIBRARY_PATH",
             "                  export LD_LIBRARY_PATH=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/lib/:$LD_LIBRARY_PATH",
             "                  install.packages(\"rgdal\", configure.args=\"--with-gdal-config=/sw/rhel6-x64/gdal-2.1.3-gcc48/bin/gdal-config --with-proj-include=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/include --with-proj-lib=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/lib\")",
             "               rgeos:",
             "                  export LD_LIBRARY_PATH=/sw/rhel6-x64/geos-3.6.1-gcc48/lib/:$LD_LIBRARY_PATH",
             "                  install.packages(\"rgeos\", configure.args=\"--with-geos-config=/sw/rhel6-x64/geos-3.4.2-gcc48/bin/geos-config\")",
             "               rJava:",
             "                  install default-jre on system, then `R CMD javareconf`",
             "                  better use a package without java-dependence: openxlsx or readxl",
             "               RNetCDF:",
             "                  export LD_LIBRARY_PATH=/albedo/soft/sw/spack-sw/netcdf-c/4.8.1-wucmueg/lib:$LD_LIBRARY_PATH",
             "                  install.packages(\"RNetCDF\")",
             "               s2 (intel compiler):",
             "                  module load R(intel) intel.compiler gcc",
             "                  withr::with_makevars(list(CXX11STD=\"-std=c++11\"), install.packages(\"s2\"))",
             "               sf:",
             "                  install.packages(\"sf\", configure.args=\"--with-gdal-config=/sw/rhel6-x64/gdal-2.1.3-gcc48/bin/gdal-config --with-proj-include=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/include --with-proj-lib=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/lib --with-geos-config=/sw/rhel6-x64/geos-3.6.1-gcc48/bin/geos-config\")",
             "                  maybe module load gdal",
             "               units:",
             "                  Sys.setenv(LD_LIBRARY_PATH=paste0(\"/sw/rhel6-x64/util/udunits-2.2.26-gcc64/lib:\", Sys.getenv(\"LD_LIBRARY_PATH\")))",
             "                  install.packages(\"units\", configure.args=\"--with-udunits2-include=/sw/rhel6-x64/util/udunits-2.2.26-gcc64/include --with-udunits2-lib=/sw/rhel6-x64/util/udunits-2.2.26-gcc64/lib\")",
             "                  maybe reinstall Rcpp",
             "      compile: R CMD build \"package directory\"",
             "               R CMD INSTALL -l \"lib\" \"pkg.tar.gz\"",
             "               install.packages(\"pkg.tar.gz\", repos=NULL)",
             "      load:    library(pkg, lib=\"lib\")",
             "      unload:  detach(package:pkg, unload=T)",
             "      update:  update.packages(lib=\"lib/to/update\", instlib=\"lib/to/put/updates\", ask=F, checkBuilt=T)",
             "               update.packages(instlib=.libPaths()[1], ask=F, checkBuilt=T)",
             "               old <- old.packages(lib=.libPaths()[1])",
             "               dtupdate::github_update(auto.install=T, ask=T, dependencies=T)",
             "      remove:  remove.packages(\"pkg\", lib=\"lib\")",
             "      which:   packageDescription(\"pkg\"); packageVersion(\"pkg\"); citation(\"pkg\"); find.package(\"pkg\"); maintainer(\"pkg\"); library(help=\"pkg\")",
             "      archive: https://cran.r-project.org/src/contrib/Archive",
             "      help:    https://cran.r-project.org/doc/FAQ/R-FAQ.html",
             "      data:    data(package=\"pkg\")",
             "   Functions ...",
             "      C-object infos: e.g. \"graphics:::C_image\"",
             "      S3: getAnywhere(fun or \"fun\"); methods(fun or \"fun\")",
             "      S4: showMethods(fun or \"fun\"); getMethods(fun or \"fun\")",
             "      .Internal/.Primitive: pryr::show_c_source, e.g. `show_c_source(.Internal(mean(x)))`",
             "      R source code: https://github.com/wch/r-source.git",
             "   Find R ...",
             "      executable: R.home()/bin/exec/R",
             "   Run R ...",
             "      in background:            $ Rscript script.r > test.log 2>&1 &",
             "      as script:                #!/usr/bin/env Rscript",
             "      without this ~/.Rprofile: $ R --no-init-file (or --vanilla)")
    message(paste0(tmp, collapse="\n"))
}

# works in combi with
#export LD_LIBRARY_PATH=/sw/rhel6-x64/gdal-2.1.3-gcc48/lib/:$LD_LIBRARY_PATH
#export LD_LIBRARY_PATH=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/lib/:$LD_LIBRARY_PATH
#install.packages("rgdal", configure.args=c("--with-gdal-config=/sw/rhel6-x64/gdal-2.1.3-gcc48/bin/gdal-config"
#                                           ,"--with-proj-lib=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/lib"
#                                           ,"--with-proj-include=/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/include"
#                                           ))

# works:
#install.packages("proj4", configure.args=c("PKG_LIBS=-L/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/lib"
#                                           ,"PKG_CPPFLAGS=-I/sw/rhel6-x64/graphics/proj4-4.9.3-gcc48/include"
#                                           ))

# works in combi with export LD_LIBRARY_PATH=/sw/rhel6-x64/util/udunits-2.2.26-gcc64/lib:$LD_LIBRARY_PATH:
#install.packages("units", configure.args=c("--with-udunits2-lib=/sw/rhel6-x64/util/udunits-2.2.26-gcc64/lib"
#                                           ,"--with-udunits2-include=/sw/rhel6-x64/util/udunits-2.2.26-gcc64/include"
#                                           ))


