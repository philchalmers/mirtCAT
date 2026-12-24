#' Generate a mirt object from population parameters
#' 
#' This function generates a \code{mirt} object from known population parameters, which is  
#' then passed to \code{\link{mirtCAT}} for running CAT applications.
#' 
#' @param parameters a matrix or data.frame of parameters corresponding to the model definitions
#'   listed in \code{\link[mirt]{mirt}}. Each row represents a unique item, while the 
#'   column names correspond to the respective parameter names. If a parameter is not relevant
#'   for a particular item/row then use \code{NA}'s as placeholders.
#'   
#'   The names are those used by \code{mirt} for the respective \code{itemtype}, which can be 
#'   seen with \code{mirt(..., pars = 'values')} or \code{coef()} (e.g., \code{'grsm'} 
#'   uses \code{a1, b1, b2, ..., c}). Slopes that are missing for 
#'   an item are set to 0 if the item has other slopes, \code{g}, \code{u}, \code{c}, 
#'   and \code{logS} are set to values where they have no effect, and parameters that \code{mirt} 
#'   fixes for identification (e.g., the \code{ak} values in \code{'gpcm'}) are left as they are. 
#'   An error is thrown if any other parameter is missing
#'   
#' @param itemtype a character vector indicating the type of item with which the parameters 
#'   refer. See the \code{itemtype} argument in \code{\link[mirt]{mirt}}. All itemtypes are 
#'   supported except for \code{'lca'} and \code{'crm'}, though note that \code{\link{mirtCAT}} 
#'   does not accept all of the remaining types (e.g., \code{'ULL'} and the count models).
#'   If only a single value is provided then all items types will be assumed identical
#'   
#' @param latent_means (optional) a numeric vector used to define the population latent mean
#'   structure. By default the mean structure is centered at a 0 vector
#' 
#' @param latent_covariance (optional) a matrix used to define the population 
#'   variance-covariance structure between the latent traits. By default the relationship is 
#'   assumed to be orthogonal standard normal (i.e., an identity matrix)
#'   
#' @param key scoring key required for nested-logit models, and used by \code{'mcm'} items. The values 
#'   refer to the observed responses, and therefore start at \code{min_category}. 
#'   See \code{\link[mirt]{mirt}} for details
#' 
#' @param min_category the value representing the lowest category index. By default this is 0,
#'   therefore the response suitable for the first category is 0, second is 1, and so on up to 
#'   \code{K - 1}
#' 
#' @param K (optional) an integer vector, or single value, indicating the number of response categories 
#'   for each item. By default this is determined from the names of the supplied parameters, 
#'   and is therefore only required when these do not depend on the number of categories 
#'   (e.g., \code{'btm'}, count, and user-defined items). \code{NA}s can be used for the other items
#'   
#' @param item_args a list of additional options for the items, passed to \code{\link[mirt]{mirt}} 
#'   (e.g., \code{list(monopoly.k = 2)}). Items are named \code{'Item.1'}, \code{'Item.2'}, 
#'   and so on. Rating scale items are placed in their own blocks unless \code{grsm.block} or 
#'   \code{rsm.block} are supplied
#'   
#' @param spline_args a named list of options for the spline items, passed to \code{\link[mirt]{mirt}}.
#'   Uses the same item names as \code{item_args}
#'   
#' @param customItems a named list of items created by \code{\link[mirt]{createItem}}, where the names are 
#'   used in \code{itemtype}. Parameters that are not supplied use the values stored in these objects
#' 
#' @export generate.mirt_object
#' @author Phil Chalmers \email{rphilip.chalmers@@gmail.com}
#' @references 
#' 
#' Chalmers, R., P. (2012). mirt: A Multidimensional Item Response Theory
#' Package for the R Environment. \emph{Journal of Statistical Software, 48}(6), 1-29.
#' \doi{10.18637/jss.v048.i06}
#' 
#' Chalmers, R. P. (2016). Generating Adaptive and Non-Adaptive Test Interfaces for 
#' Multidimensional Item Response Theory Applications. \emph{Journal of Statistical Software, 71}(5), 
#' 1-39. \doi{10.18637/jss.v071.i05}
#' @seealso \code{\link[mirt]{mirt}}, \code{\link{mirtCAT}}, \code{\link{generate_pattern}}
#' 
#' @examples
#' \dontrun{
#' 
#' ### build a unidimensional test with all 3PL items
#' 
#' nitems <- 50
#' a1 <- rlnorm(nitems, .2,.2)
#' d <- rnorm(nitems)
#' g <- rbeta(nitems, 20, 80)
#' 
#' pars <- data.frame(a1=a1, d=d, g=g)
#' head(pars)
#' 
#' obj <- generate.mirt_object(pars, '3PL')
#' coef(obj, simplify = TRUE)
#' plot(obj, type = 'trace')
#' 
#' ### build a two-dimensional test  
#' ## all graded items with 5 response categories
#' 
#' nitems <- 30
#' as <- matrix(rlnorm(nitems*2, .2, .2), nitems)
#' diffs <- t(apply(matrix(runif(nitems*4, .3, 1), nitems), 1, cumsum)) 
#' diffs <- -(diffs - rowMeans(diffs)) 
#' ds <- diffs + rnorm(nitems)
#' pars2 <- data.frame(as, ds)
#' colnames(pars2) <- c('a1', 'a2', paste0('d', 1:4))
#' head(pars2)
#' 
#' obj <- generate.mirt_object(pars2, 'graded')
#' coef(obj, simplify = TRUE)
#' 
#' ### unidimensional mixed-item test
#' 
#' library(plyr)
#' pars3 <- rbind.fill(pars, pars2) #notice the NA's where parameters do not exist
#' obj <- generate.mirt_object(pars3, itemtype = c(rep('2PL', 50), rep('graded', 30)))
#' coef(obj)
#' itemplot(obj, 51)
#' itemplot(obj, 1, drop.zeros=TRUE)
#' 
#' ### graded rating scale items with different numbers of categories
#' 
#' pars4 <- data.frame(a1 = c(1, 1.2, .8), b1 = c(1, .5, 1.5), b2 = c(-1, -.5, 0), 
#'                     b3 = c(NA, NA, -1))
#' obj <- generate.mirt_object(pars4, itemtype = 'grsm')
#' coef(obj)
#' 
#' }
generate.mirt_object <- function(parameters, itemtype, latent_means = NULL, 
                                 latent_covariance = NULL, key = NULL, 
                                 min_category = rep(0L, length(itemtype)), K = NULL,
                                 item_args = list(), spline_args = list(), customItems = NULL){
    if(missing(itemtype))
        stop('Must define an itemtype argument', call.=FALSE)
    if(missing(parameters))
        stop('Must define parameters argument', call.=FALSE)
    parameters <- as.matrix(parameters)
    nitems <- nrow(parameters)
    if(length(itemtype) == 1L)
        itemtype <- rep(itemtype, nitems)
    if(nitems != length(itemtype))
        stop('nrow(parameters) not equal to length(itemtype)', call.=FALSE)
    if(!is.numeric(parameters) || is.null(colnames(parameters)))
        stop('parameters must contain only numeric values and have column names', call.=FALSE)
    if(any(itemtype %in% c('lca', 'crm')))
        stop('lca and crm itemtypes are not supported', call.=FALSE)
    if(length(min_category) == 1L) min_category <- rep(min_category, nitems)
    if(is.null(key)) key <- rep(NA, nitems)
    if(length(key) != nitems)
        stop('key must have one element per item', call.=FALSE)
    if(is.null(K)) K <- NA
    if(length(K) == 1L) K <- rep(K, nitems)
    if(length(K) != nitems)
        stop('K must have length 1 or nrow(parameters)', call.=FALSE)
    itemnames <- paste0('Item.', seq_len(nitems))
    # items are only constrained within blocks when these are requested, so that different
    # rating scale items may have their own parameters and number of categories
    for(type in c('grsm', 'rsm')){
        block <- paste0(type, '.block')
        pick <- which(itemtype %in% c(type, paste0(type, 'IRT')))
        if(length(pick) && is.null(item_args[[block]]))
            item_args[[block]] <- replace(rep(NA_integer_, nitems), pick, seq_along(pick))
    }
    pars <- lapply(seq_len(nitems), function(i){
        x <- parameters[i, ]
        x[!is.na(x)]
    })

    # latent traits that each item loads on
    slope <- '^a([0-9]+)(_[0-9]+)?$'
    traits <- lapply(seq_len(nitems), function(i){
        x <- pars[[i]][grepl(slope, names(pars[[i]]))]
        # the traits with zero slopes are not part of the partially compensatory models
        if(itemtype[i] %in% c('PC1PL', 'PC2PL', 'PC3PL', 'PCgraded')) x <- x[x != 0]
        unique(as.integer(sub(slope, '\\1', names(x))))
    })
    nms <- grep(slope, colnames(parameters), value=TRUE)
    nfact <- max(1L, as.integer(sub(slope, '\\1', nms)))
    custom <- itemtype %in% names(customItems)
    noslopes <- lengths(traits) == 0L
    if(nfact > 1L && any(noslopes & !custom))
        stop(sprintf('No slope parameters were supplied for item(s): %s',
                     paste(which(noslopes & !custom), collapse=', ')), call.=FALSE)
    traits[noslopes] <- list(seq_len(nfact))

    # construct mirt inputs for a subset of the items
    call_mirt <- function(items, K, ...){
        # every category appears in the data so that the key refers to the observed responses.
        # The last category of count items is for the counts above those in the data
        top <- K - 1L - (itemtype[items] %in% c('poisson', 'rpcm', 'negbin', 'cmp'))
        dat <- sapply(seq_along(items), function(j)
            pmin(seq_len(max(K)) - 1L, top[j]) + min_category[items[j]])
        colnames(dat) <- itemnames[items]
        model <- sapply(seq_len(nfact), function(f){
            pick <- which(vapply(traits[items], function(x) f %in% x, logical(1L)))
            if(length(pick) == length(items)) pick <- paste0('1-', length(items))
            if(length(pick)) paste0('F', f, ' = ', paste(pick, collapse=',')) else 
                paste0('F', f, ' = 0')
        })
        args <- list(data=dat, model=mirt.model(paste(model, collapse='\n')), 
                     itemtype=itemtype[items], ..., rotate='none', verbose=FALSE,
                     technical=list(customK=K, warn=FALSE, message=FALSE))
        if(!all(is.na(key[items]))) args$key <- key[items]
        if(length(item_args)){
            opts <- subsetItemArgs(item_args, items, itemnames)
            # mirt requires blocks to be numbered consecutively
            for(block in intersect(names(opts), c('grsm.block', 'rsm.block')))
                opts[[block]] <- match(opts[[block]], unique(as.vector(na.omit(opts[[block]]))))
            # settings such as grsm.block are separate arguments in older versions of mirt
            if('item_args' %in% names(formals(mirt))) args$item_args <- opts
            else args <- c(args, opts)
        }
        if(length(spline_args)) args$spline_args <- subsetItemArgs(spline_args, items, itemnames)
        if(any(custom[items])) args$customItems <- customItems
        do.call(mirt, args)
    }
    # column is called 'parname' in newer versions of mirt, and 'name' in older versions
    parname <- function(sv) if('parname' %in% colnames(sv)) sv$parname else sv$name

    # find the number of categories for which mirt uses the supplied parameter names. Items 
    # with the same definition only have to be checked once
    if(anyNA(K)){
        ids <- vapply(seq_len(nitems), function(i)
            paste(c(deparse(list(itemtype[i], names(pars[[i]]), traits[[i]], key[i], min_category[i],
                                 item_args[[itemnames[i]]], spline_args[[itemnames[i]]],
                                 unname(subsetItemArgs(item_args[!(names(item_args) %in% 
                                     c(itemnames, 'grsm.block', 'rsm.block'))], i, itemnames))))), 
                  collapse=''), character(1L))
        for(id in unique(ids[is.na(K)])){
            i <- which(ids == id & is.na(K))[1L]
            get_names <- function(k){
                sv <- try(call_mirt(i, k, pars='values'), silent=TRUE)
                if(is(sv, 'try-error')) return(sv)
                parname(sv)[sv$item == itemnames[i]]
            }
            best <- -1L
            for(k in 2L:(length(pars[[i]]) + 2L)){
                tmp <- get_names(k)
                if(is(tmp, 'try-error')){
                    if(best < 0L) msg <- attr(tmp, 'condition')$message
                    next
                }
                matched <- sum(names(pars[[i]]) %in% tmp)
                if(matched > best){
                    best <- matched
                    bestK <- k
                    bestnames <- tmp
                }
                if(matched == length(pars[[i]])) break
            }
            if(best < 0L)
                stop(sprintf('Item %i (%s) could not be defined: %s', i, itemtype[i], msg), call.=FALSE)
            if(identical(bestnames, get_names(bestK + 1L)))
                stop(sprintf(paste0('The number of categories for item %i (%s) can not be determined ',
                                    'from its parameters. Please supply the K argument'), 
                             i, itemtype[i]), call.=FALSE)
            K[ids == id & is.na(K)] <- bestK
        }
    }
    K <- as.integer(K)

    sv <- call_mirt(seq_len(nitems), K, pars='values')
    svname <- parname(sv)
    if(anyNA(svname[sv$item != 'GROUP']))
        stop(sprintf('mirt does not provide all of the parameter names for item(s): %s', 
                     paste(which(itemnames %in% sv$item[is.na(svname)]), collapse=', ')), call.=FALSE)
    # estimated parameters that may be omitted because they have no effect at these values
    neutral <- c(g=0, u=1, c=0, logS=0)
    ignored <- character()
    rows <- split(seq_len(nrow(sv)), factor(sv$item, levels=itemnames))
    for(i in seq_len(nitems)){
        wch <- rows[[i]]
        loc <- match(svname[wch], names(pars[[i]]))
        value <- unname(pars[[i]][loc])
        omitted <- is.na(loc)
        pick <- omitted & sv$est[wch] & svname[wch] %in% names(neutral)
        value[pick] <- neutral[svname[wch][pick]]
        if(!noslopes[i]) value[omitted & grepl(slope, svname[wch])] <- 0
        # otherwise use the values that mirt fixes to identify the model. The starting values 
        # for estimated parameters are not meaningful, except those stored in custom items
        pick <- is.na(value)
        if(any(pick & sv$est[wch]) && !custom[i])
            stop(sprintf('Item %i (%s) is missing the following parameters: %s', i, itemtype[i],
                         paste(svname[wch][pick & sv$est[wch]], collapse=', ')), call.=FALSE)
        value[pick] <- sv$value[wch][pick]
        sv$value[wch] <- value
        ignored <- union(ignored, setdiff(names(pars[[i]]), svname[wch]))
    }
    if(length(ignored))
        warning('The following parameters do not exist for one or more items and were ignored: ',
                paste(ignored, collapse=', '), call.=FALSE)
    if(!is.null(latent_means))
        sv$value[sv$item == 'GROUP' & grepl('MEAN', svname)] <- as.numeric(latent_means)
    if(!is.null(latent_covariance)){
        if(!is.matrix(latent_covariance))
            stop('latent_covariance input must be a matrix', call.=FALSE)
        vals <- latent_covariance[lower.tri(latent_covariance, TRUE)]
        sv$value[sv$item == 'GROUP' & grepl('COV', svname)] <- vals
    }
    # mirt() requires fewer estimated parameters than response patterns, which small item 
    # banks may not have even though nothing is estimated
    if(sum(sv$est) >= prod(K) - 1) sv$est <- FALSE
    # the spline knots are placed according to the range of the quadrature grid
    quadpts <- if(any(itemtype %in% c('spline', 'monospline', 'btmspline'))) NULL else 1
    ret <- call_mirt(seq_len(nitems), K, pars=sv, TOL=NA, quadpts=quadpts)
    ret@Options$exploratory <- FALSE
    ret
}

# item_args and spline_args contain elements named after the items, and/or settings with 
# either one value or one value per item
subsetItemArgs <- function(args, items, itemnames){
    args <- args[!(names(args) %in% itemnames[-items])]
    lapply(stats::setNames(nm=names(args)), function(nm){
        x <- args[[nm]]
        if(nm %in% itemnames || is.matrix(x) || length(x) != length(itemnames)) return(x)
        x[items]
    })
}
