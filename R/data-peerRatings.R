#' Peer Ratings of Personality Traits
#'
#' Ratings of university students by other students on 57 traits, one row per
#' rating, from the first wave of a study of dormitory residents. Most raters
#' rated three people, and 281 of the 461 targets were rated by two or more, so
#' agreement between raters can be estimated with \code{\link{betweenR}}. Parts
#' of the study are reported in Wortman and Wood (2011) and Wortman et al.
#' (2014).
#'
#' @section Measures:
#' Raters were asked "How much do the traits describe [person assigned to
#' rate]?" and answered on a 7-point scale: 1 = extremely uncharacteristic, 2 =
#' very uncharacteristic, 3 = somewhat uncharacteristic, 4 = neither/equally
#' characteristic or uncharacteristic, 5 = somewhat characteristic, 6 = very
#' characteristic, 7 = extremely characteristic.
#'
#' Each trait was presented as a pair of adjectives, and its column name runs
#' the two together (\code{outgoingextraverted} is "outgoing, extraverted"). In
#' column order:
#' stylish/fashionable; outgoing/extraverted; energetic/active;
#' enthusiastic/excited; affectionate/passionate; funny/amusing;
#' intelligent/smart; skilled/talented; creative/artistic;
#' brave/fearless; complex/deep; great/wonderful; prominent/well-known;
#' extraordinary/exceptional; awkward/clumsy; short-tempered/impatient;
#' crabby/grouchy; bashful/shy; tense/nervous; lonely/lonesome;
#' sad/unhappy; angry/hostile; weird/strange; unreliable/undependable;
#' cruel/abusive; unsympathetic/unfriendly; unstable/disturbed;
#' annoying/aggravating; insulting/offensive; controlling/dominant;
#' conceited/egotistical; messy/sloppy; organized/efficient;
#' confident/self-assured; competent/capable; level-headed/sensible;
#' dependable/reliable; calm/relaxed; satisfied/secure;
#' cheerful/good-humored; happy/joyful; narrow-minded/close-minded;
#' truthful/honest; kind-hearted/caring; well-liked/likeable;
#' thankful/grateful; courteous/polite; supportive/encouraging;
#' bold/assertive; childish/immature; accomplished/successful;
#' dumb/stupid; loud/noisy; traditional/conventional; bad/immoral;
#' insecure/unsure; ashamed/guilt-prone.
#'
#' @section Preparation:
#' The ID numbers are random and have no connection to those used in the study.
#' A person has the same number as a rater and as a target. The rows are in
#' random order.
#'
#' The raw file had 1,016 rows. Left out are 12 rows without any trait rating
#' and 49 with the same answer to every trait. Where the same rater had rated
#' the same target twice, only the more complete rating was kept, or the first
#' if both were equally complete (3 rows left out). Another 12 rows that give
#' one answer to 50 or more of the traits are still included. Four questions
#' about the rater's relationship with the target are not included.
#'
#' @format A data frame with 952 rows and 59 columns:
#' \describe{
#'   \item{rater}{ID of the person who made the ratings (355 raters).}
#'   \item{target}{ID of the person rated (461 targets). Nobody rated
#'     themselves.}
#'   \item{stylishfashionable, outgoingextraverted, energeticactive,
#'     enthusiasticexcited, affectionatepassionate, funnyamusing,
#'     intelligentsmart, skilledtalented, creativeartistic,
#'     bravefearless, complexdeep, greatwonderful, prominentwellknown,
#'     extraordinaryexceptional, awkwardclumsy, shorttemperedimpatient,
#'     crabbygrouchy, bashfulshy, tensenervous, lonelylonesome,
#'     sadunhappy, angryhostile, weirdstrange, unreliableundependable,
#'     cruelabusive, unsympatheticunfriendly, unstabledisturbed,
#'     annoyingaggravating, insultingoffensive, controllingdominant,
#'     conceitedegotistical, messysloppy, organizedefficient,
#'     confidentselfassured, competentcapable, levelheadedsensible,
#'     dependablereliable, calmrelaxed, satisfiedsecure,
#'     cheerfulgoodhumored, happyjoyful, narrowmindedcloseminded,
#'     truthfulhonest, kindheartedcaring, welllikedlikeable,
#'     thankfulgrateful, courteouspolite, supportiveencouraging,
#'     boldassertive, childishimmature, accomplishedsuccessful,
#'     dumbstupid, loudnoisy, traditionalconventional, badimmoral,
#'     insecureunsure, ashamedguiltprone}{The 57 trait ratings,
#'     1 to 7. \code{NA} where the rater gave no answer.}
#' }
#'
#' @references
#' Wortman, J., & Wood, D. (2011). The personality traits of liked people.
#' \emph{Journal of Research in Personality, 45}(6), 519--528.
#'
#' Wortman, J., Wood, D., Furr, R. M., Fanciullo, J., & Harms, P. D. (2014).
#' The relationship between actual and perceived similarity. \emph{Journal of
#' Research in Personality, 49}, 31--46.
#'
#' @source Collected in 2008. The raw file is not distributed with the package.
#' @seealso \code{\link{betweenR}} and \code{\link{nFK}}.
#' @examples
#' table(table(peerRatings$target))   # number of raters per target
#'
#' # Agreement between two raters, and correlations across different raters
#' traits <- c("dependablereliable", "organizedefficient",
#'             "kindheartedcaring", "outgoingextraverted")
#' fit <- betweenR(peerRatings, traits, between = "target", across = "rater")
#' round(fit$r, 2)
#'
#' # How much could one rater's ratings of these traits predict?
#' nFK(fit$r)$nFK
"peerRatings"
