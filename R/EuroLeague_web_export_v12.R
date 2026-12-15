# EuroLeague v12 (FANTASY POINTS) - WEB EXPORT
# Reads the files produced by run_euroleague_next_round() (NO training, NO API calls)
# and writes the interactive page: <site_dir>/index.html (self-contained) + data.json.
#
#   source('EuroLeague_web_export_v12.R')
#   export_euroleague_web(output_dir, site_dir, template_file)
#
# Sheets are read by POSITION (not by Hebrew name) so this works in any R locale.
# Positions follow the `sheets` vector in build_euroleague_2026_27().

EL_SHEET <- list(opp_season=1, opp_last5=2, all_candidates=8, player_avgs=10, next_fixtures=11, backtest=15)

el_web_format_name <- function(x) {
  # "VEZENKOV, SASHA" -> "Sasha Vezenkov"
  cap <- function(s) {
    s <- tolower(trimws(s))
    gsub("(^|[ \\-'.])([a-z])", "\\1\\U\\2", s, perl=TRUE)
  }
  vapply(x, function(n) {
    p <- strsplit(n, ',', fixed=TRUE)[[1]]
    if (length(p) >= 2) paste(cap(paste(p[-1], collapse=' ')), cap(p[1])) else cap(n)
  }, character(1), USE.NAMES=FALSE)
}

el_web_components <- function(d, w) {
  # Exact re-implementation of predict_score(), split into its components.
  sign <- ifelse(d$Venue == 'Home', 1, -1)
  base <- (1-w[['PlayerLast5Weight']])*d$AvgPIR + w[['PlayerLast5Weight']]*d$Last5AvgPIR
  mraw <- (1-w[['OpponentLast5Weight']])*d$MatchupSeasonFactor +
          w[['OpponentLast5Weight']]*d$MatchupLast5Factor
  matchup <- pmax(.10, 1 + w[['OpponentStrength']]*(mraw-1))
  mcomb <- (1-w[['Last5MinutesWeight']])*d$MinutesRatio + w[['Last5MinutesWeight']]*d$Last5MinutesRatio
  minf <- 1 - w[['MinutesPenalty']]*(1-mcomb)
  home <- exp(w[['HomeAdvantage']]*sign)
  data.frame(base=base, mraw=mraw, matchup=matchup, mcomb=mcomb, minf=minf,
             home=home, score=base*matchup*minf*home)
}

el_web_calibration <- function(hist, score_col) {
  # Maps a model Score to an expected PIR (given the player plays >= 1 minute),
  # fitted on the 2026/27 out-of-sample backtest rows. Refreshed every round.
  ok <- hist$CleanEligible %in% c(TRUE, 'TRUE') & is.finite(hist$PIR) & is.finite(hist[[score_col]])
  h <- hist[ok,,drop=FALSE]
  if (nrow(h) < 50) return(list(a=0, b=1, lo=NA_real_, hi=NA_real_, n=nrow(h), r2=NA_real_))
  m <- stats::lm(h$PIR ~ h[[score_col]])
  r <- stats::resid(m)
  list(a=unname(coef(m)[1]), b=unname(coef(m)[2]),
       lo=unname(stats::quantile(r, .10)), hi=unname(stats::quantile(r, .90)),
       n=nrow(h), r2=summary(m)$r.squared)
}

# ---- sport5 fantasy prices --------------------------------------------------
# Players are matched to EuroLeague by club + shirt number (validated: ~95% matched;
# the rest are fringe players missing from the EuroLeague roster).
EL_S5_TEAMS <- c('אנדולו אפס'='IST','באסקוניה'='BAS','הכוכב האדום'='RED','דובאי'='DUB','מילאנו'='MIL',
  'ברצלונה'='BAR','באיירן מינכן'='MUN',"פנרבחצ'ה"='ULK','הפועל ת"א'='HTA','וילרבאן'='ASV',
  'מכבי ת"א'='TEL','אולימפיאקוס'='OLY','פנאתינייקוס'='PAN','פריז באסקט'='PRS','פרטיזן בלגרד'='PAR',
  'ריאל מדריד'='MAD','ולנסיה'='PAM','וירטוס בולוניה'='VIR',"ז'לגיריס קובנה"='ZAL','בשיקטש'='BES')
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
# fallback by the fantasy site's team id (stable; names can change or even come back empty, as Besiktas did)
EL_S5_IDS <- c('216'='IST','218'='BAS','219'='RED','220'='DUB','221'='MIL','222'='BAR','223'='MUN','224'='ULK',
  '225'='HTA','226'='ASV','227'='TEL','228'='OLY','229'='PAN','230'='PRS','231'='PAR','232'='MAD','233'='PAM',
  '234'='VIR','235'='ZAL','295'='BES')
el_web_prices <- function(season='E2026') {
  get1 <- function(u) { r <- tryCatch(httr::GET(u, httr::timeout(40), httr::user_agent('EuroLeague-R/2.0')), error=identity)
    if (inherits(r,'error') || httr::status_code(r) != 200) return(NULL)
    tryCatch(jsonlite::fromJSON(httr::content(r,'text',encoding='UTF-8'), simplifyVector=FALSE), error=function(e) NULL) }
  get <- function(u) { for (k in 1:5) { x <- get1(u); if (!is.null(x)) return(x); Sys.sleep(20*k) }; NULL }   # 5 tries, longer waits (rate limits)
  lg <- get('https://dreamteam.sport5.co.il/api/Leagues/GetLeagues')
  sid <- NULL
  for (l in lg$data) if (identical(l$urlName, 'fantasyeuroleague')) sid <- l$currentSeasonId
  if (is.null(sid)) { message('Prices: fantasy league not found'); return(NULL) }
  tp <- get(paste0('https://dreamteam.sport5.co.il/api/Players/GetTeamsAndPlayers?seasonId=', sid))
  pe <- get(paste0('https://api-live.euroleague.net/v2/competitions/E/seasons/', season, '/people?limit=2000&offset=0'))
  if (is.null(tp) || is.null(pe)) { message('Prices: download failed'); return(NULL) }
  pe <- if (!is.null(pe$data)) pe$data else pe
  key <- function(code, dorsal) paste(code, trimws(as.character(dorsal)), sep='#')
  pl <- Filter(function(p) identical(p$type, 'J'), pe)
  name_by <- setNames(vapply(pl, function(p) p$person$name, ''), vapply(pl, function(p) key(p$club$code, p$dorsal), ''))
  club_by <- setNames(vapply(pe, function(p) p$club$name, ''), vapply(pe, function(p) p$club$code, ''))
  coach_by <- unlist(lapply(Filter(function(p) identical(p$type, 'E'), pe), function(p) setNames(p$person$name, p$club$code)))
  out <- list()
  for (t in tp$data) {
    code <- unname(EL_S5_TEAMS[enc2utf8(t$name %||% '')])
    if (!length(code) || is.na(code)) code <- unname(EL_S5_IDS[as.character(t$id)])
    if (!length(code) || is.na(code)) { message('Prices: unknown team ', t$name, ' (id ', t$id, ')'); next }
    for (p in t$players) {
      coach <- identical(as.integer(p$position), 4L)
      raw <- if (coach) unname(coach_by[code]) else unname(name_by[key(code, p$shirtNumber)])
      out[[length(out)+1L]] <- data.frame(raw=if (length(raw) && !is.na(raw)) raw else NA_character_,
        team=unname(club_by[code]), he=p$name, price=p$price/1e6, s5id=p$id, s5team=t$id,
        logo=if (!is.null(t$teamLogoPath)) t$teamLogoPath else NA_character_,
        lastRound=if (!is.null(p$lastRoundPlayerStats$roundId)) p$lastRoundPlayerStats$roundId else NA_integer_,
        s5pos=c('Guard','Forward','Center','Coach')[as.integer(p$position)],
        injured=isTRUE(p$injuredStatus > 0) || isTRUE(p$missingStatus > 0), stringsAsFactors=FALSE)
    }
  }
  res <- do.call(rbind, out)
  message('Prices: ', nrow(res), ' entries, ', sum(!is.na(res$raw)), ' matched to EuroLeague')
  # EuroLeague headshots for every rostered player (used by the court view and the comparison)
  img <- function(p) { u <- p$images$headshot; if (is.null(u)) u <- p$person$images$headshot; if (is.null(u)) NA_character_ else u }
  attr(res, 'images') <- data.frame(raw=vapply(pl, function(p) p$person$name, ''),
    team=vapply(pl, function(p) unname(club_by[p$club$code]), ''), img=vapply(pl, img, ''), stringsAsFactors=FALSE)
  res
}

# Hits per round: predicted top K (model) vs actual top K among ALL players who played that round.
el_web_round_hits <- function(hist, raw) {
  if (!nrow(hist) || !nrow(raw)) return(list())
  game_round <- unique(hist[,c('Game','Round')])
  raw$Round <- game_round$Round[match(as.character(raw$Game), as.character(game_round$Game))]
  lapply(sort(unique(hist$Round)), function(r) {
    h <- hist[hist$Round == r,,drop=FALSE]; a <- raw[raw$Round %in% r,,drop=FALSE]
    a <- a[order(-a$PIR),,drop=FALSE]
    act_key <- paste(a$Player, a$Team)
    hits <- function(score_col) setNames(lapply(c(10,30,50), function(k) {
      th <- a$PIR[min(k, nrow(a))]
      top_act <- act_key[a$PIR >= th]
      top_pred <- head(paste(h$Player, h$Team)[order(-h[[score_col]], -h$AvgMinutes)], k)
      sum(top_pred %in% top_act) }), c('t10','t30','t50'))
    list(round=r, n_played=nrow(a), m1=hits('FixedScore'), m2=hits('WalkForwardScore'))
  })
}

export_euroleague_web <- function(output_dir, site_dir, template_file,
                                  schedule=NULL, extra_meta=list(),
                                  trained_model_file=NULL) {
  for (pkg in c('jsonlite','openxlsx'))
    if (!requireNamespace(pkg, quietly=TRUE)) install.packages(pkg, repos='https://cloud.r-project.org')
  if (is.null(trained_model_file))
    trained_model_file <- file.path(output_dir, 'EuroLeague_historical_models_2024_2026_v12_fantasy.rds')
  xlsx <- file.path(output_dir, 'EuroLeague_2026-27_FP_real_data.xlsx')
  if (!file.exists(xlsx)) stop('Missing ', xlsx, ' - run run_euroleague_next_round() first')
  dir.create(site_dir, recursive=TRUE, showWarnings=FALSE)

  artifact <- readRDS(trained_model_file)
  W <- list(artifact$weights, artifact$walk_weights)

  read_sheet <- function(i) tryCatch(openxlsx::read.xlsx(xlsx, i), error=function(e) data.frame())
  cand <- read_sheet(EL_SHEET$all_candidates)
  avgs <- read_sheet(EL_SHEET$player_avgs)
  fixt <- read_sheet(EL_SHEET$next_fixtures)
  hist <- read_sheet(EL_SHEET$backtest)
  if (!nrow(avgs)) stop('Player averages sheet is empty')
  if (nrow(cand) && !all(c('Score','Score_WalkForward','MatchupSeasonFactor') %in% names(cand)))
    stop('Unexpected candidates sheet layout - sheet order changed?')

  # ---- model components, ranks and PIR predictions --------------------------
  calib <- list(m1=el_web_calibration(hist, 'FixedScore'),
                m2=el_web_calibration(hist, 'WalkForwardScore'))
  model_rows <- list()
  if (nrow(cand)) {
    for (k in 1:2) {
      comp <- el_web_components(cand, W[[k]])
      target <- if (k == 1) cand$Score else cand$Score_WalkForward
      if (max(abs(comp$score - target)) > 1e-6)
        warning('Model ', k, ' component re-computation differs from R output (max diff ',
                signif(max(abs(comp$score-target)),3), '); using R output score.')
      comp$score <- target
      ord <- order(-comp$score, -cand$AvgMinutes, cand$Player)
      comp$rank <- integer(nrow(cand)); comp$rank[ord] <- seq_along(ord)
      cb <- calib[[k]]
      comp$pir <- cb$a + cb$b*comp$score
      comp$pir_lo <- comp$pir + cb$lo
      comp$pir_hi <- comp$pir + cb$hi
      model_rows[[k]] <- comp
    }
  }
  cand_key <- paste(cand$Player, cand$Team, sep='||')

  # ---- next fixtures per team (also for players who are not ranked) ---------
  fx_by_team <- if (nrow(fixt)) split(fixt, fixt$Team) else list()

  # ---- projections for the next 5 rounds (Model 2) ------------------------
  # Player features stay as today; the opponent factor and the venue are recomputed for each
  # future fixture from the current opponent-by-position numbers (same formula as the model).
  fut_rounds <- integer(); fut_fx <- list()
  if (!is.null(schedule) && nrow(fixt)) {
    R0 <- suppressWarnings(min(schedule$Round[schedule$Game %in% as.character(fixt$Game)]))
    if (is.finite(R0)) {
      fut_rounds <- R0:(R0 + 4)
      for (r in fut_rounds) {
        g <- schedule[schedule$Round == r,,drop=FALSE]
        fut_fx[[as.character(r)]] <- rbind(
          data.frame(Team=g$Home, Opponent=g$Away, Venue='Home', stringsAsFactors=FALSE),
          data.frame(Team=g$Away, Opponent=g$Home, Venue='Away', stringsAsFactors=FALSE))
      }
    }
  }
  opp_season <- read_sheet(1); opp_recent <- read_sheet(2)
  if (nrow(opp_season)) names(opp_season)[1] <- 'Team'
  if (nrow(opp_recent)) names(opp_recent)[1] <- 'Team'
  raw_base <- tryCatch(utils::read.csv(file.path(output_dir, 'EuroLeague_2026-27_players.csv'), fileEncoding='UTF-8'), error=function(e) NULL)
  pos_base <- if (!is.null(raw_base)) sapply(c('Guard','Forward','Center'), function(q) {
    d <- raw_base[raw_base$Position == q,,drop=FALSE]; sum(d$PIR_x_Minutes)/sum(d$Minutes) }) else NULL
  w2 <- W[[2]]; cb2 <- calib$m2
  future_fp <- function(j, team, pos, avg) {
    if (!length(fut_rounds)) return(NULL)
    vapply(fut_rounds, function(r) {
      fx <- fut_fx[[as.character(r)]]; k <- match(team, fx$Team)
      if (is.na(k)) return(0)                                   # no game for the team that round
      if (is.na(j) || is.null(pos_base)) return(if (is.finite(avg)) round(avg, 1) else 0)
      opp <- fx$Opponent[k]; so <- opp_season[[pos]][match(opp, opp_season$Team)]
      re <- if (nrow(opp_recent)) opp_recent[[pos]][match(opp, opp_recent$Team)] else NA
      if (!is.finite(so)) return(round(model_rows[[2]]$pir[j], 1))
      if (!is.finite(re)) re <- so
      msf <- max(.65, min(1.35, so/pos_base[[pos]])); ml5 <- max(.65, min(1.35, re/pos_base[[pos]]))
      mraw <- (1-w2[['OpponentLast5Weight']])*msf + w2[['OpponentLast5Weight']]*ml5
      matchup <- max(.10, 1 + w2[['OpponentStrength']]*(mraw-1))
      home <- exp(w2[['HomeAdvantage']] * ifelse(fx$Venue[k] == 'Home', 1, -1))
      score <- model_rows[[2]]$base[j] * matchup * model_rows[[2]]$minf[j] * home
      round(cb2$a + cb2$b*score, 1)
    }, numeric(1))
  }

  # ---- component model (cm/component_model.py): the site's forecast unless EL_MODEL=old ----------
  # Replaces Model 2's points, ranks, range and 5-round projections; ignored if it projects other rounds.
  cm_file <- file.path(output_dir, 'component_predictions.json')
  CM <- if (Sys.getenv('EL_MODEL', 'component') != 'old' && file.exists(cm_file))
          tryCatch(jsonlite::fromJSON(cm_file, simplifyVector=FALSE), error=function(e) NULL) else NULL
  if (!is.null(CM) && (!length(fut_rounds) || !identical(as.integer(unlist(CM$rounds))[1], as.integer(fut_rounds[1])))) {
    message('Component model projects round ', unlist(CM$rounds)[1], ', page needs ', fut_rounds[1], ' - old model used')
    CM <- NULL
  }
  if (!is.null(CM) && nrow(cand)) {
    cmp <- vapply(cand_key, function(k) { x <- CM$players[[k]]; if (is.null(x)) NA_real_ else as.numeric(x$fut[[1]]) }, 0)
    ok <- is.finite(cmp); m2 <- model_rows[[2]]
    m2$pir[ok] <- cmp[ok]; m2$score[ok] <- cmp[ok]                 # the score is the expected points
    ord <- order(-m2$pir, -cand$AvgMinutes, cand$Player); m2$rank[ord] <- seq_along(ord)
    m2$pir_lo <- m2$pir + as.numeric(CM$resid$lo); m2$pir_hi <- m2$pir + as.numeric(CM$resid$hi)
    for (col in c('base','mraw','matchup','mcomb','minf','home')) m2[[col]] <- NA_real_
    model_rows[[2]] <- m2
    message('Component model: ', sum(ok), '/', length(ok), ' ranked players projected')
  }
  # who is ranked with the component model: >= 3 games with the current team, >= 5 expected minutes,
  # a game in the coming round (the model's own rule; tested on 2026/27 rounds 6-12)
  cm_rank <- NULL; cm_pir <- NULL
  if (!is.null(CM)) {
    el <- Filter(function(x) isTRUE(x$eligible), CM$players)
    cm_pir <- sort(vapply(el, function(x) as.numeric(x$fut[[1]]), 0), decreasing=TRUE)
    cm_rank <- setNames(seq_along(cm_pir), names(cm_pir))
    message('Component model: ', length(cm_rank), ' players ranked')
  }

  pos_he <- c(Guard='גארד', Forward='פורוורד', Center='סנטר')
  num <- function(x, d=3) if (is.null(x) || !length(x) || !is.finite(x)) NULL else round(x, d)

  prices <- tryCatch(el_web_prices(), error=function(e) { message('Prices failed: ', conditionMessage(e)); NULL })
  old_site <- file.path(site_dir, 'data.json')
  old_data <- if (is.null(prices) && file.exists(old_site)) tryCatch(jsonlite::fromJSON(old_site, simplifyVector=FALSE), error=function(e) NULL) else NULL
  if (!is.null(old_data)) message('Prices: keeping the previous page prices and coaches')
  old_px <- if (!is.null(old_data)) setNames(old_data$players, vapply(old_data$players, function(q) paste(q$raw, q$team, sep='||'), '')) else list()
  # Did the player appear (>0 minutes) in any of his team's last 3 games?
  raw_all <- tryCatch(utils::read.csv(file.path(output_dir, 'EuroLeague_2026-27_players.csv'),
                                      fileEncoding='UTF-8', stringsAsFactors=FALSE), error=function(e) NULL)
  last3_played <- function(player, team) {
    if (is.null(raw_all)) return(NA)
    g <- unique(raw_all$Game[raw_all$Team == team])
    ord <- if (!is.null(schedule)) order(schedule$Utc[match(as.character(g), schedule$Game)], decreasing=TRUE)
           else order(suppressWarnings(as.numeric(g)), decreasing=TRUE)
    last3 <- head(g[ord], 3)
    any(raw_all$Player == player & raw_all$Team == team & raw_all$Game %in% last3)
  }
  players <- vector('list', nrow(avgs))
  for (i in seq_len(nrow(avgs))) {
    a <- avgs[i,]
    key <- paste(a$Player, a$Team, sep='||')
    j <- match(key, cand_key)
    fx <- fx_by_team[[a$Team]]
    p <- list(id=i, raw=a$Player, name=el_web_format_name(a$Player), team=a$Team,
              pos=a$Position, pos_he=unname(pos_he[a$Position]),
              games=a$Games, avg=num(a$AvgPIR,2), l5=num(a$Last5AvgPIR,2), l5n=a$Last5GamesUsed,
              min=num(a$AvgMinutes,1), l5min=num(a$Last5AvgMinutes,1),
              opp=if (!is.null(fx)) fx$Opponent[1] else NULL,
              venue=if (!is.null(fx)) fx$Venue[1] else NULL,
              date=if (!is.null(fx)) as.character(fx$Date[1]) else NULL,
              ranked=!is.na(j))
    if (isFALSE(last3_played(a$Player, a$Team))) p$out3 <- TRUE
    cmx <- if (!is.null(CM)) CM$players[[key]] else NULL
    p$fut <- if (!is.null(cmx)) as.numeric(unlist(cmx$fut)) else future_fp(j, a$Team, a$Position, a$AvgPIR)
    if (!is.null(cmx)) p$cm <- list(min=cmx$min, e=cmx$e, p_dd=cmx$p_dd, p_td=cmx$p_td)
    if (!is.null(cmx) && !is.null(cmx$cmr)) p$cmr <- cmx$cmr   # breakdown per projected round (NULL = no game)
    if (!is.null(cmx) && !is.null(cmx$h2h)) p$h2h <- cmx$h2h      # history vs the next opponent (5 seasons)
    if (!is.null(prices)) {
      q <- which(prices$raw == a$Player & prices$team == a$Team)[1]
      if (is.na(q)) q <- which(prices$raw == a$Player)[1]
      if (!is.na(q)) { p$price <- prices$price[q]; p$he <- prices$he[q]; p$s5pos <- prices$s5pos[q]
                       p$injured <- prices$injured[q]; p$s5id <- prices$s5id[q] }
      im <- attr(prices, 'images')
      q2 <- which(im$raw == a$Player & im$team == a$Team)[1]; if (is.na(q2)) q2 <- which(im$raw == a$Player)[1]
      if (!is.na(q2) && !is.na(im$img[q2])) p$img <- im$img[q2]
    } else if (!is.null(old_px[[key]])) {
      o <- old_px[[key]]
      for (f in c('price','he','s5pos','injured','s5id','img')) if (!is.null(o[[f]])) p[[f]] <- o[[f]]
    }
    if (!is.null(cm_rank)) {
      rk <- unname(cm_rank[key]); p$ranked <- !is.na(rk)
      if (!is.na(j)) { c1 <- cand[j,]
        p$inputs <- list(msf=num(c1$MatchupSeasonFactor,4), ml5f=num(c1$MatchupLast5Factor,4),
                         mr=num(c1$MinutesRatio,4), l5mr=num(c1$Last5MinutesRatio,4)) }
      if (!is.na(rk)) {
        v <- cm_pir[[key]]
        mm <- list(score=num(v), rank=rk, pir=num(v,1), lo=num(v + as.numeric(CM$resid$lo),1), hi=num(v + as.numeric(CM$resid$hi),1))
        p$m <- list(mm, mm)
      } else {
        cx <- CM$players[[key]]
        p$reason <- if (is.null(cx) || cx$games_team < 3) 'פחות מ-3 הופעות בקבוצה הנוכחית' else
                    if (cx$min < 5) 'פחות מ-5 דקות צפויות' else
                    if (is.null(fx)) 'לקבוצה אין משחק במחזור הקרוב' else 'לא עומד בתנאי הזכאות של המודל'
      }
    } else if (!is.na(j)) {
      c1 <- cand[j,]
      p$inputs <- list(msf=num(c1$MatchupSeasonFactor,4), ml5f=num(c1$MatchupLast5Factor,4),
                       mr=num(c1$MinutesRatio,4), l5mr=num(c1$Last5MinutesRatio,4))
      p$m <- lapply(1:2, function(k) {
        r <- model_rows[[k]][j,]
        list(score=num(r$score), rank=r$rank, pir=num(r$pir,1),
             lo=num(r$pir_lo,1), hi=num(r$pir_hi,1),
             base=num(r$base), mraw=num(r$mraw,4), matchup=num(r$matchup,4),
             mcomb=num(r$mcomb,4), minf=num(r$minf,4), home=num(r$home,4))
      })
    } else {
      p$reason <- if (a$Games < 5) 'פחות מ-5 הופעות בקבוצה הנוכחית' else
                  if (is.finite(a$AvgMinutes) && a$AvgMinutes < 10) 'ממוצע דקות נמוך מ-10' else
                  if (is.null(fx)) 'לקבוצה אין משחק במחזור הקרוב' else
                  'לא עומד בתנאי הזכאות של המודל'
    }
    players[[i]] <- p
  }

  # ---- fixtures of the coming round ----------------------------------------
  fixtures <- list()
  if (!is.null(schedule) && nrow(schedule) && nrow(fixt)) {
    rnd <- unique(schedule$Round[schedule$Game %in% as.character(fixt$Game)])
    rnd <- rnd[is.finite(rnd)]
    if (length(rnd)) {
      s <- schedule[schedule$Round == min(rnd),,drop=FALSE]
      s <- s[order(s$Utc, suppressWarnings(as.numeric(s$Game))),,drop=FALSE]
      fixtures <- lapply(seq_len(nrow(s)), function(i) list(
        game=s$Game[i], round=s$Round[i], date=s$Date[i],
        utc=if (!is.na(s$Utc[i])) format(s$Utc[i], '%Y-%m-%dT%H:%M:%SZ', tz='UTC') else NULL,
        home=s$Home[i], away=s$Away[i], played=isTRUE(s$Played[i])))
      extra_meta$next_round <- min(rnd)
    }
  }
  if (!length(fixtures) && nrow(fixt)) {
    h <- fixt[fixt$Venue == 'Home',,drop=FALSE]
    h <- h[order(h$Date, suppressWarnings(as.numeric(h$Game))),,drop=FALSE]
    fixtures <- lapply(seq_len(nrow(h)), function(i) list(
      game=as.character(h$Game[i]), date=as.character(h$Date[i]),
      home=h$Team[i], away=h$Opponent[i], played=FALSE))
  }

  # ---- backtest summary (2026/27 out-of-sample, conditional on playing) -----
  backtest <- list()
  rc_file <- file.path(output_dir, 'EuroLeague_2026-27_round_comparison.csv')
  if (file.exists(rc_file)) {
    rc <- utils::read.csv(rc_file, fileEncoding='UTF-8', stringsAsFactors=FALSE)
    rc <- rc[rc$EvaluationType == 'Conditional_1min_played',,drop=FALSE]
    for (k in 1:2) {
      z <- rc[rc$Model == c('Model1_Frozen','Model2_FrozenRecency')[k],,drop=FALSE]
      if (nrow(z)) backtest[[paste0('m',k)]] <- list(
        rounds=paste(range(z$Round), collapse='-'), n_rounds=nrow(z),
        top10=num(mean(z$Top10Hits),2), top30=num(mean(z$Top30Hits),2),
        ndcg=num(mean(z$NDCG10),3), spearman=num(mean(z$Spearman),3))
    }
  }

  # ---- opponent PIR allowed by position (season + last 5 games) -------------
  opp_s <- read_sheet(EL_SHEET$opp_season)
  opp_r <- read_sheet(EL_SHEET$opp_last5)
  pos3 <- c('Guard','Forward','Center')
  opponents <- list(); league <- list()
  if (nrow(opp_s)) {
    names(opp_s)[1] <- 'Team'; if (nrow(opp_r)) names(opp_r)[1] <- 'Team'
    opponents <- lapply(seq_len(nrow(opp_s)), function(i) {
      t <- opp_s$Team[i]; r <- if (nrow(opp_r)) opp_r[opp_r$Team == t,,drop=FALSE] else opp_r
      fx <- fx_by_team[[t]]
      list(team=t,
           season=setNames(lapply(pos3, function(p) num(opp_s[[p]][i], 3)), pos3),
           last5=setNames(lapply(pos3, function(p) if (nrow(r)) num(r[[p]][1], 3) else NULL), pos3),
           next_vs=if (!is.null(fx)) fx$Opponent[1] else NULL,
           next_venue=if (!is.null(fx)) fx$Venue[1] else NULL)
    })
  }
  raw_csv <- file.path(output_dir, 'EuroLeague_2026-27_players.csv')
  if (file.exists(raw_csv)) {
    raw <- utils::read.csv(raw_csv, fileEncoding='UTF-8', stringsAsFactors=FALSE)
    league <- setNames(lapply(pos3, function(p) {
      d <- raw[raw$Position == p,,drop=FALSE]
      if (nrow(d)) num(sum(d$PIR_x_Minutes)/sum(d$Minutes), 3) else NULL }), pos3)
  }

  now <- Sys.time()
  if (!is.null(CM) && !is.null(CM$backtest)) backtest$m2 <- CM$backtest
  meta <- c(list(model=if (!is.null(CM)) 'component' else 'weights',
    generated_utc=format(now, '%Y-%m-%dT%H:%M:%SZ', tz='UTC'),
    season='2026/27', n_ranked=if (!is.null(cm_rank)) length(cm_rank) else nrow(cand), n_players=nrow(avgs),
    weights=list(m1=as.list(W[[1]]), m2=as.list(W[[2]])),
    fut_rounds=as.list(fut_rounds),
    calib=lapply(calib, function(c) lapply(c, function(v) if (is.finite(v)) round(v,4) else NULL)),
    backtest=backtest), extra_meta)

  raw_csv2 <- file.path(output_dir, 'EuroLeague_2026-27_players.csv')
  round_hits <- if (file.exists(raw_csv2)) el_web_round_hits(hist,
    utils::read.csv(raw_csv2, fileEncoding='UTF-8', stringsAsFactors=FALSE)) else list()
  if (!is.null(CM) && length(CM$round_hits))     # hits per round of the component model (out of sample)
    round_hits <- lapply(CM$round_hits, function(h) list(round=h$round, n_played=h$n_played, m1=h$m2, m2=h$m2))
  # Coach projection (tested on 2024/25-2026/27: winner right 63%, the top-ranked coach scored
  # +8..+15 per round vs 0 for an average coach). No betting odds: expected margin from the
  # season point differential (x0.6) + 2.5 home court; margin ~ Normal(mu, 12).
  # Coach points: win +(5 + margin), loss -(5 + |margin|)  =>  E = mu + 5*(2*Phi(mu/12) - 1).
  net <- list()
  if (!is.null(schedule)) {
    fin <- schedule[schedule$Played & is.finite(schedule$HomeScore) & is.finite(schedule$AwayScore),,drop=FALSE]
    for (t in unique(c(fin$Home, fin$Away)))
      net[[t]] <- mean(c(fin$HomeScore[fin$Home == t] - fin$AwayScore[fin$Home == t],
                         fin$AwayScore[fin$Away == t] - fin$HomeScore[fin$Away == t]))
  }
  coach_fut <- function(team) {
    if (!length(fut_rounds) || is.null(net[[team]])) return(NULL)
    vapply(fut_rounds, function(r) {
      fx <- fut_fx[[as.character(r)]]; k <- match(team, fx$Team)
      if (is.na(k) || is.null(net[[fx$Opponent[k]]])) return(0)
      mu <- 0.6*(net[[team]] - net[[fx$Opponent[k]]]) + 2.5*ifelse(fx$Venue[k] == 'Home', 1, -1)
      round(mu + 5*(2*stats::pnorm(mu/12) - 1), 1)
    }, numeric(1))
  }
  coach_next <- function(team) { if (!length(fut_rounds)) return(NULL); fx <- fut_fx[[as.character(fut_rounds[1])]]; k <- match(team, fx$Team)
    if (is.na(k)) NULL else list(opp=fx$Opponent[k], venue=fx$Venue[k]) }
  coaches <- if (!is.null(prices)) { cp <- prices[prices$s5pos == 'Coach',,drop=FALSE]
    # A club listed with two coaches (e.g. after a coaching change): keep the active one - the fantasy game marks the
    # replaced coach as missing (and moves teams holding him to the new card) - then the one who scored most recently.
    cp <- cp[order(cp$team, cp$injured, -ifelse(is.na(cp$lastRound), -1, cp$lastRound)),,drop=FALSE]
    dropped <- cp$he[duplicated(cp$team)]
    # the replaced coach's card: teams still holding it count in the club's coach ownership
    alt <- split(cp$s5id[duplicated(cp$team)], cp$team[duplicated(cp$team)])
    if (length(dropped)) message('Coaches: replaced coach(es) dropped: ', paste(dropped, collapse=', '))
    cp <- cp[!duplicated(cp$team),,drop=FALSE]
    lapply(seq_len(nrow(cp)), function(i) c(list(raw=cp$raw[i], team=cp$team[i], he=cp$he[i], price=cp$price[i], s5id=cp$s5id[i], logo=cp$logo[i],
      injured=cp$injured[i], fut=coach_fut(cp$team[i])), if (length(alt[[cp$team[i]]])) list(alt=as.list(alt[[cp$team[i]]])), coach_next(cp$team[i]))) } else if (!is.null(old_data))
    lapply(old_data$coaches, function(c) c(list(raw=c$raw, team=c$team, he=c$he, price=c$price, s5id=c$s5id, logo=c$logo,
      injured=c$injured, fut=coach_fut(c$team)), if (length(c$alt)) list(alt=c$alt), coach_next(c$team))) else list()
  s5teams <- if (!is.null(prices)) { u <- unique(prices[,c('s5team','team')]); setNames(as.list(u$team), u$s5team) } else if (!is.null(old_data)) old_data$s5teams else list()
  data <- list(meta=meta, fixtures=fixtures, players=players, round_hits=round_hits, coaches=coaches, s5teams=s5teams,
               opponents=opponents, league=league)
  if (!is.null(CM) && length(CM$absences)) data$absences <- CM$absences     # regulars out + teammates without them
  json <- jsonlite::toJSON(data, auto_unbox=TRUE, null='null', na='null', digits=NA, pretty=FALSE)
  writeLines(json, file.path(site_dir, 'data.json'), useBytes=TRUE)

  tpl <- paste(readLines(template_file, encoding='UTF-8', warn=FALSE), collapse='\n')
  safe <- gsub('</', '<\\/', json, fixed=TRUE)
  parts <- strsplit(tpl, '/*__EL_DATA__*/null', fixed=TRUE)[[1]]
  if (length(parts) != 2) stop('Template placeholder /*__EL_DATA__*/null not found exactly once')
  html <- paste0(parts[1], safe, parts[2])
  con <- file(file.path(site_dir, 'index.html'), open='w', encoding='UTF-8')
  writeLines(html, con, useBytes=TRUE); close(con)
  message('Web page written: ', file.path(site_dir, 'index.html'),
          ' (', length(players), ' players, ', nrow(cand), ' ranked, ', length(fixtures), ' fixtures)')
  invisible(data)
}
