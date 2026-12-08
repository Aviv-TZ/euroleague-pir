# EuroLeague v12 (FANTASY POINTS) - AUTOMATIC ROUND UPDATE (no training)
#
# Run this every hour, and every 10 minutes during game hours. It:
#   1. downloads only the 2026/27 schedule (one light request);
#   2. finds the latest round whose games are ALL played;
#   3. if that round ended >= 12 hours ago and was not published yet,
#      runs run_euroleague_next_round() (prediction only, uses the saved .rds)
#      and rebuilds the web page;
#   4. on EVERY run updates live.json (finished games of the current round, games in
#      progress, opponent-by-position table, each team's next game) - see EuroLeague_live_v12.R.
#
#   Rscript EuroLeague_auto_update_v12.R            # normal (only when due)
#   Rscript EuroLeague_auto_update_v12.R --force    # run now regardless
#
# Paths (optional environment variables; defaults = repository layout):
#   EL_CODE_DIR    folder with the R files            (default: this script's folder)
#   EL_OUTPUT_DIR  folder with the .rds + outputs     (default: <code>/../output)
#   EL_SITE_DIR    folder for index.html / data.json  (default: <code>/../docs)
#   EL_DELAY_HOURS hours to wait after the round ends (default: 12)
#   EL_GAME_HOURS  assumed game length from tip-off   (default: 2.5)

EL_SEASON <- 'E2026'

el_script_dir <- function() {
  f <- grep('^--file=', commandArgs(FALSE), value=TRUE)
  if (length(f)) return(dirname(normalizePath(sub('^--file=', '', f[1]))))
  if (!is.null(sys.frames()[[1]]$ofile)) return(dirname(normalizePath(sys.frames()[[1]]$ofile)))
  getwd()
}

el_schedule <- function(season=EL_SEASON) {
  bases <- c(paste0('https://api-live.euroleague.net/v2/competitions/E/seasons/', season),
             paste0('https://feeds.incrowdsports.com/provider/euroleague-feeds/v2/competitions/E/seasons/', season))
  for (b in bases) for (attempt in 1:3) {
    r <- tryCatch(httr::GET(paste0(b, '/games'), query=list(limit=500, offset=0),
                            httr::user_agent('EuroLeague-R-Boxscore/2.0'),
                            httr::add_headers(Accept='application/json'), httr::timeout(30)),
                  error=identity)
    if (!inherits(r, 'error') && httr::status_code(r) == 200) {
      x <- tryCatch(jsonlite::fromJSON(httr::content(r, 'text', encoding='UTF-8'),
                                       simplifyVector=FALSE), error=identity)
      if (!inherits(x, 'error')) return(el_parse_schedule(x))
    }
    Sys.sleep(2*attempt)
  }
  stop('Could not download the EuroLeague schedule')
}

el_parse_schedule <- function(x) {
  # Same field conventions as build_euroleague_2026_27().
  val <- function(x, keys) { if (!is.list(x)) return(NULL)
    for (k in keys) if (!is.null(x[[k]]) && length(x[[k]])) return(x[[k]]); NULL }
  str1 <- function(x) {
    if (is.null(x) || !length(x)) return('')
    if (!is.list(x)) return(as.character(x[1]))
    v <- val(x, c('fullName','name','officialName','clubPermanentName','displayName',
                  'shortName','personName','positionName','description','code'))
    if (!is.null(v)) return(str1(v)); ''
  }
  number <- function(x) {
    if (is.null(x) || !length(x)) return(NA_real_)
    if (is.list(x)) return(number(val(x, c('value','total','seconds'))))
    suppressWarnings(as.numeric(x[1]))
  }
  club <- function(g, side) {
    keys <- if (side == 'local') c('local','home','localClub','homeClub') else c('road','away','roadClub','awayClub')
    z <- val(g, keys); str1(val(z, c('club','team')) %||% z)
  }
  `%||%` <- function(a, b) if (is.null(a)) b else a
  played <- function(g) {
    st <- tolower(str1(val(g, c('status','gameStatus'))))
    isTRUE(val(g, c('played','isPlayed'))) || st %in% c('played','finished','final','closed')
  }
  games <- if (!is.null(x$data)) x$data else if (!is.null(x$items)) x$items else x
  if (!length(games)) stop('Empty schedule')
  do.call(rbind, lapply(games, function(g) {
    utc_raw <- str1(val(g, c('utcDate')))
    utc <- as.POSIXct(substr(utc_raw, 1, 19), format='%Y-%m-%dT%H:%M:%S', tz='UTC')
    raw_date <- str1(val(g, c('utcDate','date','localDate','confirmedDate')))
    d <- regmatches(raw_date, regexpr('[0-9]{4}-[0-9]{2}-[0-9]{2}', raw_date))
    if (is.na(utc) && length(d))   # date only: assume a late (22:00 Israel) game
      utc <- as.POSIXct(paste(d, '22:00:00'), tz='Asia/Jerusalem')
    side_score <- function(keys, flat) {
      z <- number(val(g, flat)); if (is.finite(z)) return(z)
      number(val(val(g, keys), c('score','points')))
    }
    data.frame(Game=str1(val(g, c('gameCode','gamecode','game_code'))),
               Round=number(val(g, c('round','roundNumber'))),
               Date=if (length(d)) d else '', Utc=utc,
               Home=club(g, 'local'), Away=club(g, 'road'),
               Played=played(g),
               HomeScore=side_score(c('local','home'), c('localScore','homeScore')),
               AwayScore=side_score(c('road','away'), c('roadScore','awayScore')),
               stringsAsFactors=FALSE)
  }))
}

# A game moved to after a later round has started (e.g. Olympiacos-Paris, round 23 -> 26.1) does not hold back its round:
# the round counts as finished without it (sport5 adds its points to the original round once it is played).
el_postponed <- function(s) {
  first <- tapply(s$Utc, s$Round, function(v) suppressWarnings(min(v, na.rm=TRUE)))
  later <- vapply(s$Round, function(r) { f <- first[as.numeric(names(first)) > r]; if (length(f)) min(f) else Inf }, 0)
  !s$Played & !is.na(s$Utc) & as.numeric(s$Utc) >= later
}

# Returns list(due, round, ended_utc, due_utc, reason)
el_round_status <- function(schedule, last_published, delay_hours=12, game_hours=2.5,
                            now=Sys.time()) {
  s <- schedule[is.finite(schedule$Round) & schedule$Round >= 1 & nzchar(schedule$Game),,drop=FALSE]
  pp <- el_postponed(s); if (any(pp)) message('Postponed (not holding back their round): ', paste0('game ', s$Game[pp], ' (round ', s$Round[pp], ')', collapse=', '))
  s <- s[!pp,,drop=FALSE]
  done <- tapply(s$Played, s$Round, all)
  complete <- sort(as.numeric(names(done)[done]))
  if (!length(complete)) return(list(due=FALSE, round=NA, reason='No completed round yet'))
  r <- max(complete)
  last_tip <- max(s$Utc[s$Round == r], na.rm=TRUE)
  ended <- last_tip + game_hours*3600
  due_at <- ended + delay_hours*3600
  fmt <- function(t) format(t, '%Y-%m-%d %H:%M', tz='Asia/Jerusalem')
  if (is.finite(last_published) && r <= last_published)
    return(list(due=FALSE, round=r, ended_utc=ended, due_utc=due_at,
                reason=paste0('Round ', r, ' already published')))
  if (now < due_at)
    return(list(due=FALSE, round=r, ended_utc=ended, due_utc=due_at,
                reason=paste0('Round ', r, ' ended ~', fmt(ended), ' (Israel); update due at ', fmt(due_at))))
  list(due=TRUE, round=r, ended_utc=ended, due_utc=due_at,
       reason=paste0('Round ', r, ' ended ~', fmt(ended), ' (Israel) - updating'))
}

# Mid-round preview of the NEXT round: due the morning after each game day of a round in progress
# (delay hours after the last finished game of that round), once per game day.
el_next_status <- function(schedule, done_upto, delay_hours=8, game_hours=2.5, now=Sys.time()) {
  s <- schedule[is.finite(schedule$Round) & schedule$Round >= 1 & nzchar(schedule$Game),,drop=FALSE]
  s <- s[!el_postponed(s),,drop=FALSE]
  open_r <- s$Round[!s$Played]
  if (!length(open_r)) return(list(due=FALSE))
  r <- min(open_r)
  played <- s[s$Round == r & s$Played & !is.na(s$Utc),,drop=FALSE]
  if (!nrow(played) || !any(s$Round == r + 1)) return(list(due=FALSE, round=r))
  last_tip <- max(played$Utc)
  due_at <- last_tip + (game_hours + delay_hours)*3600
  if (now < due_at) return(list(due=FALSE, round=r))
  if (is.finite(done_upto) && as.numeric(last_tip) <= done_upto) return(list(due=FALSE, round=r))
  list(due=TRUE, round=r, target=r + 1, upto=as.numeric(last_tip))
}
# Component model (cm/component_model.py): writes component_predictions.json into out_dir.
# On failure the stale file is removed, so the export falls back to the weights model.
el_run_component <- function(out_dir, code_dir, target=NULL) {
  f <- file.path(out_dir, 'component_predictions.json'); if (file.exists(f)) file.remove(f)
  if (Sys.getenv('EL_MODEL', 'component') == 'old') return(invisible(FALSE))
  py <- Sys.getenv('EL_PYTHON', 'python3')
  args <- c(file.path(code_dir, '..', 'cm', 'component_model.py'), out_dir, if (!is.null(target)) c('--target-round', target))
  rc <- tryCatch(system2(py, shQuote(args)), error=function(e) 1L)
  if (!identical(as.integer(rc), 0L)) {   # usually an API rate limit right after the R download: wait and retry once
    message('Component model failed - retrying in 2 minutes'); Sys.sleep(120)
    rc <- tryCatch(system2(py, shQuote(args)), error=function(e) 1L)
  }
  if (!identical(as.integer(rc), 0L) || !file.exists(f)) { message('Component model failed - weights model used'); return(invisible(FALSE)) }
  invisible(TRUE)
}

el_next_preview <- function(ns, schedule, output_dir, site_dir, template, code_dir) {
  source(file.path(code_dir, 'EuroLeague_ranking_models_v12.R'))
  source(file.path(code_dir, 'EuroLeague_web_export_v12.R'))
  model <- file.path(output_dir, 'EuroLeague_historical_models_2024_2026_v12_fantasy.rds')
  tmp <- file.path(tempdir(), 'el_next'); tmp_site <- file.path(tmp, 'site')
  dir.create(tmp_site, recursive=TRUE, showWarnings=FALSE)
  build_euroleague_2026_27(tmp, season='E2026', mode='predict', trained_model_file=model, target_round=ns$target)
  el_run_component(tmp, code_dir, ns$target)
  d <- export_euroleague_web(tmp, tmp_site, template, schedule=schedule, trained_model_file=model)
  if (!length(d$coaches)) stop('no fantasy prices/coaches (download failed) - will retry next run')
  fr <- unlist(d$meta$fut_rounds)
  if (!length(fr) || fr[1] != ns$target) stop('preview projected round ', fr[1], ' instead of ', ns$target)
  keep <- function(x, k) x[intersect(k, names(x))]
  out <- list(round=ns$target, generated_utc=d$meta$generated_utc, fut_rounds=d$meta$fut_rounds,
              players=lapply(d$players, keep, c('raw','team','fut','ranked','opp','venue','date','out3','injured','s5id')),
              coaches=lapply(d$coaches, keep, c('s5id','team','fut','opp','venue')))
  jsonlite::write_json(out, file.path(site_dir, 'next.json'), auto_unbox=TRUE, null='null', na='null', digits=NA)
  message('Next-round preview written: round ', ns$target, ' (', length(out$players), ' players)')
}

# Before the round-end export replaces the forecast: keep the finished round's actual top players with
# what the model had predicted for them (prev_round.json) - the site shows it until the next round starts.
el_save_prev_round <- function(site_dir, n=1000) {   # everyone who played (the player card shows his last game)
  `%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
  lf <- file.path(site_dir, 'live.json'); df <- file.path(site_dir, 'data.json')
  if (!file.exists(lf) || !file.exists(df)) return(invisible(FALSE))
  L <- jsonlite::fromJSON(lf, simplifyVector=FALSE); D <- jsonlite::fromJSON(df, simplifyVector=FALSE)
  if (!identical(as.numeric(L$round), as.numeric(D$meta$next_round)) ||
      as.numeric(L$round_finished %||% 0) < as.numeric(L$round_games %||% 1)) return(invisible(FALSE))
  act <- Filter(function(a) identical(a$status, 'final'), L$actual %||% list())
  if (!length(act)) return(invisible(FALSE))
  act <- act[order(-vapply(act, function(a) as.numeric(a$pir), 0))][seq_len(min(n, length(act)))]
  pk <- vapply(D$players, function(p) paste(p$raw, p$team, sep='||'), '')
  rows <- lapply(act, function(a) {
    j <- match(paste(a$raw, a$team, sep='||'), pk)
    p <- if (!is.na(j)) D$players[[j]] else NULL
    m <- if (!is.null(p) && isTRUE(p$ranked) && length(p$m) >= 2) p$m[[2]] else NULL
    list(raw=a$raw, team=a$team, opp=a$opp, pir=a$pir, min=a$min, rank=a$rank, pred=m$pir, pred_rank=m$rank) })
  n_played <- length(Filter(function(a) identical(a$status, 'final'), L$actual %||% list()))
  jsonlite::write_json(list(round=L$round, n_played=n_played, saved_utc=format(Sys.time(), '%Y-%m-%dT%H:%M:%SZ', tz='UTC'), rows=rows),
                       file.path(site_dir, 'prev_round.json'), auto_unbox=TRUE, null='null', na='null', digits=NA)
  message('Saved the actual top of round ', L$round, ' (prev_round.json)')
  invisible(TRUE)
}

el_auto_update <- function(force=FALSE) {
  `%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
  for (pkg in c('httr','jsonlite','openxlsx'))
    if (!requireNamespace(pkg, quietly=TRUE)) install.packages(pkg, repos='https://cloud.r-project.org')
  code_dir <- Sys.getenv('EL_CODE_DIR', el_script_dir())
  output_dir <- Sys.getenv('EL_OUTPUT_DIR', file.path(code_dir, '..', 'output'))
  site_dir <- Sys.getenv('EL_SITE_DIR', file.path(code_dir, '..', 'docs'))
  delay <- as.numeric(Sys.getenv('EL_DELAY_HOURS', '12'))
  game_hours <- as.numeric(Sys.getenv('EL_GAME_HOURS', '2.5'))
  template <- file.path(code_dir, '..', 'web', 'template.html')
  if (!file.exists(template)) template <- file.path(code_dir, 'template.html')
  state_file <- file.path(site_dir, 'state.json')
  state <- if (file.exists(state_file)) jsonlite::fromJSON(state_file) else list(last_round=NA)
  last <- suppressWarnings(as.numeric(state$last_round))
  if (!length(last)) last <- NA_real_

  schedule <- el_schedule()
  st <- el_round_status(schedule, last, delay, game_hours)
  message(st$reason)
  source(file.path(code_dir, 'EuroLeague_live_v12.R'))
  run_live <- function() {
    tryCatch(el_live_update(schedule, site_dir, code_dir),
             error=function(e) message('Live update failed: ', conditionMessage(e)))
    tryCatch(el_ownership(site_dir), error=function(e) message('Ownership failed: ', conditionMessage(e)))
  }
  if (!st$due && !force) {
    run_live()
    # the morning after a game day: preview of the next round (prediction only, no training)
    ns <- tryCatch(el_next_status(schedule, suppressWarnings(as.numeric(state$next_upto %||% NA)),
                                  as.numeric(Sys.getenv('EL_NEXT_DELAY_HOURS', '8')), game_hours),
                   error=function(e) list(due=FALSE))
    if (isTRUE(ns$due)) {
      message('Next-round preview due: round ', ns$target)
      ok <- tryCatch({ el_next_preview(ns, schedule, output_dir, site_dir, template, code_dir); TRUE },
                     error=function(e) { message('Next-round preview failed: ', conditionMessage(e)); FALSE })
      if (ok) { state$next_upto <- ns$upto
        jsonlite::write_json(state, state_file, auto_unbox=TRUE, pretty=TRUE) }
    }
    return(invisible(FALSE))
  }
  if (force) message('--force: running now')

  source(file.path(code_dir, 'EuroLeague_ranking_models_v12.R'))
  source(file.path(code_dir, 'EuroLeague_run_next_round_v12.R'))
  source(file.path(code_dir, 'EuroLeague_web_export_v12.R'))

  run_euroleague_next_round(output_dir)    # prediction only - NO training

  # Make sure the finished round was really parsed (box scores sometimes lag).
  dbg <- readLines(file.path(output_dir, 'EuroLeague_2026-27_debug.txt'), warn=FALSE)
  line <- grep('^Fully completed rounds with parsed box scores:', dbg, value=TRUE)
  parsed <- suppressWarnings(as.numeric(strsplit(sub('.*:', '', line[1]), ',')[[1]]))
  round_ok <- is.finite(st$round) && st$round %in% parsed
  late <- !is.null(st$due_utc) && Sys.time() > st$due_utc + 24*3600
  if (!round_ok && !late && !force) {
    message('Round ', st$round, ' box scores not complete in the API yet - will retry next run')
    run_live(); return(invisible(FALSE))
  }
  tryCatch(el_save_prev_round(site_dir), error=function(e) message('prev_round failed: ', conditionMessage(e)))
  el_run_component(output_dir, code_dir)
  export_euroleague_web(output_dir, site_dir, template, schedule=schedule,
                        extra_meta=list(last_complete_round=if (round_ok) st$round else max(parsed, na.rm=TRUE)))
  jsonlite::write_json(list(last_round=if (is.finite(st$round)) st$round else last,
                            updated_utc=format(Sys.time(), '%Y-%m-%dT%H:%M:%SZ', tz='UTC')),
                       state_file, auto_unbox=TRUE, pretty=TRUE)
  run_live()
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  el_auto_update(force='--force' %in% commandArgs(TRUE))
}
