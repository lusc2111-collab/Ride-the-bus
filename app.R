## =========================================================================
## RIDE THE BUS — a card game: Solo, or 1-on-1 vs a computer "dealer's AI"
## R Shiny + bslib + shinyjs
## =========================================================================

library(shiny)
library(bslib)
library(shinyjs)

## =========================================================================
## SECTION 1 — DECK SETUP
## =========================================================================
## Ace is HIGH. Ranking low -> high: 2,3,4,5,6,7,8,9,10,J,Q,K,A
## The deck is a data.frame built once per shuffle ("pass"). Cards are dealt
## by advancing a cursor through it -- we never remove/reshuffle mid-pass,
## we only build a fresh one when the cursor runs past card 52. In Vs
## Computer mode this same cursor is shared: each shared draw advances it
## exactly once, and both the human and the computer see that one card.

SUITS <- c("Spades", "Hearts", "Diamonds", "Clubs")
SUIT_SYMBOL <- c(Spades = "♠", Hearts = "♥", Diamonds = "♦", Clubs = "♣")
SUIT_COLOR  <- c(Spades = "black", Hearts = "red", Diamonds = "red", Clubs = "black")
RANKS <- c("2", "3", "4", "5", "6", "7", "8", "9", "10", "J", "Q", "K", "A")
RANK_VALUE <- setNames(c(2:10, 11, 12, 13, 14), RANKS) # Ace = 14 (high)

DRINK_MESSAGES <- c(
  "\U0001F37B Take a drink!",
  "\U0001F974 Bottoms up!",
  "\U0001F943 That's a sip, friend.",
  "\U0001F68C Back on the bus — drink up!",
  "\U0001F37A Cheers to that fail!"
)

build_deck <- function() {
  df <- expand.grid(rank = RANKS, suit = SUITS, stringsAsFactors = FALSE)
  df$value  <- RANK_VALUE[df$rank]
  df$color  <- SUIT_COLOR[df$suit]
  df$symbol <- SUIT_SYMBOL[df$suit]
  df
}

FULL_DECK <- build_deck()

shuffle_deck <- function() {
  FULL_DECK[sample(nrow(FULL_DECK)), ]
}

## =========================================================================
## SECTION 2 — ODDS CALCULATION & GUESS EVALUATION
## ========================================================================
## All odds are computed from the cards remaining in the CURRENT pass only
## (from the cursor to the end of the 52-card deck). Each function returns
## a small data.frame of option/count/pct so the UI can render bars. These
## same functions drive both the live odds board AND the computer's AI
## (it just picks whichever option they say is most likely).

pct <- function(n, total) if (total == 0) 0 else round(100 * n / total, 1)

# Stage 1: Red vs Black remaining
odds_color <- function(remaining) {
  n_red <- sum(remaining$color == "red")
  n_black <- sum(remaining$color == "black")
  total <- nrow(remaining)
  data.frame(
    option = c("Red", "Black"),
    n = c(n_red, n_black),
    pct = c(pct(n_red, total), pct(n_black, total))
  )
}

# Stage 2: Higher / Lower / Push (tie) vs a reference card value
odds_higher_lower <- function(remaining, ref_value) {
  n_higher <- sum(remaining$value > ref_value)
  n_lower  <- sum(remaining$value < ref_value)
  n_push   <- sum(remaining$value == ref_value)
  total <- nrow(remaining)
  data.frame(
    option = c("Higher", "Lower", "Push"),
    n = c(n_higher, n_lower, n_push),
    pct = c(pct(n_higher, total), pct(n_lower, total), pct(n_push, total))
  )
}

# Stage 3: Inside / Outside / Push (exact match on a boundary) the [low, high] range
odds_inside_outside <- function(remaining, low_value, high_value) {
  n_inside  <- sum(remaining$value > low_value & remaining$value < high_value)
  n_outside <- sum(remaining$value < low_value | remaining$value > high_value)
  n_push    <- sum(remaining$value == low_value | remaining$value == high_value)
  total <- nrow(remaining)
  data.frame(
    option = c("Inside", "Outside", "Push"),
    n = c(n_inside, n_outside, n_push),
    pct = c(pct(n_inside, total), pct(n_outside, total), pct(n_push, total))
  )
}

# Stage 4: exact suit remaining
odds_suit <- function(remaining) {
  total <- nrow(remaining)
  n <- sapply(SUITS, function(s) sum(remaining$suit == s))
  data.frame(
    option = SUITS,
    symbol = SUIT_SYMBOL[SUITS],
    color = SUIT_COLOR[SUITS],
    n = as.integer(n),
    pct = sapply(n, pct, total = total)
  )
}

# Dispatches to the right odds_* function for a given stage, using whichever
# reference card(s) belong to that track (human's `cards` or the computer's
# own `comp_cards` -- they're tracked independently, see Section 3).
compute_odds_for_stage <- function(stage, remaining, cards) {
  switch(stage,
    `1` = odds_color(remaining),
    `2` = odds_higher_lower(remaining, cards$s1$value),
    `3` = odds_inside_outside(remaining, min(cards$s1$value, cards$s2$value), max(cards$s1$value, cards$s2$value)),
    `4` = odds_suit(remaining)
  )
}

# Single source of truth for "was this guess right?", shared by the human's
# button clicks and the computer's independent guess on the same card.
evaluate_guess <- function(stage, card, guess, cards) {
  switch(stage,
    `1` = (guess == "Red" && card$color == "red") || (guess == "Black" && card$color == "black"),
    `2` = {
      ref <- cards$s1$value
      if (guess == "Higher") card$value > ref else card$value < ref
    },
    `3` = {
      lo <- min(cards$s1$value, cards$s2$value)
      hi <- max(cards$s1$value, cards$s2$value)
      if (guess == "Inside") (card$value > lo && card$value < hi) else (card$value < lo || card$value > hi)
    },
    `4` = (card$suit == guess)
  )
}

# The computer's "AI": always take whichever selectable option currently has
# the best live odds; split ties randomly. It never sees push/tie as a pick.
pick_computer_guess <- function(stage, remaining, cards) {
  o <- compute_odds_for_stage(stage, remaining, cards)
  options <- switch(stage, `1` = c("Red", "Black"), `2` = c("Higher", "Lower"), `3` = c("Inside", "Outside"), `4` = SUITS)
  sub <- o[o$option %in% options, , drop = FALSE]
  best_pct <- max(sub$pct)
  candidates <- sub$option[sub$pct == best_pct]
  if (length(candidates) == 1) candidates else sample(candidates, 1)
}

## =========================================================================
## SECTION 3 — GAME STATE HELPERS
## =========================================================================
## rv$deck / rv$cursor together represent "where we are in this pass" and
## are SHARED between the human and computer tracks in Vs Computer mode.
## rv$cards / rv$comp_cards hold the cards drawn so far in each track's
## current attempt -- the human and computer can be on different stages
## since a fail only resets that one track back to Stage 1.

new_round_state <- function(rv) {
  rv$stage <- 1
  rv$cards <- list(s1 = NULL, s2 = NULL, s3 = NULL, s4 = NULL)
}

new_comp_round_state <- function(rv) {
  rv$comp_stage <- 1
  rv$comp_cards <- list(s1 = NULL, s2 = NULL, s3 = NULL, s4 = NULL)
}

# Starts a fresh pass through a newly shuffled deck. Records how deep into
# the outgoing pass play actually got ("deck penetration") before resetting.
start_new_pass <- function(rv) {
  if (rv$cursor > 1) {
    rv$pass_penetrations <- c(rv$pass_penetrations, pct(rv$cursor - 1, 52))
  }
  rv$deck <- shuffle_deck()
  rv$cursor <- 1
  rv$pass <- rv$pass + 1
}

# Draws the next shared card off the current pass, reshuffling first if
# exhausted. Returns the drawn card (single-row data.frame).
deal_next_card <- function(rv) {
  if (rv$cursor > nrow(rv$deck)) start_new_pass(rv)
  card <- rv$deck[rv$cursor, ]
  rv$cursor <- rv$cursor + 1
  card
}

remaining_deck <- function(rv) {
  if (rv$cursor > nrow(rv$deck)) return(rv$deck[0, ])
  rv$deck[rv$cursor:nrow(rv$deck), ]
}

# Full session reset: fresh deck + wipes every running stat. Used both for
# the very first game and for "New Game" / an actual mode change. Session
# stats (drinks, penetration, averages, etc.) intentionally live and die
# with this reset, same lifecycle as the original restarts/history counters.
full_reset <- function(rv) {
  rv$deck <- shuffle_deck()
  rv$cursor <- 1
  rv$pass <- 1
  rv$restarts <- 0
  rv$longest_streak <- 1
  rv$history <- list()
  new_round_state(rv)

  new_comp_round_state(rv)
  rv$comp_longest_streak <- 1
  rv$comp_wins <- 0
  rv$comp_attempts <- 0
  rv$human_finished_match <- FALSE
  rv$comp_finished_match <- FALSE
  rv$match_first_finisher <- NULL
  rv$h2h_human_wins <- 0
  rv$h2h_comp_wins <- 0
  rv$h2h_ties <- 0

  rv$drink_count <- 0
  rv$drink_toast_id <- 0
  rv$drink_toast_msg <- ""
  rv$cards_since_last_win <- 0
  rv$restarts_since_last_win <- 0
  rv$current_drought <- 0
  rv$longest_drought <- 0
  rv$pass_penetrations <- numeric(0)
  rv$fail_stage_counts <- c(`1` = 0, `2` = 0, `3` = 0, `4` = 0)
  rv$win_cards_log <- numeric(0)
  rv$win_restarts_log <- numeric(0)
}

## =========================================================================
## SECTION 4 — UI HELPERS (card & odds bar markup)
## =========================================================================

card_face_html <- function(card, extra_class = "") {
  color_class <- if (card$color == "red") "red-suit" else "black-suit"
  div(
    class = paste("playing-card dealt", color_class, extra_class),
    div(class = "card-corner top", card$rank, tags$span(class = "suit-sym", card$symbol)),
    div(class = "card-center-suit", card$symbol),
    div(class = "card-corner bottom", card$rank, tags$span(class = "suit-sym", card$symbol))
  )
}

card_placeholder_html <- function(extra_class = "") {
  div(class = paste("playing-card placeholder", extra_class))
}

card_back_html <- function(extra_class = "") {
  div(class = paste("playing-card card-back", extra_class))
}

# One row of the odds board: label, live percentage, and a fill bar
odds_bar_row <- function(label, pct_val, fill_class, sub = NULL) {
  div(
    class = "odds-row",
    div(class = "odds-row-top", span(label), span(class = "odds-pct", paste0(pct_val, "%"))),
    div(class = "odds-bar-track",
        div(class = paste("odds-bar-fill", fill_class), style = paste0("width:", pct_val, "%"))),
    if (!is.null(sub)) div(class = "odds-push-note", sub)
  )
}

# One tile in the rules screen's 4-stage explainer grid
rules_stage_tile <- function(num, icon, title, desc) {
  div(class = "rules-stage",
    div(class = "rules-stage-num", num),
    div(class = "rules-stage-icon", icon),
    div(class = "rules-stage-title", title),
    div(class = "rules-stage-desc", desc)
  )
}

# A stat "readout" tile used across the Current Session / Performance panels
stat_tile <- function(label, value, wide = FALSE) {
  div(class = paste("stat-item", if (wide) "wide" else ""),
    tags$span(class = "stat-label", label),
    div(class = "stat-value", value)
  )
}

fmt_stat <- function(x, suffix = "") if (is.na(x)) "\U2014" else paste0(x, suffix)

## =========================================================================
## SECTION 5 — UI
## =========================================================================

app_theme <- bs_theme(
  version = 5,
  bootswatch = "darkly",
  bg = "#0a0c0e",
  fg = "#f2f2f2",
  primary = "#e0b954",
  base_font = font_google("Inter"),
  heading_font = font_google("Poppins")
)

# The mode-select screen: shown before the very first game, and again
# whenever the passenger hits "New Game" or the in-game "Change Mode" chip.
mode_select_ui <- function(current_mode) {
  mode_option <- function(input_id, icon, title, desc, mode_key) {
    actionButton(input_id,
      div(class = paste("mode-option", if (identical(current_mode, mode_key)) "selected" else ""),
        div(class = "mode-option-icon", icon),
        div(class = "mode-option-title", title),
        div(class = "mode-option-desc", desc)
      ),
      class = "mode-btn"
    )
  }

  div(class = "mode-select-screen",
    div(class = "mode-select-card",
      div(class = "mode-select-title", "\U0001F3AE Choose Your Mode"),
      div(class = "mode-select-subtitle", "How do you want to ride the bus?"),
      div(class = "mode-grid",
        mode_option("pick_solo", "\U0001F464", "Solo", "Just you against the deck.", "solo"),
        mode_option("pick_vs_computer", "\U0001F916", "Vs Computer",
          "Same shared deck draw, every card — race the computer's odds-following AI stage-for-stage.",
          "vs_computer")
      )
    )
  )
}

# The rules/intro screen shown after mode is picked and on demand afterwards.
rules_screen_ui <- function(game_started) {
  div(class = "rules-screen",
    div(class = "rules-card",
      div(class = "rules-title", "\U0001F68C Ride the Bus"),
      div(class = "rules-subtitle", "Dealer vs Passenger — how to play"),
      p(class = "rules-objective",
        "The deck is shuffled once and dealt straight through. Clear all 4 stages in a row ",
        "to win the round. Any wrong guess sends you back to Stage 1 — but the deck keeps ",
        "going from right where it left off."),
      div(class = "rules-stage-grid",
        rules_stage_tile(1, "\U0001F534\U000026AB", "Color",
          "Guess whether the next card is Red or Black."),
        rules_stage_tile(2, "\U00002195\UFE0F", "Higher / Lower",
          "Guess if the next card ranks higher or lower than your Stage 1 card. A tie is an automatic fail."),
        rules_stage_tile(3, "\U0001F3AF", "Inside / Outside",
          "Using your first two cards as a range, guess if the next card falls inside or outside it."),
        rules_stage_tile(4, "\U00002660\UFE0F", "Guess the Suit",
          "Nail the exact suit of the final card to make it through the bus.")
      ),
      div(class = "rules-note",
        "\U0001F4CA Live odds for every stage are shown in the sidebar (you can hide them any time to play it fair). ",
        "The deck only reshuffles once all 52 cards are dealt — tracked as a \"pass\"."),
      div(style = "text-align:center;",
        actionButton("start_game", if (game_started) "\U000025B6 Back to Game" else "\U000025B6 Let's Play",
                     class = "btn-choice btn-new-game btn-play")
      )
    )
  )
}

# The main felt-table game screen (cards, choices, odds/stats sidebar).
game_screen_ui <- function(vs_computer_used) {
  stat_panels <- list(
    accordion_panel("Current Session", uiOutput("panel_current_session")),
    accordion_panel("Performance", uiOutput("panel_performance")),
    accordion_panel("History Log", uiOutput("panel_history"))
  )
  if (isTRUE(vs_computer_used)) {
    stat_panels <- c(stat_panels, list(accordion_panel("Vs Computer", uiOutput("panel_vs_computer"))))
  }

  layout_columns(
    col_widths = c(8, 4),
    fill = FALSE,

    ## ---- MAIN TABLE -----------------------------------------------------
    div(
      class = "felt-table",
      uiOutput("drink_toast"),
      div(class = "table-heading-row",
        div(class = "table-heading", "\U0001F68C Ride the Bus — Dealer vs Passenger"),
        div(class = "header-btn-group",
          actionButton("change_mode", "\U0001F3AE Mode", class = "btn-chip"),
          actionButton("show_rules", "\U00002753 How to Play", class = "btn-chip")
        )
      ),
      uiOutput("status_banner"),
      uiOutput("stage_pips"),
      uiOutput("card_row"),
      uiOutput("choice_buttons"),
      uiOutput("computer_track"),
      div(style = "height:20px"),
      div(style = "text-align:center;", uiOutput("new_game_area"))
    ),

    ## ---- SIDEBAR: odds + collapsible stats --------------------------------
    div(
      uiOutput("odds_panel"),
      div(style = "height:14px"),
      do.call(accordion, c(list(id = "stats_accordion", open = "Current Session"), stat_panels))
    )
  )
}

ui <- page_fillable(
  theme = app_theme,
  useShinyjs(),
  tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "style.css")),
  title = "Ride the Bus",
  uiOutput("app_body")
)

## =========================================================================
## SECTION 6 — SERVER
## =========================================================================

server <- function(input, output, session) {

  ## ---- 6.1 game state ---------------------------------------------------
  rv <- reactiveValues(
    deck = shuffle_deck(),
    cursor = 1,
    pass = 1,
    restarts = 0,
    longest_streak = 1,   # furthest stage successfully reached (1-5, 5 = won)
    stage = 1,
    cards = list(s1 = NULL, s2 = NULL, s3 = NULL, s4 = NULL),
    history = list(),
    shuffling = FALSE,    # true while the shuffle overlay is showing
    awaiting = FALSE,     # true while an animation/lock is in progress (buttons disabled)
    banner = list(text = "Shuffling the deck… place your first guess!", type = "info"),

    screen = "mode_select", # "mode_select" -> "rules" -> "game"
    game_started = FALSE,   # becomes TRUE once the passenger has clicked Let's Play
    odds_visible = TRUE,    # passenger can hide the odds board to play "fair"
    pending_new_game = FALSE, # set by the New Game button so mode-select always resets

    mode = NULL,             # "solo" or "vs_computer"
    vs_computer_used = FALSE, # sticky once Vs Computer has been played this session

    # ---- computer's independent track (Vs Computer mode only) ------------
    comp_stage = 1,
    comp_cards = list(s1 = NULL, s2 = NULL, s3 = NULL, s4 = NULL),
    comp_longest_streak = 1,
    comp_wins = 0,
    comp_attempts = 0,
    human_finished_match = FALSE,
    comp_finished_match = FALSE,
    match_first_finisher = NULL,
    h2h_human_wins = 0,
    h2h_comp_wins = 0,
    h2h_ties = 0,

    # ---- drink prompts + session statistics -------------------------------
    drink_count = 0,
    drink_toast_id = 0,
    drink_toast_msg = "",
    cards_since_last_win = 0,
    restarts_since_last_win = 0,
    current_drought = 0,
    longest_drought = 0,
    pass_penetrations = numeric(0),
    fail_stage_counts = c(`1` = 0, `2` = 0, `3` = 0, `4` = 0),
    win_cards_log = numeric(0),
    win_restarts_log = numeric(0)
  )

  # Runs the ~1.7s shuffle overlay, then reveals the table for guessing.
  run_shuffle_animation <- function() {
    rv$shuffling <- TRUE
    rv$awaiting <- TRUE
    shinyjs::delay(1700, {
      rv$shuffling <- FALSE
      rv$awaiting <- FALSE
    })
  }

  ## ---- 6.1a mode selection ------------------------------------------------
  # Picking a mode always lands on the rules screen next. A full reset only
  # happens if the mode actually changed, OR this selection was reached via
  # "New Game" (pending_new_game) -- "Change Mode" alone, reselecting the
  # same mode, just returns to the game exactly as it was.
  handle_pick_mode <- function(new_mode) {
    changed <- is.null(rv$mode) || rv$mode != new_mode
    do_reset <- changed || isTRUE(rv$pending_new_game)

    rv$mode <- new_mode
    if (identical(new_mode, "vs_computer")) rv$vs_computer_used <- TRUE
    rv$pending_new_game <- FALSE

    if (do_reset) {
      full_reset(rv)
      rv$game_started <- FALSE
    }
    rv$screen <- "rules"
  }

  observeEvent(input$pick_solo, handle_pick_mode("solo"))
  observeEvent(input$pick_vs_computer, handle_pick_mode("vs_computer"))

  ## ---- 6.1b screen navigation ---------------------------------------------
  observeEvent(input$start_game, {
    rv$screen <- "game"
    if (!isTRUE(rv$game_started)) {
      rv$game_started <- TRUE
      rv$banner <- list(text = "Shuffling the deck… place your first guess!", type = "info")
      run_shuffle_animation()
    }
  })

  observeEvent(input$show_rules, {
    rv$screen <- "rules"
  })

  observeEvent(input$change_mode, {
    rv$screen <- "mode_select"
  })

  ## ---- 6.1c odds board visibility toggle ("play fair" mode) ---------------
  observeEvent(input$toggle_odds, {
    rv$odds_visible <- !rv$odds_visible
  })

  ## ---- 6.2 shared round-ending logic (human track) ------------------------

  # Logs the outcome of a human round (win or fail) into history + stats,
  # and resets the human's stage back to 1.
  log_round_and_reset <- function(outcome, died_on_stage, guess_odds) {
    rv$history <- c(list(list(
      outcome = outcome,          # "WIN" or "FAIL"
      died_on = died_on_stage,    # stage number (1-4) where it ended
      pass = rv$pass,
      odds = guess_odds,
      mode = rv$mode
    )), rv$history)

    reached <- if (outcome == "WIN") 5 else died_on_stage
    if (reached > rv$longest_streak) rv$longest_streak <- reached

    if (outcome == "FAIL") {
      rv$restarts <- rv$restarts + 1
      rv$restarts_since_last_win <- rv$restarts_since_last_win + 1
      key <- as.character(died_on_stage)
      rv$fail_stage_counts[[key]] <- rv$fail_stage_counts[[key]] + 1
    } else {
      rv$win_cards_log <- c(rv$win_cards_log, rv$cards_since_last_win)
      rv$win_restarts_log <- c(rv$win_restarts_log, rv$restarts_since_last_win)
      rv$cards_since_last_win <- 0
      rv$restarts_since_last_win <- 0
    }

    new_round_state(rv)
  }

  # Triggers the reshuffle animation (used when the pass runs out of cards)
  maybe_shuffle_then <- function(after_fn) {
    if (rv$cursor > nrow(rv$deck)) {
      rv$shuffling <- TRUE
      shinyjs::delay(1700, {
        start_new_pass(rv)
        rv$shuffling <- FALSE
        after_fn()
      })
    } else {
      after_fn()
    }
  }

  ## ---- 6.3 guess handler (generic; drives both human + computer tracks) --
  # Handles one shared draw: lock UI -> (maybe reshuffle) -> the computer
  # silently locks in its own guess for this same card -> deal -> evaluate
  # both independently -> update each track -> unlock UI.

  make_guess <- function(stage, guess) {
    if (isTRUE(rv$awaiting)) return(invisible())
    rv$awaiting <- TRUE

    remaining_before <- remaining_deck(rv)
    odds_snapshot <- compute_odds_for_stage(stage, remaining_before, rv$cards)

    comp_playing <- identical(rv$mode, "vs_computer")
    comp_guess <- if (comp_playing) pick_computer_guess(rv$comp_stage, remaining_before, rv$comp_cards) else NULL
    comp_stage_at_guess <- rv$comp_stage

    maybe_shuffle_then(function() {
      card <- deal_next_card(rv)
      rv$cards_since_last_win <- rv$cards_since_last_win + 1

      # ---- human evaluation --------------------------------------------
      human_correct <- evaluate_guess(stage, card, guess, rv$cards)
      rv$cards[[paste0("s", stage)]] <- card

      if (human_correct) {
        rv$current_drought <- rv$current_drought + 1
        if (rv$current_drought > rv$longest_drought) rv$longest_drought <- rv$current_drought
      } else {
        rv$current_drought <- 0
      }

      human_terminal_win <- human_correct && stage == 4
      human_terminal_fail <- !human_correct

      # ---- computer evaluation (independent stage/refs, same card) -----
      comp_correct <- FALSE
      comp_terminal_win <- FALSE
      comp_terminal_fail <- FALSE
      if (comp_playing) {
        comp_correct <- evaluate_guess(comp_stage_at_guess, card, comp_guess, rv$comp_cards)
        rv$comp_cards[[paste0("s", comp_stage_at_guess)]] <- card
        comp_terminal_win <- comp_correct && comp_stage_at_guess == 4
        comp_terminal_fail <- !comp_correct
        if (comp_correct && comp_stage_at_guess < 4) rv$comp_stage <- comp_stage_at_guess + 1
      }

      needs_long_hold <- human_terminal_win || human_terminal_fail || comp_terminal_win || comp_terminal_fail
      hold_ms <- if (needs_long_hold) 1600 else 550

      # ---- human banner + immediate stage bump --------------------------
      if (human_correct && stage < 4) {
        rv$stage <- stage + 1
        rv$banner <- list(text = "Nice — keep riding!", type = "info")
      } else if (human_terminal_win) {
        rv$banner <- list(text = "\U0001F389 You made it through the bus! \U0001F68C", type = "win")
      } else {
        rv$banner <- list(text = "\U0001F68C You're back on the bus! Wrong guess — restart to Stage 1.", type = "fail")
        rv$drink_count <- rv$drink_count + 1
        rv$drink_toast_id <- rv$drink_toast_id + 1
        rv$drink_toast_msg <- sample(DRINK_MESSAGES, 1)
      }

      shinyjs::delay(hold_ms, {
        if (human_terminal_win) {
          log_round_and_reset("WIN", 4, odds_snapshot)
        } else if (human_terminal_fail) {
          log_round_and_reset("FAIL", stage, odds_snapshot)
        }

        if (comp_playing) {
          if (comp_terminal_win) {
            rv$comp_wins <- rv$comp_wins + 1
            rv$comp_attempts <- rv$comp_attempts + 1
            if (4 > rv$comp_longest_streak) rv$comp_longest_streak <- 4
            new_comp_round_state(rv)
          } else if (comp_terminal_fail) {
            rv$comp_attempts <- rv$comp_attempts + 1
            if (comp_stage_at_guess > rv$comp_longest_streak) rv$comp_longest_streak <- comp_stage_at_guess
            new_comp_round_state(rv)
          }

          # ---- head-to-head "who finished the bus first" bookkeeping ----
          if (is.null(rv$match_first_finisher) && (human_terminal_win || comp_terminal_win)) {
            rv$match_first_finisher <- if (human_terminal_win && comp_terminal_win) "tie"
              else if (human_terminal_win) "human" else "computer"
          }
          if (human_terminal_win) rv$human_finished_match <- TRUE
          if (comp_terminal_win) rv$comp_finished_match <- TRUE

          if (rv$human_finished_match && rv$comp_finished_match) {
            if (identical(rv$match_first_finisher, "human")) rv$h2h_human_wins <- rv$h2h_human_wins + 1
            else if (identical(rv$match_first_finisher, "computer")) rv$h2h_comp_wins <- rv$h2h_comp_wins + 1
            else rv$h2h_ties <- rv$h2h_ties + 1
            rv$human_finished_match <- FALSE
            rv$comp_finished_match <- FALSE
            rv$match_first_finisher <- NULL
          }
        }

        rv$awaiting <- FALSE
      })
    })
  }

  ## ---- 6.4 stage 1: color -------------------------------------------------
  observeEvent(input$guess_red, make_guess(1, "Red"))
  observeEvent(input$guess_black, make_guess(1, "Black"))

  ## ---- 6.5 stage 2: higher / lower ---------------------------------------
  observeEvent(input$guess_higher, make_guess(2, "Higher"))
  observeEvent(input$guess_lower, make_guess(2, "Lower"))

  ## ---- 6.6 stage 3: inside / outside --------------------------------------
  observeEvent(input$guess_inside, make_guess(3, "Inside"))
  observeEvent(input$guess_outside, make_guess(3, "Outside"))

  ## ---- 6.7 stage 4: exact suit --------------------------------------------
  lapply(SUITS, function(s) {
    observeEvent(input[[paste0("guess_suit_", s)]], make_guess(4, s))
  })

  ## ---- 6.8 new game --------------------------------------------------------
  # Routes back through mode-select first (per the "before/after a new game"
  # ask) -- picking a mode there (even the same one) always performs the
  # actual reset, via the pending_new_game flag.
  observeEvent(input$new_game, {
    rv$pending_new_game <- TRUE
    rv$screen <- "mode_select"
  })

  ## =========================================================================
  ## SECTION 7 — RENDERING
  ## =========================================================================

  ## ---- 7.0 screen switcher: mode-select vs rules/intro vs. the game table --
  output$app_body <- renderUI({
    if (rv$screen == "mode_select") {
      mode_select_ui(rv$mode)
    } else if (rv$screen == "rules") {
      rules_screen_ui(rv$game_started)
    } else {
      game_screen_ui(isTRUE(rv$vs_computer_used))
    }
  })

  ## ---- 7.1 status banner ---------------------------------------------------
  output$status_banner <- renderUI({
    b <- rv$banner
    cls <- switch(b$type, info = "banner-info", fail = "banner-fail", win = "banner-win", "banner-info")
    div(class = paste("status-banner", cls), b$text)
  })

  ## ---- 7.1b drink prompt toast (human fails only) ---------------------------
  output$drink_toast <- renderUI({
    id <- rv$drink_toast_id
    if (is.null(id) || id == 0) return(NULL)
    div(class = "drink-toast", rv$drink_toast_msg)
  })

  ## ---- 7.2 stage progress pips ---------------------------------------------
  output$stage_pips <- renderUI({
    div(
      class = "stage-pips",
      lapply(1:4, function(i) {
        cls <- if (i < rv$stage) "done" else if (i == rv$stage) "active" else ""
        div(class = paste("stage-pip", cls), i)
      })
    )
  })

  ## ---- 7.3 the dealt cards this round ---------------------------------------
  output$card_row <- renderUI({
    labels <- c("Stage 1", "Stage 2", "Stage 3", "Stage 4")
    cards <- list(rv$cards$s1, rv$cards$s2, rv$cards$s3, rv$cards$s4)

    div(
      class = "card-row",
      if (isTRUE(rv$shuffling)) {
        div(
          class = "shuffle-overlay-inner",
          card_back_html("stack-1"), card_back_html("stack-2"), card_back_html("stack-3"),
          card_back_html("stack-4"), card_back_html("stack-5"),
          div(class = "shuffle-caption", "Shuffling…")
        )
      } else {
        lapply(seq_along(cards), function(i) {
          active <- (i == rv$stage)
          div(
            class = "card-slot",
            div(class = paste("card-slot-label", if (active) "active-label" else ""), labels[i]),
            if (!is.null(cards[[i]])) card_face_html(cards[[i]]) else card_placeholder_html()
          )
        })
      }
    )
  })

  ## ---- 7.4 choice buttons (only the current stage's buttons render) --------
  output$choice_buttons <- renderUI({
    if (isTRUE(rv$shuffling)) return(NULL)
    dis <- if (isTRUE(rv$awaiting)) "disabled" else NULL

    switch(rv$stage,
      `1` = div(class = "choice-row",
        actionButton("guess_black", "● Black", class = "btn-choice btn-black", disabled = dis),
        actionButton("guess_red", "● Red", class = "btn-choice btn-red", disabled = dis)
      ),
      `2` = div(class = "choice-row",
        actionButton("guess_lower", "↓ Lower", class = "btn-choice btn-lower", disabled = dis),
        actionButton("guess_higher", "↑ Higher", class = "btn-choice btn-higher", disabled = dis)
      ),
      `3` = div(class = "choice-row",
        actionButton("guess_outside", "↔ Outside", class = "btn-choice btn-outside", disabled = dis),
        actionButton("guess_inside", "→← Inside", class = "btn-choice btn-inside", disabled = dis)
      ),
      `4` = div(class = "choice-row",
        lapply(SUITS, function(s) {
          color_cls <- if (SUIT_COLOR[[s]] == "red") "suit-red" else "suit-black"
          actionButton(paste0("guess_suit_", s), SUIT_SYMBOL[[s]], class = paste("btn-choice btn-suit", color_cls), disabled = dis)
        })
      )
    )
  })

  ## ---- 7.4b the computer's parallel track (Vs Computer mode only) ----------
  output$computer_track <- renderUI({
    if (!identical(rv$mode, "vs_computer") || isTRUE(rv$shuffling)) return(NULL)

    ahead <- if (rv$human_finished_match && !rv$comp_finished_match) "human"
      else if (rv$comp_finished_match && !rv$human_finished_match) "computer"
      else if (rv$stage > rv$comp_stage) "human"
      else if (rv$comp_stage > rv$stage) "computer"
      else "even"
    ahead_text <- switch(ahead,
      human = "\U0001F7E2 You're ahead!",
      computer = "\U0001F534 Computer's ahead!",
      "\U0001F7E1 Neck and neck"
    )

    mini_pips <- function(stage_val) {
      div(class = "stage-pips mini",
        lapply(1:4, function(i) {
          cls <- if (i < stage_val) "done" else if (i == stage_val) "active" else ""
          div(class = paste("stage-pip mini", cls), i)
        })
      )
    }
    mini_cards <- function(cards) {
      div(class = "card-row mini",
        lapply(list(cards$s1, cards$s2, cards$s3, cards$s4), function(c) {
          if (!is.null(c)) card_face_html(c, "mini") else card_placeholder_html("mini")
        })
      )
    }

    div(class = "vs-computer-panel",
      div(class = "vs-ahead-banner", ahead_text),
      div(class = "vs-tracks",
        div(class = "vs-track",
          div(class = "vs-track-label human", "\U0001F9D1 You"),
          mini_pips(rv$stage),
          mini_cards(rv$cards),
          if (rv$human_finished_match) div(class = "vs-finished-tag", "\U0001F3C1 Finished!")
        ),
        div(class = "vs-track",
          div(class = "vs-track-label computer", "\U0001F916 Computer"),
          mini_pips(rv$comp_stage),
          mini_cards(rv$comp_cards),
          if (rv$comp_finished_match) div(class = "vs-finished-tag", "\U0001F3C1 Finished!")
        )
      )
    )
  })

  output$new_game_area <- renderUI({
    actionButton("new_game", "\U0001F504 New Game (fresh shuffle)", class = "btn-choice btn-new-game")
  })

  ## ---- 7.5 live odds board ----------------------------------------------
  output$odds_panel <- renderUI({

    toggle_btn <- actionButton(
      "toggle_odds",
      if (isTRUE(rv$odds_visible)) "\U0001F648 Hide" else "\U0001F441\UFE0F Show",
      class = "btn-toggle-odds"
    )

    # Collapsed ("play fair") state -- odds math still runs live under the
    # hood, it's just not rendered, so nothing about game logic changes.
    if (!isTRUE(rv$odds_visible)) {
      return(
        div(class = "odds-panel odds-panel-collapsed",
          h5(span("Live Odds — Stage ", rv$stage), toggle_btn),
          div(class = "odds-hidden-note", "\U0001F576\UFE0F Odds are hidden — playing it fair.")
        )
      )
    }

    remaining <- remaining_deck(rv)

    body <- if (isTRUE(rv$shuffling)) {
      div(class = "history-empty", "Odds will appear once the deck is shuffled.")
    } else {
      switch(rv$stage,
        `1` = {
          o <- odds_color(remaining)
          tagList(
            odds_bar_row("● Black", o$pct[o$option == "Black"], "fill-black"),
            odds_bar_row("● Red", o$pct[o$option == "Red"], "fill-red")
          )
        },
        `2` = {
          ref <- rv$cards$s1
          o <- odds_higher_lower(remaining, ref$value)
          push_n <- o$n[o$option == "Push"]
          tagList(
            div(style = "font-size:0.78rem;color:#9aa0a8;margin-bottom:10px;",
                paste0("vs. ", ref$rank, ref$symbol)),
            odds_bar_row("↑ Higher", o$pct[o$option == "Higher"], "fill-higher"),
            odds_bar_row("↓ Lower", o$pct[o$option == "Lower"], "fill-lower"),
            if (push_n > 0) odds_bar_row("⚠ Push (tie → auto-fail)", o$pct[o$option == "Push"], "fill-push")
          )
        },
        `3` = {
          lo_card <- if (rv$cards$s1$value < rv$cards$s2$value) rv$cards$s1 else rv$cards$s2
          hi_card <- if (rv$cards$s1$value < rv$cards$s2$value) rv$cards$s2 else rv$cards$s1
          o <- odds_inside_outside(remaining, lo_card$value, hi_card$value)
          push_n <- o$n[o$option == "Push"]
          tagList(
            div(style = "font-size:0.78rem;color:#9aa0a8;margin-bottom:10px;",
                paste0("range ", lo_card$rank, lo_card$symbol, " – ", hi_card$rank, hi_card$symbol)),
            odds_bar_row("→← Inside", o$pct[o$option == "Inside"], "fill-inside"),
            odds_bar_row("↔ Outside", o$pct[o$option == "Outside"], "fill-outside"),
            if (push_n > 0) odds_bar_row("⚠ Push (matches edge → auto-fail)", o$pct[o$option == "Push"], "fill-push")
          )
        },
        `4` = {
          o <- odds_suit(remaining)
          tagList(lapply(seq_len(nrow(o)), function(i) {
            odds_bar_row(paste(o$symbol[i], o$option[i]), o$pct[i], "fill-suit")
          }))
        }
      )
    }

    div(class = "odds-panel",
      h5(span("Live Odds — Stage ", rv$stage), toggle_btn),
      body
    )
  })

  ## ---- 7.6 stats panels (collapsible accordion) ----------------------------

  # "Current Session" — the live, moment-to-moment readout
  output$panel_current_session <- renderUI({
    remaining_n <- max(0, nrow(rv$deck) - rv$cursor + 1)

    div(class = "stat-grid",
      stat_tile("Current Stage", rv$stage),
      stat_tile("Cards Left", remaining_n),
      stat_tile("Current Streak", paste0(rv$current_drought, " cards")),
      stat_tile("Deck Passes", rv$pass),
      stat_tile("Restarts", rv$restarts)
    )
  })

  # "Performance" — lifetime-of-session aggregates
  output$panel_performance <- renderUI({
    total_rounds <- length(rv$history)
    wins <- sum(vapply(rv$history, function(h) h$outcome == "WIN", logical(1)))
    win_rate <- if (total_rounds == 0) 0 else round(100 * wins / total_rounds, 1)

    total_fails <- sum(rv$fail_stage_counts)
    fail_pct <- if (total_fails == 0) rep(0, 4) else round(100 * rv$fail_stage_counts / total_fails, 1)

    avg_cards <- if (length(rv$win_cards_log) == 0) NA else round(mean(rv$win_cards_log), 1)
    avg_restarts <- if (length(rv$win_restarts_log) == 0) NA else round(mean(rv$win_restarts_log), 1)
    avg_penetration <- if (length(rv$pass_penetrations) == 0) NA else round(mean(rv$pass_penetrations), 1)
    streak_label <- if (rv$longest_streak >= 5) "Full ride!" else paste0("Stage ", rv$longest_streak)

    tagList(
      div(class = "stat-grid",
        stat_tile("Win Rate", paste0(win_rate, "%")),
        stat_tile("Rounds Played", total_rounds),
        stat_tile("Longest Streak", streak_label),
        stat_tile("Longest Drought", paste0(rv$longest_drought, " cards")),
        stat_tile("Avg Cards / Bus", fmt_stat(avg_cards)),
        stat_tile("Avg Restarts / Bus", fmt_stat(avg_restarts)),
        stat_tile("Deck Penetration", fmt_stat(avg_penetration, "%")),
        stat_tile("Drinks Taken", rv$drink_count)
      ),
      div(class = "fail-breakdown",
        div(class = "fail-breakdown-title", "Bust-Out Stage Breakdown"),
        if (total_fails == 0) {
          div(class = "history-empty", "No fails yet.")
        } else {
          tagList(lapply(1:4, function(i) odds_bar_row(paste0("Stage ", i), fail_pct[i], "fill-red")))
        }
      )
    )
  })

  # "History Log" — the running log of past rounds
  output$panel_history <- renderUI({
    if (length(rv$history) == 0) {
      div(class = "history-empty", "No rounds played yet.")
    } else {
      div(class = "history-list",
        lapply(rv$history, function(h) {
          cls <- if (h$outcome == "WIN") "win" else "fail"
          label <- if (h$outcome == "WIN") "WIN" else paste0("Died: Stage ", h$died_on)
          top_choice <- h$odds[which.max(h$odds$pct), ]
          odds_txt <- paste0(top_choice$option, " ", top_choice$pct, "%")
          div(class = paste("history-item", cls),
            span(paste0("Pass ", h$pass, " — ", label)),
            span(class = "history-badge", odds_txt)
          )
        })
      )
    }
  })

  # "Vs Computer" — only ever shown once Vs Computer has been played
  output$panel_vs_computer <- renderUI({
    if (!isTRUE(rv$vs_computer_used)) return(NULL)

    vc_history <- Filter(function(h) identical(h$mode, "vs_computer"), rv$history)
    vc_total <- length(vc_history)
    vc_wins <- sum(vapply(vc_history, function(h) h$outcome == "WIN", logical(1)))
    human_rate <- if (vc_total == 0) 0 else round(100 * vc_wins / vc_total, 1)
    comp_rate <- if (rv$comp_attempts == 0) 0 else round(100 * rv$comp_wins / rv$comp_attempts, 1)

    tagList(
      div(class = "stat-grid",
        stat_tile("Your Win Rate", paste0(human_rate, "%")),
        stat_tile("Computer Win Rate", paste0(comp_rate, "%")),
        stat_tile("Computer's Best", paste0("Stage ", rv$comp_longest_streak)),
        stat_tile("Head-to-Head", paste0(rv$h2h_human_wins, " – ", rv$h2h_comp_wins))
      ),
      if (rv$h2h_ties > 0) {
        div(class = "odds-push-note", paste0("(", rv$h2h_ties, if (rv$h2h_ties == 1) " tie)" else " ties)"))
      }
    )
  })

  # Accordion panels start collapsed; Shiny suspends renderUI for outputs
  # that are hidden on first render and (unlike tabsetPanel) the accordion's
  # client-side toggle doesn't notify Shiny to resume them. Force these to
  # always compute so expanding a collapsed panel isn't left blank.
  outputOptions(output, "panel_current_session", suspendWhenHidden = FALSE)
  outputOptions(output, "panel_performance", suspendWhenHidden = FALSE)
  outputOptions(output, "panel_history", suspendWhenHidden = FALSE)
  outputOptions(output, "panel_vs_computer", suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
