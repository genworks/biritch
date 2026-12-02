# Biritch

Contract Bridge in your browser, built as a modular `cl-lite` Gendl / Prompt Lab web application.

## Features

- **Complete Contract Bridge Engine**: Standard 52-card deck, 16-board Duplicate dealer and vulnerability rotation, full bidding auction (`1C`–`7NT`, Pass, Double, Redouble, passed-out hands, exact declarer and dummy determination), strict follow-suit card play, and exact Duplicate Bridge scoring (part-scores, games, small/grand slams, doubled/redoubled trick values, overtricks, insult bonuses, and NV/V undertrick penalties).
- **SAYC-Inspired Computer AI & Lookahead Play**: Natural openings, responses, Stayman, Jacoby Transfers (`2D -> 2H`, `2H -> 2S`), Blackwood `4NT` Ace-asking, overcalls, and doubles, plus void-aware Monte Carlo lookahead card play bounded under 45 ms per play.
- **Claim Tricks, 4-Hand Review & Auction Meanings**: Claim remaining tricks (instant in solo play, opponent Accept/Decline in multiplayer), compact end-of-hand 4-hand starting deal review with HCP, and hover/tap plain-English auction bid explanations.
- **Duplicate or Rubber Bridge Scoring, Audio & Chat**: Switch between Duplicate scoring and classic Rubber Bridge (Below/Above-the-Line, automatic vulnerability, 500/700 Rubber bonuses, We/They score pad), subtle procedural WebAudio card sounds with Mute toggle, and live HTML-escaped Table Chat.
- **Beginner-Friendly Learning Aids**:
  - **Hint** button in both Bidding and Card Play highlighting the suggested bid or card with a plain-English 1-sentence explanation of why.
  - **Undo / Take back** button in solo play against the computer to cleanly revert to your previous decision point.
  - Collapsible **Bridge Quick Guide** covering HCP counting, SAYC bidding basics, Dummy and trick play, and Duplicate scoring.
- **Play Immediately or With Friends**: One-click **Play the computer** (sit South with three computer seats, controlling both N-S hands whenever your partnership declares) or **New table** for 1–4 humans via a shareable URL with per-seat Human/Computer toggles and a live **Games being played** lobby.
- **Graphical SVG Playing Cards**: Crisp 2.5:3.5 vector cards with classic pip layouts (2–10), stylized court art (J/Q/K), ornate Ace of Spades, geometric card backs, and instant **2-color / 4-color deck** and **Large Cards (Jumbo-Index)** accessibility toggles on a responsive green-baize table.

## Layout

- `source/` — Modular `cl-lite` sources ordered by `source/file-ordering.sexp`:
  - `package.lisp`, `cards.lisp`, `rules.lisp`, `ai.lisp`, `table.lisp`, `page.lisp`, `app.lisp`
- `*.sexp` & `biritch.asd` — `cl-lite` metadata and generated ASDF system definition.
- `build/handover.lisp` — Assembles the single Prompt Lab–deployable model file (`biritch-build:write-handover`).
- `admit.lisp` — Cold-compile Prompt Lab admission checker (`biritch-admit:check`).
- `load.lisp` — Loads via `(gdl:cl-lite here)` and publishes `/biritch` on `net.aserve:*wserver*`.
- `ci/cold-load.lisp` — Cold-image ASDF load, HTTP smoke check, handover admission, and test runner.
- `tests.lisp` — Automated rules, scoring, hint, undo, security, and multi-deal AI simulation test suite.

## Usage

### Load and Publish Locally

```lisp
(load "/projects/gw/biritch/load.lisp")
```

### Regenerate `biritch.asd` from `.sexp` Metadata

```lisp
(gdl:cl-lite "/projects/gw/biritch/" :create-asd-file? t)
```

### Build and Check Prompt Lab Handover Admission

```lisp
(load "/projects/gw/biritch/build/handover.lisp")
(biritch-build:write-handover "/tmp/biritch-handover.lisp")
(load "/projects/gw/biritch/admit.lisp")
(biritch-admit:check "/tmp/biritch-handover.lisp")
;; => (:ADMITTED T :WARNINGS NIL)
```

### Run the Automated Test Suite

```lisp
(load "/projects/gw/biritch/tests.lisp")
(biritch-tests:run-all)
```

## License

AGPL-3.0-or-later.
