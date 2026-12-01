# Biritch

Contract Bridge in your browser, built as a single-file Gendl / Prompt Lab web application.

## Features (Milestone 1)

- **Complete Contract Bridge Engine**: Standard 52-card deck, 16-board Duplicate dealer and vulnerability rotation, full bidding auction (`1C`–`7NT`, Pass, Double, Redouble, passed-out hands, exact declarer and dummy determination), strict follow-suit card play, and exact Duplicate Bridge scoring (part-scores, games, small/grand slams, doubled/redoubled trick values, overtricks, insult bonuses, and NV/V undertrick penalties).
- **SAYC-Inspired Computer AI**: Responsive bidding and card-play AI (1NT 15–17 balanced, 5-card majors, better minor, strong 2C, weak 2s, Stayman, overcalls, doubles; 4th-best/honor leads, 2nd hand low, 3rd hand high, cheap 4th-hand wins, ruffing, and weak-suit discards).
- **Play Immediately or With Friends**: One-click **Play the computer** (sit South with three computer seats, controlling both N-S hands whenever your partnership declares) or **New table** for 1–4 humans via a shareable URL with per-seat Human/Computer toggles and a live **Games being played** lobby.
- **Graphical SVG Playing Cards**: Crisp 2.5:3.5 vector cards with classic pip layouts (2–10), stylized court art (J/Q/K), ornate Ace of Spades, geometric card backs, and an instant **2-color / 4-color deck** toggle on a responsive green-baize table.

## Files

- `biritch.lisp` — Single self-contained Prompt Lab–admissible model file (no `in-package`, zero foreign definitions, Parenscript client code, `bordeaux-threads` locking).
- `admit.lisp` — Cold-compile Prompt Lab admission checker (`biritch-admit:check`).
- `load.lisp` — Compiles/loads `biritch.lisp` into `:biritch` and publishes `/biritch` on `net.aserve:*wserver*`.
- `tests.lisp` — Automated rules, scoring, security, and multi-deal AI simulation test suite.

## Usage

### Check Prompt Lab Admission

```lisp
(load "/projects/gw/biritch/admit.lisp")
(biritch-admit:check "/projects/gw/biritch/biritch.lisp")
;; => (:ADMITTED T :WARNINGS NIL)
```

### Load and Publish Locally

```lisp
(load "/projects/gw/biritch/load.lisp")
```

Then open `/biritch` on the local Gendl web server.

### Run the Automated Test Suite

```lisp
(load "/projects/gw/biritch/tests.lisp")
(biritch-tests:run-all)
```

## License

AGPL-3.0-or-later.
