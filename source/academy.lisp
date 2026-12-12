;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/academy.lisp -- Biritch Academy: zero-jargon interactive lessons,
;;; searchable plain-English glossary, and Beginner Coach helpers.
;;; Biritch, Contract Bridge in Gendl.  The deployable single file is built from
;;; source/ in file-ordering.sexp order by build/handover.lisp.

(in-package :biritch)

;;; ---------------- Plain-English Beginner Glossary ----------------

(defparameter *br-academy-glossary*
  '((:id "trick" :term "Trick" :category "Card Play"
     :short "One round of play where each of the four players puts down one card in clockwise order; the highest card wins the round."
     :example "West leads 7♠, North plays 10♠, East plays Q♠, and you play A♠ — you win the trick for your side.")
    (:id "lead" :term "Lead" :category "Card Play"
     :short "The first card played to start a new trick, which sets the suit everyone else must follow if they can."
     :example "If you lead a Heart, the other three players must play a Heart if they hold one.")
    (:id "follow-suit" :term "Follow Suit" :category "Card Play"
     :short "Playing a card in the same suit as the card that was led to the trick; this is mandatory whenever you hold that suit."
     :example "When a Diamond is led and you hold K♦ and A♠, you must play K♦.")
    (:id "discard" :term "Discard" :category "Card Play"
     :short "Throwing away an unneeded card from another suit when you have none of the led suit and do not trump."
     :example "Clubs are led in No-Trump and you have zero Clubs, so you discard a low 2♦ and save your Aces.")
    (:id "trump" :term "Trump" :category "Card Play"
     :short "The special suit named by the winning contract that outranks all cards of the other three suits."
     :example "When Spades are trump, even the 2♠ beats the A♥ if you have no Hearts left.")
    (:id "ruff" :term "Ruff" :category "Card Play"
     :short "Playing a trump card when you have run out of the led suit in order to win the trick."
     :example "You are out of Hearts, so you ruff the opponents' A♥ with your 3♠.")
    (:id "dummy" :term "Dummy" :category "Roles"
     :short "The partner of the Declarer, whose 13 cards are laid face-up on the table after the opening lead and played by the Declarer."
     :example "After West leads, North lays their hand face-up as Dummy and you play both South and North.")
    (:id "declarer" :term "Declarer" :category "Roles"
     :short "The player on the winning side who first named the contract's suit (or No-Trump) and plays both partnership hands."
     :example "If your partnership wins the auction in 4♠ and you bid Spades first, you are Declarer.")
    (:id "defender" :term "Defender" :category "Roles"
     :short "Either of the two opponents trying to stop the Declarer from winning the number of tricks promised by the contract."
     :example "When East-West win the auction, you and North are the Defenders.")
    (:id "book" :term "Book" :category "Bidding"
     :short "The first 6 tricks (out of 13) automatically added to every bid level, so a 1-level bid actually promises 1 + 6 = 7 tricks."
     :example "A contract of 3NT means 3 + 6 = 9 tricks; 4♥ means 4 + 6 = 10 tricks.")
    (:id "bid" :term "Bid" :category "Bidding"
     :short "A call naming a level (1 to 7) and a suit or No-Trump, offering to win 6 + level tricks if it becomes the contract."
     :example "Bidding 1♠ offers to win 7 tricks with Spades as trump.")
    (:id "auction" :term "Auction" :category "Bidding"
     :short "The opening round of bidding where players take turns bidding higher or passing to decide the final contract."
     :example "The auction ends once three players in a row say Pass after a bid.")
    (:id "pass" :term "Pass" :category "Bidding"
     :short "Declining to raise or make a new bid on your turn during the auction."
     :example "With fewer than 12 high-card points, you normally Pass to open.")
    (:id "contract" :term "Contract" :category "Bidding"
     :short "The final winning bid of the auction, naming the trump suit (or No-Trump) and how many tricks the Declarer must win."
     :example "In a contract of 4♠ by South, North-South need 10 of 13 tricks with Spades as trump.")
    (:id "nt" :term "No-Trump (NT)" :category "Bidding"
     :short "A contract with no trump suit at all, where the highest card of the led suit always wins the trick."
     :example "3NT requires 9 tricks with no trumps — high cards and long suits rule.")
    (:id "hcp" :term "HCP" :category "Hand Strength"
     :short "High-Card Points: a simple 4-3-2-1 scale (Ace = 4, King = 3, Queen = 2, Jack = 1) used to measure a hand's strength."
     :example "There are 40 HCP in the whole deck; 12–13+ HCP is usually enough to open the bidding.")
    (:id "fit" :term "Fit" :category "Hand Strength"
     :short "Holding at least 8 cards in the same suit combined between your hand and your partner's hand."
     :example "If you hold 5 Hearts and partner holds 3 Hearts, you have an 8-card Heart fit.")
    (:id "finesse" :term "Finesse" :category "Tactics"
     :short "Leading a low card toward a gap like A-Q so you can win cheaply with the Queen when the missing King sits in front of it."
     :example "Lead low from South toward North's A♠-Q♠; if West plays low, insert Q♠ to trap West's K♠.")
    (:id "promotion" :term "Promotion" :category "Tactics"
     :short "Leading a high honor to force out an opponent's higher card so your remaining cards in that suit become winners."
     :example "Lead K♠ from K-Q-J to drive out the opponents' A♠, promoting your Q♠ and J♠.")
    (:id "part-score" :term "Part-Score" :category "Scoring"
     :short "Any contract whose trick score is under 100 points (like 1NT, 2♥, or 3♦), earning a +50 bonus when made."
     :example "Making 2♠ scores 60 below + 50 part-score bonus = +110.")
    (:id "game" :term "Game" :category "Scoring"
     :short "A contract scoring 100+ trick points (3NT, 4♥, 4♠, 5♣, or 5♦), usually needing ~25 combined HCP and awarding a huge +300/+500 bonus."
     :example "Making 4♠ non-vulnerable earns 120 + 300 Game bonus = +420!")
    (:id "slam" :term "Slam" :category "Scoring"
     :short "A high-scoring contract to win 12 tricks (Small Slam, 6-level) or all 13 tricks (Grand Slam, 7-level)."
     :example "With 33+ combined HCP, bidding and making 6NT wins a +500/+750 slam bonus.")
    (:id "vulnerability" :term "Vulnerability" :category "Scoring"
     :short "A board status that raises both Game/Slam bonuses and undertrick penalties for the marked side."
     :example "A vulnerable Game pays +500 instead of +300, but going down costs 100 per trick instead of 50.")
    (:id "duplicate" :term "Duplicate" :category "Scoring"
     :short "The standard modern scoring format where every hand is scored independently and compared against other tables playing the same cards."
     :example "In Duplicate, your score depends on how well you bid and play the deal relative to the par/field.")
    (:id "imp" :term "IMP" :category "Scoring"
     :short "International Match Point: a comparison scale turning the point difference between two tables on the same deal into match points."
     :example "Scoring +420 at your table while the other table scores +170 gains +250, which equals +6 IMPs.")
    (:id "stayman" :term "Stayman" :category "Conventions"
     :short "An artificial 2♣ response after partner opens 1NT that asks: 'Do you have a 4-card Heart or Spade suit?'"
     :example "Partner opens 1NT; you hold 10 HCP and 4 Spades, so you bid 2♣ Stayman to check for an 8-card fit.")
    (:id "jacoby-transfer" :term "Jacoby Transfer" :category "Conventions"
     :short "After partner opens 1NT, bidding 2♦ shows 5+ Hearts (asking partner to bid 2♥) and 2♥ shows 5+ Spades (asking for 2♠)."
     :example "Over 1NT with 5 Spades, bid 2♥ so the strong 1NT hand becomes Declarer in Spades.")
    (:id "opening-lead" :term "Opening Lead" :category "Card Play"
     :short "The very first card played to Trick 1 by the defender sitting immediately left of Declarer, before Dummy is exposed."
     :example "Lead the top of touching honors (K from K-Q-J) or 4th-best from your longest suit against No-Trump.")
    (:id "honors" :term "Honors" :category "Hand Strength"
     :short "The five top cards in a suit: Ace, King, Queen, Jack, and Ten (the top four carry High-Card Points)."
     :example "Holding K-Q-J is a touching honor sequence — great for leading and promoting tricks.")
    (:id "balanced-hand" :term "Balanced Hand" :category "Hand Strength"
     :short "A hand with no voids, no singletons, and at most one doubleton (shapes 4-3-3-3, 4-4-3-2, or 5-3-3-2)."
     :example "With 15–17 HCP and a balanced hand, open 1NT.")
    (:id "void" :term "Void" :category "Hand Strength"
     :short "Having zero cards in a suit. With a trump suit, a void lets you ruff that suit every time it is led; in No-Trump it is a hole the opponents can run their long suit through. Once you find a trump fit, the hand that will be Dummy counts a void as 5 points (3 with only three trumps)."
     :example "Hearts are trump and you have no Clubs: each Club the opponents lead, you ruff. In No-Trump those same Clubs would win trick after trick for them.")
    (:id "singleton" :term "Singleton" :category "Hand Strength"
     :short "Exactly one card in a suit. Once it has been played you are void there, so with a trump suit you can ruff that suit. Once you find a trump fit, the hand that will be Dummy counts a singleton as 3 points (2 with only three trumps)."
     :example "Holding only the 7♦ is a Diamond singleton: after the 7♦ is gone, you can ruff the next Diamond.")
    (:id "doubleton" :term "Doubleton" :category "Hand Strength"
     :short "Exactly two cards in a suit. Once you find a trump fit, the hand that will be Dummy counts a doubleton as 1 point."
     :example "Q♣-4♣ is a Club doubleton: after two rounds of Clubs you can start ruffing them.")
    (:id "overtrick" :term "Overtrick" :category "Scoring"
     :short "Any trick won beyond the number required by your contract, adding extra bonus points."
     :example "Bidding 2♠ (needing 8 tricks) and winning 9 tricks scores 1 overtrick (+30).")
    (:id "undertrick" :term "Undertrick" :category "Scoring"
     :short "Each trick by which Declarer falls short of the contract target, awarding penalty points to the defenders."
     :example "Winning only 8 tricks in a 3NT contract (needing 9) is 'down 1' — 1 undertrick.")
    (:id "double" :term "Double (X)" :category "Bidding"
     :short "A call made over an opponent's bid either to raise the stakes for penalty or (at low levels) to ask partner to pick a suit."
     :example "Over opponent's 1♥ opening with 13 HCP and shortness in Hearts, X is a Takeout Double."))
  "Searchable beginner-friendly glossary for Biritch Academy.")

(defun br-academy-glossary ()
  "Return all plain-English glossary entries."
  *br-academy-glossary*)

(defun br-academy-find-term (term-or-id)
  "Look up a glossary entry by :id or :term (case-insensitive)."
  (when (and (stringp term-or-id) (plusp (length term-or-id)))
    (find-if (lambda (g)
               (or (string-equal (getf g :id) term-or-id)
                   (string-equal (getf g :term) term-or-id)))
             *br-academy-glossary*)))

(defun br-academy-search-glossary (query)
  "Filter glossary entries matching QUERY across term, category, short definition, and example."
  (let ((q (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) (or query "")))))
    (if (zerop (length q))
        *br-academy-glossary*
        (remove-if-not
         (lambda (g)
           (or (search q (string-downcase (getf g :term)))
               (search q (string-downcase (getf g :category)))
               (search q (string-downcase (getf g :short)))
               (search q (string-downcase (getf g :example)))))
         *br-academy-glossary*))))

;;; ---------------- Chapters & Lessons ----------------

(defparameter *br-academy-chapters*
  '((:num 1 :title "What Is a \"Trick\"?"
     :tagline "Play one card each, follow suit, throw away losers, and work as a team.")
    (:num 2 :title "Trumps & The \"Dummy\""
     :tagline "Discover the trump superpower and learn to play both your hand and Partner's.")
    (:num 3 :title "Card-Play Superpowers"
     :tagline "Promote winners, set up long suits, trap Kings with finesses, and time your trumps.")
    (:num 4 :title "Measuring Strength & MiniBridge"
     :tagline "Count 4-3-2-1 High-Card Points, spot 8-card fits, value voids and short suits, and play MiniBridge with zero bidding.")
    (:num 5 :title "Bidding Demystified"
     :tagline "Crack the +6 Book code, climb the suit ladder, open, answer Partner, and reach Game.")
    (:num 6 :title "Defense & Classic Conventions"
     :tagline "Make smart opening leads, apply Second Hand Low / Third Hand High, and use Stayman & Transfers."))
  "Six progressive beginner chapters in Biritch Academy.")

(defun br-ac-cards (&rest codes)
  "Parse a list of short card codes like \"SA\" into sorted card objects."
  (mapcar (lambda (code)
            (or (br-parse-card code)
                (error "Invalid academy card code: ~s" code)))
          codes))

(defun br-ac-hands (north east south west)
  "Build a 4-seat hand alist from lists of card codes."
  (list (cons :north (br-sort-hand (apply #'br-ac-cards north)))
        (cons :east  (br-sort-hand (apply #'br-ac-cards east)))
        (cons :south (br-sort-hand (apply #'br-ac-cards south)))
        (cons :west  (br-sort-hand (apply #'br-ac-cards west)))))

(defparameter *br-academy-lessons*
  (list
   ;; ===== CHAPTER 1: What Is a "Trick"? =====
   (list :id "1.1" :chapter 1 :num 1
         :title "Your First Trick"
         :kind :play
         :goal "Win this trick by playing a Spade higher than East's Queen of Spades."
         :terms '("Trick" "Lead")
         :takeaway "In every trick, all four players play one card clockwise. The highest card of the led suit wins the trick!"
         :trump :nt
         :target-tricks 1
         :finish-after-tricks 1
         :human-controls '(:south)
         :hands (br-ac-hands '("ST" "H3" "D4")
                             '("SQ" "H5" "D6")
                             '("SA" "S9" "C2")
                             '("S7" "H8" "D9"))
         :initial-trick (list (cons :west (br-parse-card "S7"))
                              (cons :north (br-parse-card "ST"))
                              (cons :east (br-parse-card "SQ")))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("SA")
                       :hint "Ace is the highest card in every suit (A beats K, Q, J, 10...). Click A♠ to beat East's Q♠!"
                       :hint-code "SA"
                       :good "Nice! Your A♠ beats West's 7♠, North's 10♠, and East's Q♠ — you won the trick for North-South!"
                       :wrong-rules '(("S9" . "Watch East's Q♠ on the table! A 9♠ is lower than a Queen, so East would win the trick. Try your Ace (A♠)!"))
                       :wrong-default "You must play a Spade higher than Q♠ to win this trick.")))

   (list :id "1.2" :chapter 1 :num 2
         :title "Following Suit"
         :kind :play
         :goal "Hearts were led — follow suit and beat West's Jack of Hearts."
         :terms '("Follow Suit" "Lead" "Trick")
         :takeaway "Whenever you hold at least one card in the suit that was led, you MUST play that suit (follow suit)."
         :trump :nt
         :target-tricks 1
         :finish-after-tricks 1
         :allow-illegal-feedback? t
         :human-controls '(:south)
         :hands (br-ac-hands '("H5" "D3" "C4" "S2")
                             '("H9" "D6" "C7" "S6")
                             '("HK" "H3" "SA" "D4")
                             '("HJ" "D9" "C8" "S8"))
         :initial-trick (list (cons :west (br-parse-card "HJ"))
                              (cons :north (br-parse-card "H5"))
                              (cons :east (br-parse-card "H9")))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("HK")
                       :hint "You hold two Hearts (K♥ and 3♥), so you must play a Heart. Play K♥ to beat West's J♥!"
                       :hint-code "HK"
                       :good "Spot-on! You followed suit with a Heart and your K♥ beat West's J♥."
                       :wrong-rules '((:illegal . "Hold on! West led a Heart (♥), and you hold Hearts (K♥ and 3♥). In bridge, you must follow the led suit when you have one!")
                                      ("H3" . "Good job following suit with a Heart, but 3♥ is lower than West's J♥! Play K♥ to win the trick."))
                       :wrong-default "Hearts were led — play K♥ to follow suit and win the trick.")))

   (list :id "1.3" :chapter 1 :num 3
         :title "Throwing Away (Discarding)"
         :kind :play
         :goal "You have zero Clubs! Discard wisely on Trick 1 so you win the next 2 tricks."
         :terms '("Discard" "Void" "No-Trump (NT)")
         :takeaway "When you have none of the led suit in No-Trump, no card can win that trick — throw away a loser and guard your Aces and Kings!"
         :trump :nt
         :target-tricks 2
         :human-controls '(:south)
         :hands (br-ac-hands '("C3" "S5" "D4")
                             '("C6" "S7" "D8")
                             '("SA" "SK" "D2")
                             '("CA" "S4" "D6"))
         :initial-trick (list (cons :west (br-parse-card "CA"))
                              (cons :north (br-parse-card "C3"))
                              (cons :east (br-parse-card "C6")))
         :bot-script '((1 :west . "S4") (1 :north . "S5") (1 :east . "S7")
                       (2 :west . "D6") (2 :north . "D4") (2 :east . "D8"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("D2")
                       :hint "Since Clubs were led and there is no trump suit, no card you play can beat A♣. Throw away your low 2♦!"
                       :hint-code "D2"
                       :good "Smart discard! You tossed your weak 2♦ and saved both A♠ and K♠."
                       :wrong-default "Careful! Since Clubs were led and there are no trumps, throwing A♠ or K♠ wastes a sure winner. Discard your 2♦ instead!")
                 (list :trick 1 :seat :south
                       :accept '("SA" "SK")
                       :hint "Play either A♠ or K♠ to win Trick 2!"
                       :hint-code "SK"
                       :good "Trick 2 won! Now cash your last Spade to finish with 2 tricks.")
                 (list :trick 2 :seat :south
                       :accept '("SA" "SK")
                       :hint "Cash your last Spade winner!"
                       :hint-code "SA"
                       :good "Two out of three tricks won — clean discarding!")))

   (list :id "1.4" :chapter 1 :num 4
         :title "Teamwork with Partner"
         :kind :play
         :goal "Partner (North) already played K♦ to win Trick 1! Don't waste your A♦ on the same trick."
         :terms '("Trick" "Follow Suit")
         :takeaway "Bridge is a partnership game: when Partner is already winning the trick, play a low card and save your higher winner for later!"
         :trump :nt
         :target-tricks 2
         :human-controls '(:south :north)
         :hands (br-ac-hands '("DK" "D3")
                             '("D9" "D5")
                             '("DA" "D7")
                             '("D4" "DQ"))
         :initial-trick (list (cons :west (br-parse-card "D4"))
                              (cons :north (br-parse-card "DK"))
                              (cons :east (br-parse-card "D9")))
         :bot-script '((1 :east . "D5") (1 :west . "DQ"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("D7")
                       :hint "North (your partner!) already beat 4♦ and 9♦ with K♦. Play your low 7♦ so you keep A♦ for Trick 2!"
                       :hint-code "D7"
                       :good "Great teamwork! Partner's K♦ takes Trick 1, and your A♦ stays ready for Trick 2."
                       :wrong-rules '(("DA" . "Don't overtake Partner's winning King! If you play A♦ now, you crash your own Ace and King together and West's Q♦ will win Trick 2. Play 7♦ instead!"))
                       :wrong-default "Let Partner's K♦ win Trick 1 by playing 7♦.")
                 (list :trick 1 :seat :north
                       :accept '("D3")
                       :hint "Lead North's 3♦ over to your A♦!"
                       :hint-code "D3"
                       :good "North leads 3♦ toward South's A♦...")
                 (list :trick 1 :seat :south
                       :accept '("DA")
                       :hint "Win Trick 2 with your saved A♦!"
                       :hint-code "DA"
                       :good "Both tricks won through partnership teamwork!")))

   ;; ===== CHAPTER 2: Trumps & The "Dummy" =====
   (list :id "2.1" :chapter 2 :num 1
         :title "The Trump Suit Superpower"
         :kind :play
         :goal "Spades (♠) are Trump! You are out of Hearts — use a trump card to beat West's A♥."
         :terms '("Trump" "Ruff" "Void")
         :takeaway "When you have none of the led suit, even the lowest card of the trump suit beats an opponent's Ace!"
         :trump :spades
         :target-tricks 1
         :finish-after-tricks 1
         :human-controls '(:south)
         :hands (br-ac-hands '("H5" "D3" "C4")
                             '("H8" "DQ" "C5")
                             '("S2" "DK" "D4")
                             '("HA" "D9" "C3"))
         :initial-trick (list (cons :west (br-parse-card "HA"))
                              (cons :north (br-parse-card "H5"))
                              (cons :east (br-parse-card "H8")))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("S2")
                       :hint "You have zero Hearts, and Spades (♠) are trump. Click your 2♠ to ruff (trump) West's A♥!"
                       :hint-code "S2"
                       :good "Boom! Even the tiny 2♠ outranks A♥ because Spades are trump. That move is called a ruff!"
                       :wrong-default "Playing a Diamond just gives the trick to West's A♥. You are out of Hearts, so play your trump 2♠!")))

   (list :id "2.2" :chapter 2 :num 2
         :title "Meet the Dummy"
         :kind :play
         :goal "North's hand is face-up as Dummy — you control BOTH North and South to win all 3 tricks!"
         :terms '("Dummy" "Declarer" "No-Trump (NT)")
         :takeaway "Once the first card is led, Partner's hand goes face-up as the Dummy, and Declarer chooses the cards for both hands."
         :trump :nt
         :target-tricks 3
         :human-controls '(:north :south)
         :hands (br-ac-hands '("SA" "SQ" "D4")
                             '("S9" "DJ" "C7")
                             '("S6" "DK" "D2")
                             '("S5" "D9" "C8"))
         :initial-trick (list (cons :west (br-parse-card "S5")))
         :bot-script '((0 :east . "S9")
                       (1 :east . "C7") (1 :west . "C8")
                       (2 :east . "DJ") (2 :west . "D9"))
         :steps (list
                 (list :trick 0 :seat :north
                       :accept '("SA" "SQ")
                       :hint "You are playing from North (Dummy) right now! Click A♠ or Q♠ to win Trick 1."
                       :hint-code "SA"
                       :good "Nice! Now follow with South's forced Spade."
                       :wrong-default "North has Spades — follow suit with A♠ or Q♠!")
                 (list :trick 0 :seat :south
                       :accept '("S6")
                       :hint "Play South's 6♠ to complete Trick 1."
                       :hint-code "S6"
                       :good "North won Trick 1 and keeps the lead!")
                 (list :trick 1 :seat :north
                       :accept '("SQ" "SA" "D4")
                       :hint "Cash North's high Spade (or lead 4♦ to South's K♦)!"
                       :hint-code "SQ"
                       :good "Great — Dummy's top Spade wins Trick 2!")
                 (list :trick 1 :seat :south
                       :accept '("D2" "S6")
                       :hint "Throw away South's low 2♦ and keep K♦ high."
                       :hint-code "D2"
                       :good "One more trick left — lead 4♦ to K♦!"
                       :wrong-rules '(("DK" . "Save your K♦! Discard the low 2♦ so K♦ wins Trick 3.")))
                 (list :trick 2 :seat :north
                       :accept '("D4" "SQ" "SA")
                       :hint "Lead North's last card!"
                       :hint-code "D4"
                       :good "Leading to South's K♦...")
                 (list :trick 2 :seat :south
                       :accept '("DK")
                       :hint "Win Trick 3 with South's K♦!"
                       :hint-code "DK"
                       :good "3 out of 3 tricks won playing both North and South!")))

   (list :id "2.3" :chapter 2 :num 3
         :title "Count Your Sure Winners First"
         :kind :play
         :goal "You need 3 of 4 tricks in No-Trump. Stop and count your sure winners before leading from Dummy!"
         :terms '("Dummy" "No-Trump (NT)" "Lead")
         :takeaway "Always count your sure top winners across both hands first — cash them before giving opponents a chance to run their suit!"
         :trump :nt
         :target-tricks 3
         :human-controls '(:north :south)
         :hands (br-ac-hands '("CA" "SA" "SK" "H2")
                             '("C9" "S9" "HK" "HJ")
                             '("C4" "S4" "S3" "H3")
                             '("C6" "S7" "HA" "HQ"))
         :initial-trick (list (cons :west (br-parse-card "C6")))
         :bot-script '((0 :east . "C9")
                       (1 :east . "S9") (1 :west . "S7")
                       (2 :east . "HK") (2 :west . "HQ")
                       (3 :east . "HJ") (3 :west . "HA"))
         :steps (list
                 (list :trick 0 :seat :north
                       :accept '("CA")
                       :hint "Win Trick 1 with Dummy's A♣!"
                       :hint-code "CA"
                       :good "A♣ is trick #1 — follow low from South.")
                 (list :trick 0 :seat :south
                       :accept '("C4")
                       :hint "Follow suit with 4♣."
                       :hint-code "C4"
                       :good "Now count your sure winners: A♠ and K♠ make 3 sure winners! Avoid Hearts!")
                 (list :trick 1 :seat :north
                       :accept '("SA" "SK")
                       :hint "Don't touch Hearts (opponents hold A♥-K♥-Q♥)! Cash A♠ or K♠."
                       :hint-code "SA"
                       :good "Smart! Never give opponents the lead when you already have your target."
                       :wrong-rules '(("H2" . "Stop and count! You already have 3 sure winners (A♣, A♠, K♠). Leading 2♥ lets opponents cash A♥, K♥, and Q♥! Cash A♠ or K♠ instead."))
                       :wrong-default "Cash your sure winners (A♠ or K♠) — avoid Hearts!")
                 (list :trick 1 :seat :south
                       :accept '("S3" "S4")
                       :hint "Follow suit with a low Spade from South."
                       :hint-code "S3"
                       :good "Two tricks down, one sure winner left!")
                 (list :trick 2 :seat :north
                       :accept '("SK" "SA")
                       :hint "Cash your remaining top Spade in North!"
                       :hint-code "SK"
                       :good "Nice — 3 sure winners cashed!"
                       :wrong-rules '(("H2" . "Careful! Opponents still hold A♥, K♥, and Q♥. Cash your Spade winner first!")))
                 (list :trick 2 :seat :south
                       :accept '("S4" "S3")
                       :hint "Follow suit with South's last Spade."
                       :hint-code "S4"
                       :good "Target reached (3 tricks)! Play out the last card.")
                 (list :trick 3 :seat :north
                       :accept '("H2")
                       :hint "Play North's last card (2♥)."
                       :hint-code "H2"
                       :good "Playing North's last card...")
                 (list :trick 3 :seat :south
                       :accept '("H3")
                       :hint "Play South's last card (3♥)."
                       :hint-code "H3"
                       :good "3 out of 4 tricks secured! Counting sure winners saved the hand.")))

   (list :id "2.4" :chapter 2 :num 4
         :title "Trump Contract vs. No-Trump (NT)"
         :kind :play
         :goal "Hearts (♥) are Trump! West leads A♠ — in No-Trump you'd lose, but with trumps you can steal all 3 tricks!"
         :terms '("Trump" "No-Trump (NT)" "Ruff")
         :takeaway "A trump suit gives short suits magic power: a void lets you ruff opponents' Aces and turn losers into winners."
         :trump :hearts
         :target-tricks 3
         :human-controls '(:north :south)
         :hands (br-ac-hands '("S5" "H4" "C4")
                             '("SK" "C9" "C8")
                             '("H3" "CA" "CK")
                             '("SA" "SQ" "D7"))
         :initial-trick (list (cons :west (br-parse-card "SA")))
         :bot-script '((0 :east . "SK")
                       (1 :west . "D7") (1 :east . "C8")
                       (2 :west . "SQ") (2 :east . "C9"))
         :steps (list
                 (list :trick 0 :seat :north
                       :accept '("S5")
                       :hint "North must follow suit with 5♠."
                       :hint-code "S5"
                       :good "East plays K♠ — now South is void in Spades!")
                 (list :trick 0 :seat :south
                       :accept '("H3")
                       :hint "In No-Trump you'd be helpless against A♠. Here Hearts are trump — click 3♥ to ruff!"
                       :hint-code "H3"
                       :good "You ruffed West's A♠ with your 3♥! Now cash A♣ and K♣."
                       :wrong-default "Playing a Club lets West's A♠ win! Use your Heart trump (3♥) to ruff A♠!")
                 (list :trick 1 :seat :south
                       :accept '("CA" "CK")
                       :hint "Cash A♣ (or K♣)!"
                       :hint-code "CA"
                       :good "Trick 2 won!")
                 (list :trick 1 :seat :north
                       :accept '("C4")
                       :hint "Follow with 4♣ from North."
                       :hint-code "C4"
                       :good "Now win the last trick with your remaining high Club!")
                 (list :trick 2 :seat :south
                       :accept '("CA" "CK")
                       :hint "Cash your last Club!"
                       :hint-code "CK"
                       :good "Trick 3...")
                 (list :trick 2 :seat :north
                       :accept '("H4")
                       :hint "Play North's last card."
                       :hint-code "H4"
                       :good "All 3 tricks won — that's the power of a trump suit!")))

   ;; ===== CHAPTER 3: Card-Play Superpowers =====
   (list :id "3.1" :chapter 3 :num 1
         :title "Knocking Out the Boss (Promotion)"
         :kind :play
         :goal "Win 3 of 4 tricks in No-Trump! Drive out the opponents' A♠ first so your Q♠ and J♠ become unbeatable."
         :terms '("Promotion" "Honors" "No-Trump (NT)")
         :takeaway "When opponents hold the Ace above your King-Queen-Jack, lead a high honor right away to force out their Ace and promote the rest!"
         :trump :nt
         :target-tricks 3
         :human-controls '(:north :south)
         :hands (br-ac-hands '("S5" "S4" "CA" "C2")
                             '("S8" "S7" "CJ" "CT")
                             '("SK" "SQ" "SJ" "C3")
                             '("SA" "S9" "CK" "CQ"))
         :leader :south
         :bot-script '((0 :west . "SA") (0 :east . "S7")
                       (1 :west . "CK") (1 :east . "CT")
                       (2 :east . "S8") (2 :west . "S9")
                       (3 :west . "CQ") (3 :east . "CJ"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("SK" "SQ" "SJ")
                       :hint "Lead K♠ right now to knock out the opponents' boss A♠ while Dummy still holds A♣ as an entry!"
                       :hint-code "SK"
                       :good "West had to spend A♠! Now Dummy's A♣ brings you back to your promoted Q♠ and J♠."
                       :wrong-rules '(("C3" . "Wait! If you lead 3♣ now, you burn your A♣ entry too early. Lead K♠ first to drive out the A♠!"))
                       :wrong-default "Lead a high Spade (K♠) to knock out the opponents' Ace!")
                 (list :trick 0 :seat :north
                       :accept '("S4" "S5")
                       :hint "Follow suit with a low Spade from North."
                       :hint-code "S4"
                       :good "West wins A♠ and leads K♣...")
                 (list :trick 1 :seat :north
                       :accept '("CA")
                       :hint "Win West's K♣ with North's A♣!"
                       :hint-code "CA"
                       :good "Now lead a Spade from North to South's promoted honors!"
                       :wrong-default "Win with A♣ so you keep control!")
                 (list :trick 1 :seat :south
                       :accept '("C3")
                       :hint "Follow suit with 3♣."
                       :hint-code "C3"
                       :good "North leads a Spade...")
                 (list :trick 2 :seat :north
                       :accept '("S4" "S5")
                       :hint "Lead North's remaining Spade over to South."
                       :hint-code "S4"
                       :good "Play Q♠ or J♠ to win!")
                 (list :trick 2 :seat :south
                       :accept '("SQ" "SJ")
                       :hint "Win with your promoted Q♠ or J♠!"
                       :hint-code "SQ"
                       :good "One more trick to go!")
                 (list :trick 3 :seat :south
                       :accept '("SQ" "SJ")
                       :hint "Cash your final promoted Spade!"
                       :hint-code "SJ"
                       :good "Play North's last card...")
                 (list :trick 3 :seat :north
                       :accept '("C2")
                       :hint "Play North's last card."
                       :hint-code "C2"
                       :good "3 of 4 tricks won by promoting K-Q-J!")))

   (list :id "3.2" :chapter 3 :num 2
         :title "Long Suits Become Winners"
         :kind :play
         :goal "Win 4 of 5 tricks! Run Diamonds to drain all of the opponents' Diamonds so your 4♦ becomes a boss winner."
         :terms '("No-Trump (NT)" "Lead")
         :takeaway "When your partnership holds 8+ cards in a suit, playing that suit empties the opponents' hands so even your tiny cards win tricks!"
         :trump :nt
         :target-tricks 4
         :human-controls '(:north :south)
         :hands (br-ac-hands '("D7" "D5" "D3" "D2" "C2")
                             '("D9" "D8" "SJ" "ST" "S9")
                             '("DA" "DK" "D6" "D4" "SA")
                             '("DQ" "DJ" "DT" "SK" "SQ"))
         :leader :south
         :bot-script '((0 :west . "DT") (0 :east . "D8")
                       (1 :west . "DJ") (1 :east . "D9")
                       (2 :west . "DQ") (2 :east . "S9")
                       (3 :west . "SK") (3 :east . "ST")
                       (4 :west . "SQ") (4 :east . "SJ"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("DA" "DK")
                       :hint "Save A♠ as your entry back home! Cash A♦ first."
                       :hint-code "DA"
                       :good "A♦ wins Trick 1 — both opponents followed!"
                       :wrong-rules '(("SA" . "Keep A♠ in your hand as a bridge back after West wins Q♦! Start with A♦."))
                       :wrong-default "Start cashing your Diamonds (A♦) while keeping A♠ as an entry!")
                 (list :trick 0 :seat :north
                       :accept '("D2" "D3" "D5" "D7")
                       :hint "Follow with a low Diamond from North."
                       :hint-code "D2"
                       :good "Keep going with K♦!")
                 (list :trick 1 :seat :south
                       :accept '("DK" "DA")
                       :hint "Cash K♦ next!"
                       :hint-code "DK"
                       :good "East just played their last Diamond (9♦)!"
                       :wrong-default "Keep draining the opponents' Diamonds with K♦!")
                 (list :trick 1 :seat :north
                       :accept '("D2" "D3" "D5" "D7")
                       :hint "Follow suit from North."
                       :hint-code "D3"
                       :good "West still holds the Q♦ — force it out now!")
                 (list :trick 2 :seat :south
                       :accept '("D6" "D4")
                       :hint "Lead a small Diamond (6♦) to force out West's last Diamond (Q♦)."
                       :hint-code "D6"
                       :good "West won Q♦, and both opponents are now completely OUT of Diamonds!"
                       :wrong-default "Lead 6♦ now so West must spend Q♦ while you still hold A♠!")
                 (list :trick 2 :seat :north
                       :accept '("D2" "D3" "D5" "D7")
                       :hint "Follow with a Diamond from North."
                       :hint-code "D5"
                       :good "West leads K♠ — win with A♠!")
                 (list :trick 3 :seat :north
                       :accept '("C2")
                       :hint "North has no Spades, so discard 2♣."
                       :hint-code "C2"
                       :good "Now win with South's saved A♠!")
                 (list :trick 3 :seat :south
                       :accept '("SA")
                       :hint "Win Trick 4 with A♠!"
                       :hint-code "SA"
                       :good "Now cash your tiny 4♦ — nobody else has any Diamonds left!")
                 (list :trick 4 :seat :south
                       :accept '("D4" "D6")
                       :hint "Lead your little 4♦ to win Trick 5!"
                       :hint-code "D4"
                       :good "Playing North's last card...")
                 (list :trick 4 :seat :north
                       :accept '("D7" "D5" "D3" "D2")
                       :hint "Play North's last Diamond."
                       :hint-code "D7"
                       :good "4 of 5 tricks! Long suits turn small cards into champions.")))

   (list :id "3.3" :chapter 3 :num 3
         :title "The Finesse Trap"
         :kind :play
         :goal "Win ALL 3 tricks! Lead low toward Dummy's A♠-Q♠, and when West plays low, finesse Q♠!"
         :terms '("Finesse" "Dummy" "Honors")
         :takeaway "When you hold A-Q opposite low cards, lead low toward A-Q so you can trap the missing King when it sits in front of Dummy!"
         :trump :nt
         :target-tricks 3
         :human-controls '(:north :south)
         :hands (br-ac-hands '("SA" "SQ" "H3")
                             '("S8" "S6" "HT")
                             '("S4" "S2" "HA")
                             '("SK" "S7" "H9"))
         :leader :south
         :bot-script '((0 :west . "S7") (0 :east . "S6")
                       (1 :east . "S8") (1 :west . "SK")
                       (2 :east . "HT") (2 :west . "H9"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("S4" "S2")
                       :hint "Keep A♥ in hand and lead a low Spade (4♠) toward Dummy's A♠-Q♠!"
                       :hint-code "S4"
                       :good "West played low (7♠) — now here is the key moment in North!"
                       :wrong-rules '(("HA" . "Wait! Keep A♥ as your winner and lead 4♠ toward Dummy's A♠-Q♠ right now.")))
                 (list :trick 0 :seat :north
                       :accept '("SQ")
                       :hint "Finesse! Play Q♠ — if West holds K♠, Q♠ wins and you keep A♠ to drop K♠ next!"
                       :hint-code "SQ"
                       :good "Trap sprung! Your Q♠ won the trick while keeping A♠ over West's K♠!"
                       :wrong-rules '(("SA" . "Trap! If you play A♠ now, West's K♠ survives to beat your Q♠ on Trick 2. Play Q♠ instead (a finesse)!"))
                       :wrong-default "Play Q♠ to complete the finesse!")
                 (list :trick 1 :seat :north
                       :accept '("SA")
                       :hint "Cash A♠ and watch West's K♠ fall!"
                       :hint-code "SA"
                       :good "Follow with South's last Spade.")
                 (list :trick 1 :seat :south
                       :accept '("S2" "S4")
                       :hint "Play South's 2♠."
                       :hint-code "S2"
                       :good "K♠ dropped! Now lead 3♥ to A♥.")
                 (list :trick 2 :seat :north
                       :accept '("H3")
                       :hint "Lead 3♥ over to South's A♥!"
                       :hint-code "H3"
                       :good "Cash A♥...")
                 (list :trick 2 :seat :south
                       :accept '("HA")
                       :hint "Win the final trick with A♥!"
                       :hint-code "HA"
                       :good "All 3 tricks won — textbook finesse!")))

   (list :id "3.4" :chapter 3 :num 4
         :title "Draw Trumps First"
         :kind :play
         :goal "Spades (♠) are Trump and you need ALL 4 tricks. Pull the defenders' trumps before cashing your Hearts!"
         :terms '("Trump" "Ruff" "Declarer")
         :takeaway "When defenders still hold trumps, draw them out with your high trumps first so nobody can ruff your side-suit Aces and Kings!"
         :trump :spades
         :target-tricks 4
         :human-controls '(:north :south)
         :hands (br-ac-hands '("S5" "S4" "H6" "D2")
                             '("ST" "D7" "D6" "D5")
                             '("SA" "SK" "HA" "HK")
                             '("S9" "S8" "H7" "D4"))
         :leader :south
         :bot-script '((0 :west . "S8") (0 :east . "ST")
                       (1 :west . "S9") (1 :east . "D5")
                       (2 :west . "H7") (2 :east . "D6")
                       (3 :west . "D4") (3 :east . "D7"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("SA" "SK")
                       :hint "Draw the defenders' trumps first! Lead A♠ or K♠."
                       :hint-code "SA"
                       :good "Good! You pulled two enemy trumps (8♠ and 10♠), but West still has 9♠ — draw one more round!"
                       :wrong-default "Watch out! East has NO Hearts and holds 10♠. If you lead a Heart now, East will ruff it! Lead A♠ first.")
                 (list :trick 0 :seat :north
                       :accept '("S4" "S5")
                       :hint "Follow suit with a low Spade from North."
                       :hint-code "S4"
                       :good "Lead K♠ next to pull West's last trump!")
                 (list :trick 1 :seat :south
                       :accept '("SK" "SA")
                       :hint "Pull West's last trump with K♠!"
                       :hint-code "SK"
                       :good "All enemy trumps are gone! Now your Hearts are completely safe."
                       :wrong-default "West still holds 9♠! Draw it with K♠ before cashing Hearts.")
                 (list :trick 1 :seat :north
                       :accept '("S5" "S4")
                       :hint "Follow with North's last Spade."
                       :hint-code "S5"
                       :good "Now cash A♥ and K♥!")
                 (list :trick 2 :seat :south
                       :accept '("HA" "HK")
                       :hint "Cash A♥ (or K♥)!"
                       :hint-code "HA"
                       :good "Play North's 6♥...")
                 (list :trick 2 :seat :north
                       :accept '("H6")
                       :hint "Follow with 6♥."
                       :hint-code "H6"
                       :good "One more trick!")
                 (list :trick 3 :seat :south
                       :accept '("HK" "HA")
                       :hint "Cash your last Heart!"
                       :hint-code "HK"
                       :good "Play North's last card...")
                 (list :trick 3 :seat :north
                       :accept '("D2")
                       :hint "Play 2♦ from North."
                       :hint-code "D2"
                       :good "4 out of 4 tricks! Drawing trumps first protected every side winner.")))

   (list :id "3.5" :chapter 3 :num 5
         :title "Wait! Ruff in Dummy Before Drawing Trumps"
         :kind :play
         :goal "Hearts (♥) are Trump and you need ALL 4 tricks. Dummy has NO Spades — ruff your losing 3♠ in Dummy BEFORE drawing trumps!"
         :terms '("Ruff" "Dummy" "Void" "Trump")
         :takeaway "When you need Dummy's trumps to ruff one of your losers, take that ruff BEFORE pulling all the trumps!"
         :trump :hearts
         :target-tricks 4
         :human-controls '(:north :south)
         :hands (br-ac-hands '("H5" "C6" "C5" "C2")
                             '("HT" "SJ" "ST" "C9")
                             '("HA" "HK" "SA" "S3")
                             '("H9" "H8" "SK" "SQ"))
         :leader :south
         :bot-script '((0 :west . "SQ") (0 :east . "ST")
                       (1 :west . "SK") (1 :east . "SJ")
                       (2 :east . "C9") (2 :west . "H8")
                       (3 :west . "H9") (3 :east . "HT"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("SA")
                       :hint "Cash A♠ first (don't draw trumps yet — Dummy needs its 5♥ to ruff your 3♠!)."
                       :hint-code "SA"
                       :good "A♠ cashed cleanly! Now ruff your losing 3♠ in Dummy."
                       :wrong-rules '(("HA" . "Wait! If you draw trumps now, Dummy's lone 5♥ disappears and your 3♠ will lose to West's K♠! Cash A♠ first.")
                                      ("HK" . "Wait! If you draw trumps now, Dummy's lone 5♥ disappears and your 3♠ will lose to West's K♠! Cash A♠ first."))
                       :wrong-default "Cash A♠ first, then ruff 3♠ in Dummy before drawing trumps!")
                 (list :trick 0 :seat :north
                       :accept '("C2" "C5" "C6")
                       :hint "Dummy is void in Spades — discard a Club (keep 5♥ for your 3♠ ruff!)."
                       :hint-code "C2"
                       :good "Now lead your losing 3♠!"
                       :wrong-rules '(("H5" . "Save Dummy's 5♥ to ruff your losing 3♠ on Trick 2! Discard a Club now.")))
                 (list :trick 1 :seat :south
                       :accept '("S3")
                       :hint "Lead 3♠ so Dummy can ruff it with 5♥!"
                       :hint-code "S3"
                       :good "West played K♠ — now ruff it in Dummy!"
                       :wrong-default "Lead 3♠ now while Dummy still has 5♥!")
                 (list :trick 1 :seat :north
                       :accept '("H5")
                       :hint "Ruff West's K♠ with Dummy's 5♥!"
                       :hint-code "H5"
                       :good "Sweet ruff! Now lead a Club from Dummy so South can ruff and draw the last trumps.")
                 (list :trick 2 :seat :north
                       :accept '("C5" "C6" "C2")
                       :hint "Lead a Club from Dummy."
                       :hint-code "C5"
                       :good "South is out of Clubs — ruff with K♥ (or A♥)!")
                 (list :trick 2 :seat :south
                       :accept '("HK" "HA")
                       :hint "Ruff with K♥ or A♥ to beat West's 8♥!"
                       :hint-code "HK"
                       :good "Now draw the last enemy trump!")
                 (list :trick 3 :seat :south
                       :accept '("HA" "HK")
                       :hint "Cash your last Heart trump!"
                       :hint-code "HA"
                       :good "Play North's last Club...")
                 (list :trick 3 :seat :north
                       :accept '("C6" "C5" "C2")
                       :hint "Play North's last card."
                       :hint-code "C6"
                       :good "4 out of 4 tricks! Perfect timing — ruff in Dummy first, draw trumps after.")))

   ;; ===== CHAPTER 4: Measuring Strength & MiniBridge =====
   (list :id "4.1" :chapter 4 :num 1
         :title "Counting High-Card Points (4-3-2-1)"
         :kind :choice
         :goal "Add up Ace = 4, King = 3, Queen = 2, Jack = 1 (HCP) for each 13-card hand."
         :terms '("HCP" "Honors")
         :takeaway "Count High-Card Points with 4-3-2-1 (A=4, K=3, Q=2, J=1). There are 40 HCP in the deck; 10 is average, and 12–13+ opens the bidding."
         :steps (list
                 (list :prompt "Round 1 of 3: Count the High-Card Points (A=4, K=3, Q=2, J=1) in this South hand."
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SA" "SJ" "S7" "S3" "HK" "HQ" "H6" "DA" "D8" "D4" "CJ" "C9" "C2"))))
                       :badge "A=4 · K=3 · Q=2 · J=1"
                       :hint "Spades: A(4)+J(1)=5 · Hearts: K(3)+Q(2)=5 · Diamonds: A(4)=4 · Clubs: J(1)=1. Total = 5+5+4+1!"
                       :hint-code "15"
                       :options '((:code "12" :label "12 HCP" :correct? nil :feedback "Close! Recheck each suit: ♠ A+J (5) + ♥ K+Q (5) + ♦ A (4) + ♣ J (1) = 15 HCP.")
                                  (:code "15" :label "15 HCP" :correct? t :feedback "Exact! 5 (♠) + 5 (♥) + 4 (♦) + 1 (♣) = 15 HCP — right in the 1NT opening range!")
                                  (:code "18" :label "18 HCP" :correct? nil :feedback "Too high — remember 10s and lower cards count 0 HCP. 5 + 5 + 4 + 1 = 15 HCP.")))
                 (list :prompt "Round 2 of 3: How many High-Card Points does this hand hold?"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "ST" "S5" "HQ" "HJ" "H8" "H2" "DQ" "D7" "D3" "CA" "C6" "C4"))))
                       :badge "A=4 · K=3 · Q=2 · J=1"
                       :hint "Spades: K(3)=3 · Hearts: Q(2)+J(1)=3 · Diamonds: Q(2)=2 · Clubs: A(4)=4."
                       :hint-code "12"
                       :options '((:code "10" :label "10 HCP" :correct? nil :feedback "Add again: ♠ K(3) + ♥ QJ(3) + ♦ Q(2) + ♣ A(4) = 12 HCP.")
                                  (:code "12" :label "12 HCP" :correct? t :feedback "Right on! 3 + 3 + 2 + 4 = 12 HCP.")
                                  (:code "14" :label "14 HCP" :correct? nil :feedback "Not quite 14 — Queens are 2 and Jacks are 1: 3 + 3 + 2 + 4 = 12 HCP.")))
                 (list :prompt "Round 3 of 3: Count this powerhouse hand!"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SA" "SQ" "S9" "HK" "HJ" "H4" "DK" "DQ" "D5" "CA" "CJ" "C8" "C3"))))
                       :badge "A=4 · K=3 · Q=2 · J=1"
                       :hint "♠ A+Q (6) + ♥ K+J (4) + ♦ K+Q (5) + ♣ A+J (5)."
                       :hint-code "20"
                       :options '((:code "17" :label "17 HCP" :correct? nil :feedback "Look closer at all four suits: 6 + 4 + 5 + 5 = 20 HCP!")
                                  (:code "20" :label "20 HCP" :correct? t :feedback "Spot-on! 20 HCP — half of all the points in the entire deck!")
                                  (:code "22" :label "22 HCP" :correct? nil :feedback "Just 20 HCP here: 6 (♠) + 4 (♥) + 5 (♦) + 5 (♣) = 20.")))))

   (list :id "4.2" :chapter 4 :num 2
         :title "Finding an 8-Card Fit"
         :kind :choice
         :goal "Look at North and South together and spot the suit where you hold at least 8 cards combined."
         :terms '("Fit" "Trump" "Dummy")
         :takeaway "8+ cards combined in one suit (like 5+3 or 4+4) is a Golden Fit — it gives your partnership strong trump control!"
         :steps (list
                 (list :prompt "Round 1 of 2: Count North + South cards in each suit. Which suit gives you an 8-card fit?"
                       :hands (list (cons :north (br-sort-hand (br-ac-cards "SA" "SJ" "S9" "S6" "S2" "HK" "H7" "H4" "DQ" "D8" "D3" "C9" "C4")))
                                    (cons :south (br-sort-hand (br-ac-cards "SK" "S8" "S4" "HA" "H9" "H5" "DK" "DJ" "D6" "D2" "CA" "CK" "C7"))))
                       :badge "Target: 8+ cards combined"
                       :hint "Count Spades: North has 5 Spades and South has 3 Spades (5 + 3 = 8)!"
                       :hint-code "S"
                       :options '((:code "S" :label "♠ Spades (5 + 3 = 8)" :css "br-s-s" :correct? t :feedback "Yes! 5 Spades in North + 3 Spades in South = an 8-card Spade fit!")
                                  (:code "H" :label "♥ Hearts" :css "br-s-h" :correct? nil :feedback "Hearts are only 3 + 3 = 6 cards. Look for a suit with 8+ cards combined!")
                                  (:code "D" :label "♦ Diamonds" :css "br-s-d" :correct? nil :feedback "Diamonds are 3 + 4 = 7 cards — close, but 1 short of 8! Try Spades (5 + 3).")
                                  (:code "C" :label "♣ Clubs" :css "br-s-c" :correct? nil :feedback "Clubs are only 2 + 3 = 5 cards. Look at Spades (5 + 3 = 8)!")))
                 (list :prompt "Round 2 of 2: Where is your 8-card fit on this pair of hands?"
                       :hands (list (cons :north (br-sort-hand (br-ac-cards "SK" "S9" "S6" "S3" "HA" "HJ" "H8" "H4" "DQ" "D9" "D2" "C8" "C5")))
                                    (cons :south (br-sort-hand (br-ac-cards "SA" "S4" "HK" "HQ" "H7" "H2" "DK" "D5" "D3" "CA" "CJ" "C9" "C3"))))
                       :badge "Target: 8+ cards combined"
                       :hint "North has 4 Hearts and South has 4 Hearts — 4 + 4 = 8!"
                       :hint-code "H"
                       :options '((:code "S" :label "♠ Spades" :css "br-s-s" :correct? nil :feedback "Spades are 4 + 2 = 6 cards. Check Hearts (4 + 4 = 8)!")
                                  (:code "H" :label "♥ Hearts" :css "br-s-h" :correct? t :feedback "4 + 4 = 8 Hearts! Even without a 5-card suit, two 4-card hands make a great 8-card fit.")
                                  (:code "D" :label "♦ Diamonds" :css "br-s-d" :correct? nil :feedback "Diamonds are 3 + 3 = 6 cards. Check Hearts!")
                                  (:code "C" :label "♣ Clubs" :css "br-s-c" :correct? nil :feedback "Clubs are 2 + 4 = 6 cards. Check Hearts (4 + 4 = 8)!")))))

   (list :id "4.3" :chapter 4 :num 3
         :title "Voids, Singletons & Doubletons"
         :kind :parts
         :goal "Spot short suits, watch a void win with trumps and lose in No-Trump, then count what it is worth."
         :terms '("Void" "Singleton" "Doubleton" "Ruff" "No-Trump (NT)" "Fit")
         :takeaway "A void is a weapon when there are trumps and a hole when there are none — so with a void, look for a trump fit before No-Trump."
         :parts
         (list
          ;; Part 1: what a void is, with the singleton and doubleton beside it.
          (list :kind :choice
                :goal "Spot the short suits: a void has no cards at all, a singleton has one, a doubleton has two."
                :steps (list
                        (list :prompt "Round 1 of 2: South holds 13 cards, but one suit is missing completely. Which suit is South VOID in?"
                              :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "S9" "S6" "S3" "HQ" "H8" "H5" "H2" "DA" "DJ" "D7" "D4" "D2"))))
                              :badge "Void = 0 cards · Singleton = 1 · Doubleton = 2"
                              :hint "Count each suit: 4 Spades, 4 Hearts, 5 Diamonds — and how many Clubs?"
                              :hint-code "C"
                              :options '((:code "S" :label "♠ Spades" :css "br-s-s" :correct? nil :feedback "South holds 4 Spades (K-9-6-3). Look for the suit with no cards at all!")
                                         (:code "H" :label "♥ Hearts" :css "br-s-h" :correct? nil :feedback "South holds 4 Hearts (Q-8-5-2). Which suit has zero cards?")
                                         (:code "D" :label "♦ Diamonds" :css "br-s-d" :correct? nil :feedback "Diamonds are South's longest suit (5 cards). Which suit has none?")
                                         (:code "C" :label "♣ Clubs" :css "br-s-c" :correct? t :feedback "Yes! South has no Clubs at all: a Club void. 4 + 4 + 5 + 0 = 13 cards.")))
                        (list :prompt "Round 2 of 2: Now find the SINGLETON — the suit where South holds exactly one card."
                              :hands (list (cons :south (br-sort-hand (br-ac-cards "SA" "SQ" "S9" "S7" "S4" "HK" "HT" "H6" "H3" "H2" "D8" "D5" "CJ"))))
                              :badge "Void = 0 cards · Singleton = 1 · Doubleton = 2"
                              :hint "Count each suit: 5 Spades, 5 Hearts, 2 Diamonds, and just 1 Club."
                              :hint-code "C"
                              :options '((:code "S" :label "♠ Spades" :css "br-s-s" :correct? nil :feedback "Spades are 5 cards long. Find the suit with exactly one card!")
                                         (:code "H" :label "♥ Hearts" :css "br-s-h" :correct? nil :feedback "Hearts are 5 cards long. Find the suit with exactly one card!")
                                         (:code "D" :label "♦ Diamonds" :css "br-s-d" :correct? nil :feedback "South holds two Diamonds (8-5): that's a doubleton. The singleton is the suit with ONE card.")
                                         (:code "C" :label "♣ Clubs" :css "br-s-c" :correct? t :feedback "Right! The lone J♣ is a singleton, and 8♦-5♦ is a doubleton. Now see what a void does at the table.")))))
          ;; Part 2: with trumps the void is a weapon -- South ruffs club after club.
          (list :kind :play
                :goal "Hearts (♥) are trump and South has NO Clubs. Ruff every Club the opponents lead and win 3 of the 4 tricks!"
                :intro "Now play it. Hearts are trump, South has no Clubs, and West leads A♣."
                :trump :hearts
                :target-tricks 3
                :human-controls '(:north :south)
                :hands (br-ac-hands '("SA" "SK" "C2" "D4")
                                    '("DA" "C5" "C4" "C3")
                                    '("HA" "HK" "HQ" "D2")
                                    '("CA" "CK" "CQ" "CJ"))
                :initial-trick (list (cons :west (br-parse-card "CA")))
                :bot-script '((0 :east . "C3")
                              (1 :west . "CJ") (1 :east . "DA")
                              (2 :east . "C5") (2 :west . "CQ")
                              (3 :west . "CK") (3 :east . "C4"))
                :steps (list
                        (list :trick 0 :seat :north
                              :accept '("C2")
                              :hint "Dummy (North) holds one Club, so it must follow suit: play 2♣."
                              :hint-code "C2"
                              :good "East follows with 3♣. Now it's South's turn — and South has no Clubs at all!")
                        (list :trick 0 :seat :south
                              :accept '("HQ" "HK" "HA")
                              :hint "You have no Clubs and Hearts are trump: ruff West's A♣ with your smallest Heart (Q♥)."
                              :hint-code "HQ"
                              :good "Ruffed! With no Clubs to follow, even your smallest trump beats West's Ace."
                              :wrong-rules '(("D2" . "Throwing away 2♦ lets West's A♣ win. You have no Clubs and Hearts are trump — ruff with a Heart!"))
                              :wrong-default "You have no Clubs and Hearts are trump — ruff West's A♣ with a Heart!")
                        ;; Trick 2 on: losing 2♦ first and leading trumps first both take 3
                        ;; tricks, so either is accepted, and :led picks the step for each line.
                        (list :trick 1 :seat :south
                              :accept '("D2" "HQ" "HK" "HA")
                              :hint "The opponents have no Hearts, so your trumps will win later anyway. You must lose 2♦ sometime: lose it now, while you still hold trumps for their Clubs."
                              :hint-code "D2"
                              :good "West has none of that suit and throws a Club. North plays next.")
                        (list :trick 1 :seat :north :led :diamonds
                              :accept '("D4")
                              :hint "Follow suit with 4♦."
                              :hint-code "D4"
                              :good "East wins A♦ — and leads another Club...")
                        (list :trick 1 :seat :north :led :hearts
                              :accept '("SK" "SA" "D4")
                              :hint "Dummy has no Hearts: throw away a Spade."
                              :hint-code "SK"
                              :good "Your Heart wins: nobody else holds one, so leading trumps works too. 2♦ is the one trick you have to lose, whenever you play it.")
                        (list :trick 2 :seat :south :led :clubs
                              :accept '("HQ" "HK" "HA")
                              :hint "East led a Club again. You still have no Clubs — ruff it with a Heart!"
                              :hint-code "HK"
                              :good "Ruffed again! Every Club they lead, your void turns into a trick for you.")
                        (list :trick 2 :seat :south :led :none
                              :accept '("HQ" "HK" "HA" "D2")
                              :hint "You're on lead again and nobody else holds a Heart: lead your last one. (Giving up 2♦ now works as well.)"
                              :hint-code "HA"
                              :good "North plays next.")
                        (list :trick 2 :seat :north :led :clubs
                              :accept '("SA" "SK")
                              :hint "Dummy has no Clubs left either: throw away a Spade."
                              :hint-code "SK"
                              :good "South's ruff wins the trick. Lead your last trump to finish.")
                        (list :trick 2 :seat :north :led :hearts
                              :accept '("SK" "SA" "D4")
                              :hint "Dummy has no Hearts: throw away a Spade."
                              :hint-code "SK"
                              :good "Your Heart wins again. Lead your last card: 2♦ goes to East's A♦.")
                        (list :trick 2 :seat :north :led :diamonds
                              :accept '("D4" "SK" "SA")
                              :hint "Follow suit with 4♦ if Dummy still has it; if not, throw away a Spade."
                              :hint-code "D4"
                              :good "East wins A♦, and has only Clubs left to lead.")
                        (list :trick 3 :seat :south :led :none
                              :accept '("HQ" "HK" "HA" "D2")
                              :hint "Lead your last card."
                              :hint-code "HA"
                              :good "Play Dummy's last card.")
                        (list :trick 3 :seat :south :led :clubs
                              :accept '("HQ" "HK" "HA")
                              :hint "East leads a Club: ruff it with your last Heart."
                              :hint-code "HA"
                              :good "Ruffed! Play Dummy's last card.")
                        (list :trick 3 :seat :north
                              :accept '("SA" "SK" "D4")
                              :hint "Play Dummy's last card."
                              :hint-code "SA"
                              :good "3 of 4 tricks! With Hearts as trump, your Club void beat West's long Clubs: you ruffed their Clubs, and your trumps took the rest.")))
          ;; Part 3: without trumps the same void is a hole -- West runs the clubs.
          (list :kind :play
                :goal "The same cards, but the contract is No-Trump. West leads A♣ again — watch what happens with no trumps to ruff with."
                :intro "Same cards, same opening lead — but this time the contract is No-Trump."
                :trump :nt
                :target-tricks 0
                :human-controls '(:north :south)
                :hands (br-ac-hands '("SA" "SK" "C2" "D4")
                                    '("DA" "C5" "C4" "C3")
                                    '("HA" "HK" "HQ" "D2")
                                    '("CA" "CK" "CQ" "CJ"))
                :initial-trick (list (cons :west (br-parse-card "CA")))
                :bot-script '((0 :east . "C3")
                              (1 :west . "CK") (1 :east . "C4")
                              (2 :west . "CQ") (2 :east . "C5")
                              (3 :west . "CJ") (3 :east . "DA"))
                :steps (list
                        (list :trick 0 :seat :north
                              :accept '("C2")
                              :hint "North must follow suit with 2♣."
                              :hint-code "C2"
                              :good "East follows with 3♣. South has no Clubs — and this time there are no trumps either.")
                        (list :trick 0 :seat :south
                              :accept '("D2" "HQ" "HK" "HA")
                              :hint "In No-Trump nothing can beat A♣ once you're out of Clubs. Throw away your 2♦."
                              :hint-code "D2"
                              :good "West's A♣ wins — and West leads another Club.")
                        (list :trick 1 :seat :north
                              :accept '("D4" "SK" "SA")
                              :hint "Dummy has no Clubs left: throw away 4♦."
                              :hint-code "D4"
                              :good "East follows with a Club. Your turn in South.")
                        (list :trick 1 :seat :south
                              :accept '("D2" "HQ" "HK" "HA")
                              :hint "Still no way to beat a Club: throw away a Heart."
                              :hint-code "HQ"
                              :good "Trick 2 to West. Your Hearts are winners, but you never get the lead to play them.")
                        (list :trick 2 :seat :north
                              :accept '("D4" "SK" "SA")
                              :hint "Throw away a Spade."
                              :hint-code "SK"
                              :good "East follows again. Your turn in South.")
                        (list :trick 2 :seat :south
                              :accept '("D2" "HQ" "HK" "HA")
                              :hint "Throw away another Heart."
                              :hint-code "HK"
                              :good "Trick 3 to West. One more Club is coming...")
                        (list :trick 3 :seat :north
                              :accept '("D4" "SK" "SA")
                              :hint "Play Dummy's last card."
                              :hint-code "SA"
                              :good "Play South's last card.")
                        (list :trick 3 :seat :south
                              :accept '("D2" "HQ" "HK" "HA")
                              :hint "Play South's last card."
                              :hint-code "HA"
                              :good "West ran all four Clubs: 0 tricks for you, though you held A♥ K♥ Q♥ and A♠ K♠. In No-Trump, nothing stops a long suit through your void.")))
          ;; Part 4: what a void is worth.
          (list :kind :choice
                :goal "Count what short suits are worth. Once you find a trump fit, the hand that will be Dummy adds 5 for a void, 3 for a singleton and 1 for a doubleton (3, 2 and 1 with only three trumps). In No-Trump, short suits add nothing."
                :intro "A side note: older books (Goren's among them) add 3 for a void, 2 for a singleton and 1 for a doubleton when you open. Biritch opens on HCP plus 1 point for each card past four in a long suit, and counts short suits only once a fit is found."
                :steps (list
                        (list :prompt "Round 1 of 3: Partner opened 1♥ and you hold four Hearts and a Club void. How many points is your hand worth?"
                              :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "S9" "S6" "S3" "HQ" "H8" "H5" "H2" "DA" "DJ" "D7" "D4" "D2"))))
                              :auction (list :north '((:north . (:bid 1 :hearts)) (:east . :pass)))
                              :badge "Fit found, 4+ trumps: void 5 · singleton 3 · doubleton 1"
                              :hint "10 HCP, plus 5 for the Club void: you have four Hearts to ruff Clubs with."
                              :hint-code "15"
                              :options '((:code "10" :label "10 points" :correct? nil :feedback "10 is your HCP alone. Partner's Hearts and your four make a fit, so the Club void counts too: 10 + 5 = 15.")
                                         (:code "13" :label "13 points" :correct? nil :feedback "+3 for a void is the older count for opening. Once a fit is found, Dummy with four trumps counts a void as 5: 10 + 5 = 15.")
                                         (:code "15" :label "15 points" :correct? t :feedback "Right! 10 HCP + 5 for the void = 15. Opposite Partner's opening, that's enough to aim for game.")))
                        (list :prompt "Round 2 of 3: Partner opened 1♥ again, but this time you hold only three Hearts with your Club void. How many points now?"
                              :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "S9" "S6" "S3" "HQ" "H8" "H5" "DA" "DJ" "D7" "D4" "D3" "D2"))))
                              :auction (list :north '((:north . (:bid 1 :hearts)) (:east . :pass)))
                              :badge "Fit found, 3 trumps: void 3 · singleton 2 · doubleton 1"
                              :hint "Still 10 HCP, but with only three trumps a void adds 3."
                              :hint-code "13"
                              :options '((:code "10" :label "10 points" :correct? nil :feedback "You still have a Heart fit (5 + 3 = 8), so the void counts: with three trumps it adds 3, making 13.")
                                         (:code "13" :label "13 points" :correct? t :feedback "Right! With three trumps a void adds 3: 10 + 3 = 13. Fewer trumps means fewer ruffs.")
                                         (:code "15" :label "15 points" :correct? nil :feedback "5 for a void needs four or more trumps. With three, it adds 3: 10 + 3 = 13.")))
                        (list :prompt "Round 3 of 3: Partner opened 1NT, and no trump fit has been found. What does your Club void add to your 10 HCP?"
                              :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "S9" "S6" "S3" "HQ" "H8" "H5" "H2" "DA" "DJ" "D7" "D4" "D2"))))
                              :auction (list :north '((:north . (:bid 1 :nt)) (:east . :pass)))
                              :badge "No-Trump: short suits add nothing"
                              :hint "In No-Trump there is nothing to ruff with, so a void can't win a trick."
                              :hint-code "0"
                              :options '((:code "0" :label "Nothing (+0)" :correct? t :feedback "Right! In No-Trump a void can't ruff, so it adds nothing — and it's a hole the opponents can run a suit through. Look for a trump fit first.")
                                         (:code "3" :label "+3" :correct? nil :feedback "No trump suit, no ruffs: in No-Trump a void adds nothing. Short suits only count once you find a trump fit.")
                                         (:code "5" :label "+5" :correct? nil :feedback "5 is for a void opposite a trump fit with four or more trumps. In No-Trump a void adds nothing.")))))))

   (list :id "4.4" :chapter 4 :num 4
         :title "Your First MiniBridge Hand"
         :kind :hybrid
         :goal "Pick the right contract straight from your combined HCP & fit (no bidding needed!), then win the closing 4 tricks."
         :terms '("Contract" "Fit" "Game" "HCP")
         :takeaway "MiniBridge lets you skip bidding completely: add your partnership HCP (25+ = Game!) and pick your 8-card fit (or No-Trump)."
         :trump :hearts
         :target-tricks 4
         :human-controls '(:north :south)
         :hands (br-ac-hands '("H6" "H5" "SA" "DA")
                             '("H9" "S9" "D9" "C9")
                             '("HA" "HK" "S4" "D3")
                             '("H8" "H7" "SK" "DK"))
         :leader :south
         :bot-script '((0 :west . "H7") (0 :east . "H9")
                       (1 :west . "H8") (1 :east . "S9")
                       (2 :west . "SK") (2 :east . "D9")
                       (3 :west . "DK") (3 :east . "C9"))
         :choice-steps (list
                        (list :prompt "MiniBridge Setup: North has 12 HCP (3 Hearts) and South has 14 HCP (5 Hearts). Combined = 26 HCP & 8 Hearts! Pick your contract:"
                              :badge "N: 12 HCP · S: 14 HCP · Combined: 26 HCP · ♥ Fit: 5+3 = 8"
                              :hint "You have 25+ combined HCP (Game range!) and an 8-card Heart fit — pick 4♥ Game!"
                              :hint-code "4H"
                              :options '((:code "2H" :label "2♥ Part-Score (8 tricks)" :css "br-s-h" :correct? nil :feedback "Too shy! With 26 combined HCP (25+ target) and an 8-card major fit, go for the big 4♥ Game bonus!")
                                         (:code "4H" :label "4♥ Game (10 tricks)" :css "br-s-h" :correct? t :feedback "Great contract choice! 26 HCP + 8-card Heart fit = 4♥ Game! Now play the final 4 tricks.")
                                         (:code "6H" :label "6♥ Small Slam (12 tricks)" :css "br-s-h" :correct? nil :feedback "Slams usually need ~33+ combined HCP. At 26 HCP, 4♥ Game is the sweet spot!"))))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("HA" "HK")
                       :hint "Draw enemy trumps first with A♥ or K♥!"
                       :hint-code "HA"
                       :good "Nice — keep drawing trumps with K♥!"
                       :wrong-default "Draw the defenders' trumps with A♥/K♥ first so they can't ruff your Aces!")
                 (list :trick 0 :seat :north
                       :accept '("H5" "H6")
                       :hint "Follow with 5♥ from Dummy."
                       :hint-code "H5"
                       :good "Now pull West's last trump with K♥!")
                 (list :trick 1 :seat :south
                       :accept '("HK" "HA")
                       :hint "Cash K♥ to draw West's remaining 8♥!"
                       :hint-code "HK"
                       :good "All enemy trumps drawn!"
                       :wrong-default "West still holds 8♥ — draw it with K♥!")
                 (list :trick 1 :seat :north
                       :accept '("H6" "H5")
                       :hint "Follow with North's last Heart."
                       :hint-code "H6"
                       :good "Now cash your two side Aces!")
                 (list :trick 2 :seat :south
                       :accept '("S4" "D3")
                       :hint "Lead 4♠ over to Dummy's A♠!"
                       :hint-code "S4"
                       :good "Win in Dummy with A♠...")
                 (list :trick 2 :seat :north
                       :accept '("SA")
                       :hint "Win with A♠!"
                       :hint-code "SA"
                       :good "Now cash Dummy's A♦!")
                 (list :trick 3 :seat :north
                       :accept '("DA")
                       :hint "Cash A♦ for the final trick!"
                       :hint-code "DA"
                       :good "Play South's last card...")
                 (list :trick 3 :seat :south
                       :accept '("D3" "S4")
                       :hint "Play South's last card."
                       :hint-code "D3"
                       :good "Contract made! That's MiniBridge in action.")))

   ;; ===== CHAPTER 5: Bidding Demystified =====
   (list :id "5.1" :chapter 5 :num 1
         :title "The \"+6 Book\" Decoder"
         :kind :choice
         :goal "Decode what bridge bid numbers mean: every bid simply equals 6 ('the book') plus the bid level."
         :terms '("Book" "Bid" "Contract")
         :takeaway "Never guess what a bid number means: Tricks Needed = 6 + Bid Level (1♠ = 7, 3NT = 9, 4♥ = 10, 6NT = 12)."
         :steps (list
                 (list :prompt "Round 1 of 3: You reach a contract of 1♠. How many of the 13 tricks must you win?"
                       :badge "Contract: 1♠ (Level 1 + Book 6 = ?)"
                       :hint "Add 6 to the bid level: 1 + 6 = 7 tricks!"
                       :hint-code "7"
                       :options '((:code "6" :label "6 tricks" :correct? nil :feedback "6 is just the 'book' — you also have to win the 1 extra trick you bid (6 + 1 = 7)!")
                                  (:code "7" :label "7 tricks" :correct? t :feedback "Exactly right! 1 + 6 = 7 tricks (just over half of the 13 tricks).")
                                  (:code "8" :label "8 tricks" :correct? nil :feedback "8 tricks is a 2-level bid (2 + 6 = 8). For 1♠ it's 1 + 6 = 7!")))
                 (list :prompt "Round 2 of 3: You bid 3NT. How many tricks must your side win?"
                       :badge "Contract: 3NT (Level 3 + Book 6 = ?)"
                       :hint "3 + 6 = 9 tricks (with no trump suit)!"
                       :hint-code "9"
                       :options '((:code "8" :label "8 tricks" :correct? nil :feedback "3 + 6 is 9 tricks, not 8!")
                                  (:code "9" :label "9 tricks" :correct? t :feedback "Bingo! 3NT means 3 + 6 = 9 tricks with no trump suit.")
                                  (:code "10" :label "10 tricks" :correct? nil :feedback "10 tricks is a 4-level contract (4 + 6 = 10). 3NT needs 3 + 6 = 9!")))
                 (list :prompt "Round 3 of 3: You bid 4♥. How many tricks do you need?"
                       :badge "Contract: 4♥ (Level 4 + Book 6 = ?)"
                       :hint "4 + 6 = 10 tricks with Hearts as trump!"
                       :hint-code "10"
                       :options '((:code "9" :label "9 tricks" :correct? nil :feedback "9 tricks is 3NT (3 + 6). 4♥ requires 4 + 6 = 10 tricks!")
                                  (:code "10" :label "10 tricks" :correct? t :feedback "Yes! 4 + 6 = 10 tricks with Hearts as trump — the classic Major Game!")
                                  (:code "11" :label "11 tricks" :correct? nil :feedback "11 tricks is a 5-level contract (5♣/5♦). 4♥ is 4 + 6 = 10!")))))

   (list :id "5.2" :chapter 5 :num 2
         :title "The Suit Ladder (♣ < ♦ < ♥ < ♠ < NT)"
         :kind :choice
         :goal "Learn which bids outrank which during the auction: Clubs lowest, then Diamonds, Hearts, Spades, and No-Trump highest."
         :terms '("Auction" "Bid")
         :takeaway "At the same number level, suits climb ♣ < ♦ < ♥ < ♠ < NT. To bid a lower-ranking suit, you must step up to the next number level!"
         :steps (list
                 (list :prompt "Round 1 of 2: East just bid 1♥. Which bid outranks 1♥ at the cheapest (1-level)?"
                       :badge "Suit Ladder: ♣ < ♦ < ♥ < ♠ < NT · Current bid: 1♥"
                       :hint "On the 1-level, Spades (♠) and No-Trump (NT) sit above Hearts (♥)."
                       :hint-code "1S"
                       :options '((:code "1D" :label "1♦" :css "br-s-d" :correct? nil :feedback "Diamonds (♦) sit BELOW Hearts (♥) on the ladder, so 1♦ is not legal over 1♥!")
                                  (:code "1S" :label "1♠" :css "br-s-s" :correct? t :feedback "Right! Spades outrank Hearts on the ladder, so 1♠ is legal at the 1-level!")
                                  (:code "2C" :label "2♣" :css "br-s-c" :correct? nil :feedback "2♣ is legal, but it jumps to the 2-level — 1♠ outranks 1♥ more cheaply at the 1-level!")))
                 (list :prompt "Round 2 of 2: East bid 1♥ and you really want to bid Clubs (♣). What is the lowest legal Club bid?"
                       :badge "Suit Ladder: ♣ < ♦ < ♥ < ♠ < NT · Current bid: 1♥"
                       :hint "Because Clubs sit below Hearts, 1♣ is too low — you must climb to 2♣!"
                       :hint-code "2C"
                       :options '((:code "1C" :label "1♣" :css "br-s-c" :correct? nil :feedback "1♣ is lower than 1♥ on the suit ladder (♣ < ♥), so you aren't allowed to bid 1♣!")
                                  (:code "2C" :label "2♣" :css "br-s-c" :correct? t :feedback "Spot-on! Since ♣ is below ♥, bidding Clubs requires stepping up to 2♣.")
                                  (:code "2NT" :label "2NT" :css "br-s-nt" :correct? nil :feedback "2NT is higher, not a Club bid! The lowest legal Club bid over 1♥ is 2♣.")))))

   (list :id "5.3" :chapter 5 :num 3
         :title "Your First Opening Bid"
         :kind :choice
         :goal "Pick the right opening bid using three simple rules: 15–17 balanced = 1NT, 12–13+ with a 5-card major = 1♥/1♠, under 12 = Pass."
         :terms '("Bid" "HCP" "Balanced Hand" "Pass")
         :takeaway "Open 1NT with 15–17 balanced, open 1♥ or 1♠ with 12–13+ points and a 5+ card major, and Pass with fewer than 12 HCP!"
         :steps (list
                 (list :prompt "Round 1 of 3: You are Dealer with 16 HCP and a balanced 4-3-3-3 shape. What do you open?"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SA" "SQ" "S7" "S3" "HK" "H9" "H4" "DA" "DJ" "D6" "CQ" "C8" "C2"))))
                       :badge "16 HCP · Balanced (4-3-3-3)"
                       :hint "15–17 HCP + balanced hand = open 1NT right away!"
                       :hint-code "1N"
                       :options '((:code "P" :label "Pass" :correct? nil :feedback "With 16 HCP you are way too strong to Pass! You only need 12–13+ to open.")
                                  (:code "1S" :label "1♠" :css "br-s-s" :correct? nil :feedback "You only have 4 Spades (you need 5+ to open 1♠), and you fit 1NT perfectly!")
                                  (:code "1N" :label "1NT" :css "br-s-nt" :correct? t :feedback "Perfect! 15–17 HCP balanced opens 1NT — telling Partner your exact strength in one bid.")
                                  (:code "2N" :label "2NT" :css "br-s-nt" :correct? nil :feedback "2NT shows 20–21 HCP balanced. With 16 HCP, open 1NT!")))
                 (list :prompt "Round 2 of 3: You hold 14 HCP and 5 Spades. What is your opening bid?"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SA" "SK" "ST" "S6" "S2" "HA" "H7" "H3" "DK" "D5" "D4" "C9" "C2"))))
                       :badge "14 HCP · 5 Spades"
                       :hint "With 12–13+ points and a 5-card major (♥ or ♠), open 1 of that major!"
                       :hint-code "1S"
                       :options '((:code "P" :label "Pass" :correct? nil :feedback "14 HCP is plenty to open the bidding! Look at your 5-card Spade suit.")
                                  (:code "1D" :label "1♦" :css "br-s-d" :correct? nil :feedback "Always show a 5-card major (♠ or ♥) before opening a 3-card minor!")
                                  (:code "1S" :label "1♠" :css "br-s-s" :correct? t :feedback "Yes! 14 HCP and 5 Spades = open 1♠.")
                                  (:code "1N" :label "1NT" :css "br-s-nt" :correct? nil :feedback "1NT requires 15–17 HCP balanced. Here you have 14 HCP and a 5-card Spade suit — open 1♠!")))
                 (list :prompt "Round 3 of 3: You hold 10 HCP with no long suit. What should you do?"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "S9" "S4" "HQ" "HJ" "H6" "DQ" "D8" "D3" "CJ" "C7" "C5" "C2"))))
                       :badge "10 HCP · 3-3-3-4"
                       :hint "Below 12 points (with no long 6+ card suit), the smart opening call is Pass."
                       :hint-code "P"
                       :options '((:code "P" :label "Pass" :correct? t :feedback "Wise Pass! Save your energy — Partner may still open or you may defend.")
                                  (:code "1C" :label "1♣" :css "br-s-c" :correct? nil :feedback "10 HCP is below opening strength (12–13+ pts). Pass for now!")
                                  (:code "1N" :label "1NT" :css "br-s-nt" :correct? nil :feedback "1NT requires 15–17 HCP! With 10 HCP, Pass.")))))

   (list :id "5.4" :chapter 5 :num 4
         :title "Answering Your Partner"
         :kind :choice
         :goal "Partner opened 1♥! Learn when to Pass (0–5 HCP) and when to raise Partner's major with 6–9 HCP and a fit."
         :terms '("Fit" "Bid" "Pass")
         :takeaway "With 0–5 HCP, Pass Partner's 1-level bid. With 6–9 points and 3+ card support for Partner's major, raise to the 2-level!"
         :steps (list
                 (list :prompt "Round 1 of 2: Partner opened 1♥ (showing 5+ Hearts and 13+ pts). You hold 8 HCP and 3 Hearts!"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "S8" "S4" "HQ" "H9" "H4" "DJ" "D7" "D3" "CK" "C8" "C5" "C2"))))
                       :auction (list :north '((:north . (:bid 1 :hearts)) (:east . :pass)))
                       :badge "Partner: 1♥ (5+ ♥) · You: 8 HCP + 3 ♥ = 8-card fit!"
                       :hint "You have 6–9 HCP and 3 Hearts to complete an 8-card fit — raise Partner to 2♥!"
                       :hint-code "2H"
                       :options '((:code "P" :label "Pass" :correct? nil :feedback "Don't Pass with 8 HCP and 3 Hearts! Partner could have 19+ points for Game — bid at least once with 6+ HCP.")
                                  (:code "2H" :label "2♥ (Raise)" :css "br-s-h" :correct? t :feedback "Great raise! 2♥ promises 6–9 points and 3+ card Heart support (locking in your 8-card fit).")
                                  (:code "4H" :label "4♥ (Game)" :css "br-s-h" :correct? nil :feedback "Whoa! Partner might have only 13 HCP (13 + 8 = 21, short of 25). Jump to 4♥ only with 13+ support points!")))
                 (list :prompt "Round 2 of 2: Partner opened 1♥ again, and this time you hold only 4 HCP. What do you do?"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "S9" "S6" "S3" "HJ" "H7" "H2" "DQ" "D8" "D4" "CT" "C7" "C5" "C3"))))
                       :auction (list :north '((:north . (:bid 1 :hearts)) (:east . :pass)))
                       :badge "Partner: 1♥ · You: 4 HCP"
                       :hint "You need 6+ HCP to respond to a 1-level opening. With 4 HCP, Pass!"
                       :hint-code "P"
                       :options '((:code "P" :label "Pass" :correct? t :feedback "Correct! With under 6 HCP, your partnership almost certainly doesn't have enough for Game, so keep it low and Pass.")
                                  (:code "2H" :label "2♥" :css "br-s-h" :correct? nil :feedback "2♥ promises 6–9 points. With just 4 HCP, Pass so you don't push Partner too high!")
                                  (:code "1N" :label "1NT" :css "br-s-nt" :correct? nil :feedback "1NT response promises 6–9 HCP. With 4 HCP, Pass.")))))

   (list :id "5.5" :chapter 5 :num 5
         :title "Reaching Game (The 25-Point Target)"
         :kind :choice
         :goal "Spot when your partnership hits 25+ combined points and push to Game (3NT, 4♥/4♠, or 5♣/5♦) for the big bonus!"
         :terms '("Game" "Part-Score" "HCP")
         :takeaway "25+ combined HCP is the magic Game target: aim for 3NT (9 tricks), 4♥/4♠ (10 tricks), or 5♣/5♦ (11 tricks)!"
         :steps (list
                 (list :prompt "Partner opened 1NT (15–17 HCP, balanced). You hold 11 HCP balanced with no 4-card major!"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "S8" "S4" "HA" "H9" "H5" "DQ" "DJ" "D6" "CJ" "C8" "C4" "C2"))))
                       :auction (list :north '((:north . (:bid 1 :nt)) (:east . :pass)))
                       :badge "Partner: 15–17 HCP · You: 11 HCP · Combined: 26–28 HCP!"
                       :hint "15 + 11 = 26 (guaranteed 25+ combined HCP!). Bid 3NT straight to Game!"
                       :hint-code "3N"
                       :options '((:code "P" :label "Pass (1NT)" :correct? nil :feedback "You have 26–28 combined HCP! Stopping in 1NT throws away a +300/+500 Game bonus.")
                                  (:code "2N" :label "2NT (Invite)" :css "br-s-nt" :correct? nil :feedback "2NT invites Game (for 8–9 HCP). With 11 HCP, you ALREADY know you have 26+ — bid 3NT directly!")
                                  (:code "3N" :label "3NT (Game!)" :css "br-s-nt" :correct? t :feedback "Bullseye! 26–28 combined HCP puts you squarely in 3NT Game (9 tricks + big Game bonus).")
                                  (:code "6N" :label "6NT (Slam)" :css "br-s-nt" :correct? nil :feedback "Small Slam (6NT) needs ~33+ combined HCP. At 26–28, 3NT is the right target!")))))

   ;; ===== CHAPTER 6: Defense & Classic Conventions =====
   (list :id "6.1" :chapter 6 :num 1
         :title "Opening Leads"
         :kind :play
         :goal "You are defending 3NT! Choose the textbook Opening Lead from South's hand."
         :terms '("Opening Lead" "Defender" "Honors" "Promotion")
         :takeaway "Against No-Trump, lead the top of a touching honor sequence (like K from K-Q-J) to drive out Declarer's Ace without wasting tricks!"
         :trump :nt
         :target-tricks 0
         :finish-after-tricks 1
         :human-controls '(:south)
         :hands (br-ac-hands '("S7" "S2" "H5" "H3")
                             '("SA" "S4" "HQ" "HJ")
                             '("SK" "SQ" "SJ" "H4")
                             '("S8" "S3" "HA" "HK"))
         :leader :south
         :bot-script '((0 :west . "S3") (0 :north . "S2") (0 :east . "SA"))
         :steps (list
                 (list :trick 0 :seat :south
                       :accept '("SK")
                       :hint "You hold K♠-Q♠-J♠ — a rock-solid 3-card honor sequence! Lead the top card (K♠) to force out East's A♠."
                       :hint-code "SK"
                       :good "Textbook opening lead! Leading K♠ forces East's A♠ and promotes both Q♠ and J♠ into instant winners!"
                       :wrong-rules '(("H4" . "Don't guess with a lone 4♥ when you hold K♠-Q♠-J♠! Lead K♠ to set up Spades immediately.")
                                      ("SJ" . "Lead the TOP of a touching sequence (K♠ from K-Q-J), not the bottom — K♠ forces the Ace cleanly!")
                                      ("SQ" . "Lead the TOP of a touching sequence (K♠ from K-Q-J) so Partner knows you hold Q♠ and J♠ below it."))
                       :wrong-default "Lead K♠ — top of your K-Q-J sequence!")))

   (list :id "6.2" :chapter 6 :num 2
         :title "Second Hand Low, Third Hand High"
         :kind :choice
         :goal "Master the two golden defender habits: play HIGH in 3rd seat to force out Aces, and play LOW in 2nd seat to protect your honors!"
         :terms '("Defender" "Trick" "Honors")
         :takeaway "Remember the defender rhyme: 'Third hand high' (force Declarer's winners!) and 'Second hand low' (don't sacrifice your high honors early!)."
         :steps (list
                 (list :prompt "Round 1 (Third Hand High): Partner (North) led 4♥ and Dummy (East) played 6♥. You are 3rd to play with K♥ and 2♥!"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "HK" "H2" "SQ" "S3" "D7" "D4" "C8" "C5" "C3" "D9" "S6" "H7" "C2"))))
                       :badge "Led: 4♥ (Partner) -> 6♥ (Dummy) -> You (3rd seat!)"
                       :hint "Third hand high! Play K♥ so Declarer (West) can't win cheaply with 9♥ or 10♥."
                       :hint-code "KH"
                       :options '((:code "KH" :label "Play K♥ (Third Hand High)" :css "br-s-h" :correct? t :feedback "Yes! Playing K♥ forces Declarer's A♥ (or wins the trick for your side) instead of letting a 9♥ win!")
                                  (:code "2H" :label "Play 2♥ (Low)" :css "br-s-h" :correct? nil :feedback "Too passive! In 3rd seat, playing 2♥ lets Declarer win the trick cheaply with a 9♥ or 10♥ while holding A♥!")))
                 (list :prompt "Round 2 (Second Hand Low): Declarer (East) leads 5♠ toward Dummy's A♠-J♠. You are 2nd to play holding Q♠ and 3♠!"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SQ" "S3" "HK" "H2" "D7" "D4" "C8" "C5" "C3" "D9" "S6" "H7" "C2"))))
                       :badge "Led: 5♠ (Declarer) -> You (2nd seat!) -> Dummy has A♠-J♠"
                       :hint "Second hand low! If you jump up with Q♠, Dummy's A♠ crushes it and J♠ becomes good too. Play 3♠ smoothly!"
                       :hint-code "3S"
                       :options '((:code "QS" :label "Play Q♠ (Jump up)" :css "br-s-s" :correct? nil :feedback "Careful! Jumping up with Q♠ walks straight into Dummy's A♠, making both A♠ and J♠ winners. Play Second Hand Low!")
                                  (:code "3S" :label "Play 3♠ (Second Hand Low)" :css "br-s-s" :correct? t :feedback "Smooth defense! Playing 3♠ forces Dummy to guess or spend A♠, keeping your Q♠ alive.")))))

   (list :id "6.3" :chapter 6 :num 3
         :title "Stayman (2♣) & Jacoby Transfers Over 1NT"
         :kind :choice
         :goal "Walk through the two most popular secret-code responses to Partner's 1NT opening."
         :terms '("Stayman" "Jacoby Transfer" "Fit" "Game")
         :takeaway "Over 1NT: bid 2♣ (Stayman) with 8+ HCP and a 4-card major; bid 2♦ (→ 2♥) or 2♥ (→ 2♠) with a 5+ card major (Jacoby Transfer)!"
         :steps (list
                 (list :prompt "Step 1 of 3: Partner opened 1NT (15–17 HCP, balanced). You hold 10 HCP with 4 Spades and 4 Hearts! What do you bid?"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "SQ" "S8" "S3" "HA" "HJ" "H7" "H2" "D9" "D4" "C8" "C5" "C2"))))
                       :auction (list :north '((:north . (:bid 1 :nt)) (:east . :pass)))
                       :badge "10 HCP · 4 ♠ and 4 ♥"
                       :hint "Bid 2♣ (Stayman)! It doesn't show Clubs — it asks Partner: 'Do you have a 4-card major?'"
                       :hint-code "2C"
                       :options '((:code "2C" :label "2♣ (Stayman)" :css "br-s-c" :correct? t :feedback "Bingo! Stayman 2♣ asks Partner if they hold a 4-card Heart or Spade suit.")
                                  (:code "2D" :label "2♦ (Transfer)" :css "br-s-d" :correct? nil :feedback "Jacoby Transfer 2♦ promises 5+ Hearts, not 4! With 4-4 in the majors, use 2♣ Stayman.")
                                  (:code "3N" :label "3NT (Skip major check)" :css "br-s-nt" :correct? nil :feedback "You have enough for Game, but you might have an 8-card Spade or Heart fit! Check with 2♣ Stayman first.")))
                 (list :prompt "Step 2 of 3: Partner answered 2♠ ('Yes, I have 4 Spades!'). You have 10 HCP and 4 Spades — finish the auction!"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "SK" "SQ" "S8" "S3" "HA" "HJ" "H7" "H2" "D9" "D4" "C8" "C5" "C2"))))
                       :auction (list :north '((:north . (:bid 1 :nt)) (:east . :pass) (:south . (:bid 2 :clubs)) (:west . :pass) (:north . (:bid 2 :spades)) (:east . :pass)))
                       :badge "Found 8-card ♠ fit + 25–27 combined HCP!"
                       :hint "You found your 8-card Spade fit AND have 25+ combined points — raise straight to 4♠ Game!"
                       :hint-code "4S"
                       :options '((:code "P" :label "Pass" :correct? nil :feedback "Never Pass with 25–27 combined points! Bid 4♠ Game.")
                                  (:code "3S" :label "3♠ (Invite)" :css "br-s-s" :correct? nil :feedback "3♠ only invites with 8–9 HCP. With 10 HCP + 15–17 = 25–27, jump straight to 4♠!")
                                  (:code "4S" :label "4♠ (Game!)" :css "br-s-s" :correct? t :feedback "4♠ Game! Stayman found your 8-card major fit cleanly.")))
                 (list :prompt "Step 3 of 3 (Jacoby Transfer): Partner opens 1NT, and this time you hold 5 Hearts (Q-J-9-6-2)! How do you transfer Partner into Hearts?"
                       :hands (list (cons :south (br-sort-hand (br-ac-cards "S7" "S4" "HQ" "HJ" "H9" "H6" "H2" "DK" "D8" "D3" "C9" "C6" "C4"))))
                       :auction (list :north '((:north . (:bid 1 :nt)) (:east . :pass)))
                       :badge "5 Hearts over Partner's 1NT"
                       :hint "To transfer Partner into Hearts, bid the suit ONE STEP BELOW Hearts: 2♦!"
                       :hint-code "2D"
                       :options '((:code "2D" :label "2♦ (Transfer → 2♥)" :css "br-s-d" :correct? t :feedback "Exactly right! Bid 2♦ so the strong 1NT hand bids 2♥ and becomes Declarer (keeping their hand hidden!).")
                                  (:code "2H" :label "2♥" :css "br-s-h" :correct? nil :feedback "In Jacoby Transfers, 2♥ actually shows 5+ SPADES (transferring to 2♠)! Bid 2♦ for Hearts.")
                                  (:code "2C" :label "2♣ (Stayman)" :css "br-s-c" :correct? nil :feedback "Stayman is for 4-card majors. With 5+ Hearts, use a Jacoby Transfer (2♦)!"))))))
  "The Academy's interactive lessons, in curriculum order.")

;;; ---------------- Lesson Engine & State Machine ----------------

(defun br-academy-chapters ()
  "Return all 6 Academy chapter metadata plists."
  *br-academy-chapters*)

(defun br-academy-lessons ()
  "Return all Academy lesson definitions, in curriculum order."
  *br-academy-lessons*)

(defun br-academy-lesson-count ()
  "How many lessons the Academy has."
  (length *br-academy-lessons*))

(defun br-academy-lesson (id)
  "Look up a lesson definition by string ID (e.g. \"1.1\")."
  (find id *br-academy-lessons* :key (lambda (l) (getf l :id)) :test #'string=))

;;; A lesson of :kind :parts is a sequence of parts, each one a :choice, :play or
;;; :hybrid plist of its own (with an optional :goal and :intro).  The state keeps
;;; :part, the part it is in; a finished part that is not the last is :part-done?,
;;; and the student moves on to the next with Continue (br-academy-next-part).

(defun br-academy-part-count (lesson)
  "How many parts LESSON has: 1 unless it is made of :parts."
  (max 1 (length (getf lesson :parts))))

(defun br-academy-part-view (lesson part)
  "LESSON as seen in part number PART: for a lesson made of :parts, that part's plist in
front of the lesson's own, so the part's :kind, :goal, :trump, :hands and :steps win while
:id, :title, :terms and :takeaway show through.  A one-part lesson is itself."
  (let ((parts (getf lesson :parts)))
    (if parts
        (append (nth (or part 0) parts) lesson)
        lesson)))

(defun br-academy-state-lesson (state)
  "The lesson definition STATE is in, as seen in its current part."
  (let ((lesson (br-academy-lesson (getf state :id))))
    (and lesson (br-academy-part-view lesson (getf state :part)))))

;;; Saved progress.  The page keeps the ids of the finished lessons in the browser,
;;; under the key biritch-academy-v2.  The v1 key held them before the lesson on
;;; voids became 4.3; the page carries a v1 list over once, renaming its ids by this
;;; table, so nobody loses a finished lesson or gets credit for one never played.

(defparameter *br-academy-v1-renames* '(("4.3" . "4.4"))
  "Lessons whose id changed since the v1 progress key, as (old . new).")

(defun br-academy-progress-js ()
  "The Academy's settings for the page script, as a JavaScript object literal."
  (format nil "{total:~d,renames:{~{~a~^,~}}}"
          (br-academy-lesson-count)
          (mapcar (lambda (r) (format nil "~s:~s" (car r) (cdr r))) *br-academy-v1-renames*)))

(defun br-academy-chapter-lessons (chapter-num)
  "Return lessons belonging to CHAPTER-NUM in curriculum order."
  (remove-if-not (lambda (l) (= (getf l :chapter) chapter-num)) *br-academy-lessons*))

(defun br-academy-next-lesson-id (id)
  "Return the ID of the lesson immediately following ID, or nil if ID is the last."
  (let ((pos (position id *br-academy-lessons* :key (lambda (l) (getf l :id)) :test #'string=)))
    (when (and pos (< (1+ pos) (length *br-academy-lessons*)))
      (getf (nth (1+ pos) *br-academy-lessons*) :id))))

(defun br-academy-copy-hands (hands)
  (mapcar (lambda (kv) (cons (car kv) (copy-list (cdr kv)))) hands))

(defun br-academy-find-play-rule (lesson trick-idx seat &optional current-trick)
  "The first of LESSON's steps for SEAT's card in trick TRICK-IDX.  A step with :led
applies only when CURRENT-TRICK, the trick so far, was led in that suit, or with :led
:none only when SEAT is on lead; a step without :led applies either way."
  (find-if (lambda (r)
             (and (= (or (getf r :trick) 0) trick-idx)
                  (eq (getf r :seat) seat)
                  (let ((led (getf r :led)))
                    (cond ((null led) t)
                          ((eq led :none) (null current-trick))
                          (t (and current-trick (eq led (br-card-suit (cdar current-trick)))))))))
           (getf lesson :steps)))

(defun br-academy-bot-card (lesson trick-idx seat hand current-trick trump declarer)
  (let* ((script (getf lesson :bot-script))
         (entry (find-if (lambda (e)
                           (and (= (first e) trick-idx)
                                (eq (second e) seat)))
                         script))
         (scripted (and entry (br-parse-card (cdr entry)))))
    (if (and scripted (member scripted hand :test #'equal))
        scripted
        (br-ai-choose-card-fast hand trump current-trick seat declarer))))

(defun br-academy-advance-play (state lesson)
  "Advance non-human turns and resolve completed tricks in STATE."
  (let* ((hands (br-academy-copy-hands (getf state :hands)))
         (cur (copy-list (getf state :current-trick)))
         (done (copy-list (getf state :completed-tricks)))
         (ns (or (getf state :ns-tricks) 0))
         (ew (or (getf state :ew-tricks) 0))
         (turn (getf state :turn))
         (trump (or (getf lesson :trump) :nt))
         (humans (or (getf lesson :human-controls) '(:south)))
         (max-tricks (or (getf lesson :finish-after-tricks)
                         (length (cdr (assoc :south (getf lesson :hands))))))
         (complete? (getf state :complete?)))
    (loop
      (when (or complete? (>= (length done) max-tricks))
        (setf complete? (>= ns (or (getf lesson :target-tricks) 0)))
        (return))
      (when (= (length cur) 4)
        (let ((winner (br-trick-winner cur trump)))
          (if (eq (br-side winner) :ns) (incf ns) (incf ew))
          (setf done (append done (list (list :plays cur :winner winner))))
          (setf cur nil)
          (setf turn winner)
          (when (>= (length done) max-tricks)
            (setf complete? (>= ns (or (getf lesson :target-tricks) 0)))
            (return))))
      (when (member turn humans)
        (return))
      (let* ((cell (assoc turn hands))
             (hand (cdr cell)))
        (when (null hand) (return))
        (let ((card (br-academy-bot-card lesson (length done) turn hand cur trump :south)))
          (setf (cdr cell) (remove card hand :test #'equal :count 1))
          (setf cur (append cur (list (cons turn card))))
          (setf turn (br-next-seat turn)))))
    (let ((next (copy-list state)))
      (setf (getf next :hands) hands
            (getf next :current-trick) cur
            (getf next :completed-tricks) done
            (getf next :ns-tricks) ns
            (getf next :ew-tricks) ew
            (getf next :turn) (if complete? nil turn)
            (getf next :complete?) complete?)
      next)))

(defun br-academy-init-play-stage (lesson &optional undo-stack feedback (part 0))
  (let* ((raw-hands (br-academy-copy-hands (getf lesson :hands)))
         (init-trick (copy-list (getf lesson :initial-trick)))
         (hands (br-academy-copy-hands raw-hands)))
    ;; Remove any cards already placed into :initial-trick from the seat hands
    (dolist (p init-trick)
      (let ((cell (assoc (car p) hands)))
        (when cell
          (setf (cdr cell) (remove (cdr p) (cdr cell) :test #'equal :count 1)))))
    (let* ((turn (if init-trick
                     (br-next-seat (car (car (last init-trick))))
                     (or (getf lesson :leader) :south)))
           (st (list :id (getf lesson :id)
                     :part part
                     :part-done? nil
                     :stage :play
                     :step-idx 0
                     :hands hands
                     :initial-hands raw-hands
                     :current-trick init-trick
                     :completed-tricks nil
                     :ns-tricks 0
                     :ew-tricks 0
                     :turn turn
                     :feedback feedback
                     :hint nil
                     :last-tried nil
                     :undo-stack undo-stack
                     :complete? nil)))
      (br-academy-advance-play st lesson))))

(defun br-academy-close-part (state)
  "STATE, but when it has just finished a part that is not its lesson's last, marked
:part-done? instead of :complete?, so the student sees how the part ended and moves on."
  (let ((lesson (br-academy-lesson (getf state :id)))
        (part (or (getf state :part) 0)))
    (if (and lesson (getf state :complete?) (< (1+ part) (br-academy-part-count lesson)))
        (let ((next (copy-list state)))
          (setf (getf next :complete?) nil
                (getf next :part-done?) t
                (getf next :turn) nil)
          next)
        state)))

(defun br-academy-init-stage (lesson part &optional undo-stack feedback)
  "A fresh state at the start of part PART of LESSON."
  (let ((view (br-academy-part-view lesson part)))
    (ecase (getf view :kind)
      (:play
       (br-academy-close-part (br-academy-init-play-stage view undo-stack feedback part)))
      ((:choice :hybrid)
       (list :id (getf lesson :id)
             :part part
             :part-done? nil
             :stage :choice
             :step-idx 0
             :hands nil
             :initial-hands nil
             :current-trick nil
             :completed-tricks nil
             :ns-tricks 0
             :ew-tricks 0
             :turn nil
             :feedback feedback
             :hint nil
             :last-tried nil
             :undo-stack undo-stack
             :complete? nil)))))

(defun br-academy-init-lesson (id)
  "Create a fresh interactive state plist for Academy lesson ID."
  (let ((lesson (br-academy-lesson id)))
    (unless lesson (error "Unknown academy lesson: ~s" id))
    (br-academy-init-stage lesson 0)))

(defun br-academy-next-part (state)
  "Move STATE on from a finished part to the start of its lesson's next part."
  (let* ((lesson (br-academy-lesson (getf state :id)))
         (part (1+ (or (getf state :part) 0))))
    (if (and lesson (getf state :part-done?) (< part (br-academy-part-count lesson)))
        (let ((intro (getf (nth part (getf lesson :parts)) :intro)))
          (br-academy-init-stage lesson part
                                 (cons (br-academy-snapshot state) (getf state :undo-stack))
                                 (and intro (list :kind :good :msg intro))))
        state)))

(defun br-academy-current-choice-step (state)
  (let ((lesson (br-academy-state-lesson state)))
    (when (and lesson (eq (getf state :stage) :choice))
      (let ((steps (if (eq (getf lesson :kind) :hybrid)
                       (getf lesson :choice-steps)
                       (getf lesson :steps))))
        (nth (or (getf state :step-idx) 0) steps)))))

(defun br-academy-snapshot (state)
  (list :part (getf state :part)
        :part-done? (getf state :part-done?)
        :stage (getf state :stage)
        :step-idx (getf state :step-idx)
        :hands (br-academy-copy-hands (getf state :hands))
        :initial-hands (br-academy-copy-hands (getf state :initial-hands))
        :current-trick (copy-list (getf state :current-trick))
        :completed-tricks (copy-list (getf state :completed-tricks))
        :ns-tricks (getf state :ns-tricks)
        :ew-tricks (getf state :ew-tricks)
        :turn (getf state :turn)
        :feedback (copy-list (getf state :feedback))
        :complete? (getf state :complete?)))

(defun br-academy-step-choice (state code)
  "Apply a choice button CODE in a :choice or :hybrid lesson STATE."
  (let* ((lesson (br-academy-state-lesson state))
         (step (br-academy-current-choice-step state)))
    (unless (and lesson step (not (getf state :complete?)) (not (getf state :part-done?)))
      (return-from br-academy-step-choice state))
    (let ((opt (find code (getf step :options) :key (lambda (o) (getf o :code)) :test #'string-equal)))
      (unless opt
        (return-from br-academy-step-choice state))
      (if (getf opt :correct?)
          (let* ((steps (if (eq (getf lesson :kind) :hybrid)
                            (getf lesson :choice-steps)
                            (getf lesson :steps)))
                 (next-idx (1+ (or (getf state :step-idx) 0)))
                 (undo (cons (br-academy-snapshot state) (getf state :undo-stack)))
                 (fb (list :kind :good :msg (getf opt :feedback))))
            (cond
              ((< next-idx (length steps))
               (let ((next (copy-list state)))
                 (setf (getf next :step-idx) next-idx
                       (getf next :feedback) fb
                       (getf next :hint) nil
                       (getf next :last-tried) nil
                       (getf next :undo-stack) undo)
                 next))
              ((eq (getf lesson :kind) :hybrid)
               (br-academy-init-play-stage lesson undo fb (or (getf state :part) 0)))
              (t
               (let ((next (copy-list state)))
                 (setf (getf next :feedback) fb
                       (getf next :hint) nil
                       (getf next :last-tried) nil
                       (getf next :undo-stack) undo
                       (getf next :complete?) t)
                 (br-academy-close-part next)))))
          (let ((next (copy-list state)))
            (setf (getf next :feedback) (list :kind :warn :msg (getf opt :feedback))
                  (getf next :last-tried) code)
            next)))))

(defun br-academy-step-play (state card-code)
  "Apply a card click CARD-CODE in a :play (or :hybrid play stage) lesson STATE."
  (let* ((lesson (br-academy-state-lesson state))
         (card (br-parse-card card-code))
         (turn (getf state :turn))
         (hands (getf state :hands))
         (hand (and turn (cdr (assoc turn hands))))
         (cur (getf state :current-trick))
         (done (getf state :completed-tricks)))
    (unless (and lesson card turn hand (eq (getf state :stage) :play)
                 (not (getf state :complete?)) (not (getf state :part-done?)))
      (return-from br-academy-step-play state))
    (unless (member card hand :test #'equal)
      (return-from br-academy-step-play state))
    (let* ((legal (br-legal-cards hand cur))
           (legal? (member card legal :test #'equal))
           (rule (br-academy-find-play-rule lesson (length done) turn cur)))
      (unless legal?
        (let ((msg (or (cdr (assoc :illegal (getf rule :wrong-rules)))
                       "Follow the led suit whenever you hold a card in that suit!"))
              (next (copy-list state)))
          (setf (getf next :feedback) (list :kind :warn :msg msg)
                (getf next :last-tried) card-code)
          (return-from br-academy-step-play next)))
      (when (and rule
                 (not (eq (getf rule :accept) :any-legal))
                 (not (member card-code (getf rule :accept) :test #'string-equal)))
        (let ((msg (or (cdr (assoc card-code (getf rule :wrong-rules) :test #'string-equal))
                       (getf rule :wrong-default)
                       "Not quite — check the lesson goal or click Show Me (Hint) for a Coach tip!"))
              (next (copy-list state)))
          (setf (getf next :feedback) (list :kind :warn :msg msg)
                (getf next :last-tried) card-code)
          (return-from br-academy-step-play next)))
      ;; Accepted card! Push undo, play card, and advance bots / trick resolution.
      (let* ((undo (cons (br-academy-snapshot state) (getf state :undo-stack)))
             (new-hands (br-academy-copy-hands hands))
             (cell (assoc turn new-hands))
             (next (copy-list state)))
        (setf (cdr cell) (remove card (cdr cell) :test #'equal :count 1))
        (setf (getf next :hands) new-hands
              (getf next :current-trick) (append cur (list (cons turn card)))
              (getf next :turn) (br-next-seat turn)
              (getf next :undo-stack) undo
              (getf next :hint) nil
              (getf next :last-tried) nil
              (getf next :feedback) (list :kind :good :msg (or (and rule (getf rule :good)) "Good play!")))
        (br-academy-close-part (br-academy-advance-play next lesson))))))

(defun br-academy-hint (state)
  "Populate :hint on STATE for the current decision point."
  (let ((lesson (br-academy-state-lesson state))
        (next (copy-list state)))
    (when (and lesson (not (getf state :complete?)))
      (cond
        ((getf state :part-done?)
         (setf (getf next :hint)
               (list :msg "This part is done: click Continue for the next one." :code nil)))
        ((eq (getf state :stage) :choice)
         (let ((step (br-academy-current-choice-step state)))
           (when step
             (setf (getf next :hint)
                   (list :msg (getf step :hint) :code (getf step :hint-code))))))
        (t
         (let* ((turn (getf state :turn))
                (hand (and turn (cdr (assoc turn (getf state :hands)))))
                (rule (br-academy-find-play-rule lesson
                                                 (length (getf state :completed-tricks))
                                                 turn
                                                 (getf state :current-trick))))
           (when rule
             (let* ((accept (getf rule :accept))
                    (raw-code (getf rule :hint-code))
                    (live-code (cond ((and raw-code hand (member (br-parse-card raw-code) hand :test #'equal))
                                      raw-code)
                                     ((and (listp accept) hand)
                                      (or (find-if (lambda (c) (member (br-parse-card c) hand :test #'equal)) accept)
                                          raw-code))
                                     (t raw-code))))
               (setf (getf next :hint)
                     (list :msg (getf rule :hint) :code live-code))))))))
    next))

(defun br-academy-undo (state)
  "Clear a warning if present, or step back to the previous undo snapshot."
  (cond
    ((and (getf state :feedback) (eq (getf (getf state :feedback) :kind) :warn))
     (let ((next (copy-list state)))
       (setf (getf next :feedback) nil
             (getf next :last-tried) nil)
       next))
    ((getf state :undo-stack)
     (let* ((snap (first (getf state :undo-stack)))
            (next (copy-list state)))
       (setf (getf next :part) (getf snap :part)
             (getf next :part-done?) (getf snap :part-done?)
             (getf next :stage) (getf snap :stage)
             (getf next :step-idx) (getf snap :step-idx)
             (getf next :hands) (br-academy-copy-hands (getf snap :hands))
             (getf next :initial-hands) (br-academy-copy-hands (getf snap :initial-hands))
             (getf next :current-trick) (copy-list (getf snap :current-trick))
             (getf next :completed-tricks) (copy-list (getf snap :completed-tricks))
             (getf next :ns-tricks) (getf snap :ns-tricks)
             (getf next :ew-tricks) (getf snap :ew-tricks)
             (getf next :turn) (getf snap :turn)
             (getf next :feedback) (copy-list (getf snap :feedback))
             (getf next :complete?) (getf snap :complete?)
             (getf next :hint) nil
             (getf next :last-tried) nil
             (getf next :undo-stack) (rest (getf state :undo-stack)))
       next))
    (t state)))

;;; ---------------- Beginner Coach Helpers ----------------

(defun br-coach-contract-summary (contract ns-tricks ew-tricks)
  "Return plain-English contract translator & live trick progress plist."
  (when contract
    (let* ((lvl (getf contract :level))
           (st (getf contract :strain))
           (dec (getf contract :declarer))
           (dec-side (br-side dec))
           (needed (+ 6 lvl))
           (won (if (eq dec-side :ns) ns-tricks ew-tricks))
           (rem (max 0 (- needed won)))
           (strain-desc (if (eq st :nt)
                            "No trump suit"
                            (format nil "~a trump" (string-capitalize (br-suit-word st)))))
           (label (format nil "~d~a = Win ~d of 13 tricks (~a)"
                          lvl (br-suit-symbol st) needed strain-desc))
           (progress (if (zerop rem)
                         (format nil "Contract made! (~d of ~d)" won needed)
                         (format nil "Need ~d more of ~d" rem needed))))
      (list :label label :progress progress :needed needed :won won :remaining rem :made? (zerop rem)))))

(defun br-coach-bid-meaning (dealer calls seat bid &optional conv)
  "Return a plain-English meaning for BID if SEAT makes it next in CALLS."
  (cond
    ((not (br-legal-bid? dealer calls seat bid)) nil)
    ((eq bid :pass) "Pass — decline to raise or make a new bid right now.")
    ((eq bid :double)
     (let ((base (br-explain-bid (append calls (list (cons seat :double))) (length calls) conv)))
       (format nil "~a." base)))
    ((eq bid :redouble) "Redouble — raise the stakes with strong confidence in making the doubled contract.")
    ((br-bid-p bid)
     (let* ((lvl (br-bid-level bid))
            (st (br-bid-strain bid))
            (tricks (+ 6 lvl))
            (base (br-explain-bid (append calls (list (cons seat bid))) (length calls) conv)))
       (format nil "~a · Offers to win ~d of 13 tricks~a."
               base tricks
               (if (eq st :nt) " (no trump suit)" (format nil " (~a trump)" (br-suit-word st))))))
    (t nil)))
