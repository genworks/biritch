;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/ai.lisp -- SAYC-inspired bidding AI, card-play AI, and full-deal simulation.
;;; Biritch, Contract Bridge in Gendl.  The deployable single file is built from
;;; source/ in file-ordering.sexp order by build/handover.lisp.

(in-package :biritch)

;;; ---------------- SAYC-Inspired Computer AI ----------------

(defun br-suit-cards (hand suit)
  (remove-if-not (lambda (c) (eq (br-card-suit c) suit)) hand))

(defun br-suit-len (hand suit)
  (count suit hand :key #'br-card-suit))

(defun br-suit-hcp (hand suit)
  (loop for c in hand when (eq (br-card-suit c) suit) sum (br-card-hcp c)))

(defun br-balanced-p (hand)
  (let* ((lens (mapcar (lambda (s) (br-suit-len hand s)) *br-suits*))
         (voids (count 0 lens))
         (singles (count 1 lens))
         (doubles (count 2 lens)))
    (and (zerop voids) (zerop singles) (<= doubles 1))))

(defun br-length-pts (hand)
  (loop for s in *br-suits*
        for n = (br-suit-len hand s)
        when (>= n 5) sum (- n 4)))

(defun br-shortage-pts (hand)
  (loop for s in *br-suits*
        for n = (br-suit-len hand s)
        sum (cond ((= n 0) 3) ((= n 1) 2) ((= n 2) 1) (t 0))))

(defun br-has-stopper-p (hand suit)
  (let* ((cards (br-suit-cards hand suit))
         (n (length cards))
         (ranks (mapcar #'br-card-rank cards)))
    (or (member 14 ranks)
        (and (>= n 2) (member 13 ranks))
        (and (>= n 3) (member 12 ranks))
        (and (>= n 4) (member 11 ranks)))))

(defun br-longest-suit (hand &optional (suits *br-suits*))
  (let ((best nil) (best-n -1) (best-h -1))
    (dolist (s suits best)
      (let ((n (br-suit-len hand s))
            (h (br-suit-hcp hand s)))
        (when (or (> n best-n)
                  (and (= n best-n) (> h best-h))
                  (and (= n best-n) (= h best-h)
                       best (> (position s *br-suits*) (position best *br-suits*))))
          (setf best s best-n n best-h h))))))

(defun br-better-minor (hand)
  (let ((c (br-suit-len hand :clubs))
        (d (br-suit-len hand :diamonds)))
    (cond ((> d c) :diamonds)
          ((> c d) :clubs)
          ((>= d 4) :diamonds)
          (t :clubs))))

(defun br-top-honors-count (hand suit)
  (count-if (lambda (c) (and (eq (br-card-suit c) suit) (>= (br-card-rank c) 11))) hand))

(defun br-safe-bid (dealer calls seat candidate)
  (if (and candidate (br-legal-bid? dealer calls seat candidate))
      candidate
      :pass))

(defun br-ai-opening-bid (hand)
  (let* ((hcp (br-hand-hcp hand))
         (tp (+ hcp (br-length-pts hand)))
         (bal (br-balanced-p hand))
         (ns (br-suit-len hand :spades))
         (nh (br-suit-len hand :hearts))
         (nd (br-suit-len hand :diamonds))
         (nc (br-suit-len hand :clubs)))
    (cond
      ((>= hcp 22) '(:bid 2 :clubs))
      ((and bal (<= 20 hcp 21)) '(:bid 2 :nt))
      ((and bal (<= 15 hcp 17)) '(:bid 1 :nt))
      ((>= tp 13)
       (cond ((or (>= ns 5) (>= nh 5))
              (if (>= ns nh) '(:bid 1 :spades) '(:bid 1 :hearts)))
             (t (list :bid 1 (br-better-minor hand)))))
      ;; Weak 3-level preempt with 7+ card suit
      ((and (<= 5 hcp 10)
            (some (lambda (s) (and (>= (br-suit-len hand s) 7)
                                   (>= (br-top-honors-count hand s) 2)))
                  *br-suits*))
       (let ((s (br-longest-suit hand)))
         (list :bid 3 s)))
      ;; Weak 2-level opening in S, H, or D
      ((and (<= 5 hcp 10)
            (or (and (= ns 6) (>= (br-top-honors-count hand :spades) 2) (< nh 4))
                (and (= nh 6) (>= (br-top-honors-count hand :hearts) 2) (< ns 4))
                (and (= nd 6) (>= (br-top-honors-count hand :diamonds) 2) (< ns 4) (< nh 4))))
       (cond ((= ns 6) '(:bid 2 :spades))
             ((= nh 6) '(:bid 2 :hearts))
             (t '(:bid 2 :diamonds))))
      ((and (<= 5 hcp 10) (>= nc 7) (>= (br-top-honors-count hand :clubs) 2))
       '(:bid 3 :clubs))
      (t :pass))))

(defun br-ai-respond (hand p-bid)
  (let* ((hcp (br-hand-hcp hand))
         (bal (br-balanced-p hand))
         (ns (br-suit-len hand :spades))
         (nh (br-suit-len hand :hearts))
         (plvl (br-bid-level p-bid))
         (pst (br-bid-strain p-bid)))
    (cond
      ;; Responding to strong 2C
      ((and (= plvl 2) (eq pst :clubs))
       (cond ((and (>= hcp 8) (>= ns 5)) '(:bid 2 :spades))
             ((and (>= hcp 8) (>= nh 5)) '(:bid 2 :hearts))
             ((and (>= hcp 8) bal) '(:bid 2 :nt))
             ((and (>= hcp 8) (>= (br-suit-len hand :diamonds) 5)) '(:bid 3 :diamonds))
             (t '(:bid 2 :diamonds))))
      ;; Responding to 1NT (15-17)
      ((and (= plvl 1) (eq pst :nt))
       (cond ((>= hcp 18) '(:bid 6 :nt))
             ((>= hcp 16) '(:bid 4 :nt))
             ((>= hcp 10)
              (cond ((>= ns 5) '(:bid 4 :spades))
                    ((>= nh 5) '(:bid 4 :hearts))
                    ((or (>= ns 4) (>= nh 4)) '(:bid 2 :clubs))
                    (t '(:bid 3 :nt))))
             ((>= hcp 8)
              (if (or (>= ns 4) (>= nh 4)) '(:bid 2 :clubs) '(:bid 2 :nt)))
             ((>= ns 5) '(:bid 2 :spades))
             ((>= nh 5) '(:bid 2 :hearts))
             (t :pass)))
      ;; Responding to 2NT (20-21)
      ((and (= plvl 2) (eq pst :nt))
       (cond ((>= hcp 13) '(:bid 6 :nt))
             ((>= hcp 5)
              (cond ((>= ns 5) '(:bid 4 :spades))
                    ((>= nh 5) '(:bid 4 :hearts))
                    (t '(:bid 3 :nt))))
             (t :pass)))
      ;; Responding to 1H or 1S
      ((and (= plvl 1) (member pst '(:hearts :spades)))
       (let ((fit (>= (br-suit-len hand pst) 3))
             (supp (+ hcp (br-shortage-pts hand))))
         (cond ((< hcp 6) :pass)
               (fit
                (cond ((>= supp 13) (list :bid 4 pst))
                      ((>= supp 10) (list :bid 3 pst))
                      (t (list :bid 2 pst))))
               ((and (eq pst :hearts) (>= ns 4)) '(:bid 1 :spades))
               ((and (>= hcp 13) bal) '(:bid 3 :nt))
               ((and (>= hcp 10) bal) '(:bid 2 :nt))
               ((>= hcp 10)
                (let ((s (br-longest-suit hand (remove pst *br-suits*))))
                  (if (>= (br-suit-len hand s) 4)
                      (list :bid 2 s)
                      '(:bid 1 :nt))))
               (t '(:bid 1 :nt)))))
      ;; Responding to 1C or 1D
      ((and (= plvl 1) (member pst '(:clubs :diamonds)))
       (let ((fit (>= (br-suit-len hand pst) 4)))
         (cond ((< hcp 6) :pass)
               ((and (>= nh 4) (>= ns 4)) (if (>= ns 5) '(:bid 1 :spades) '(:bid 1 :hearts)))
               ((>= nh 4) '(:bid 1 :hearts))
               ((>= ns 4) '(:bid 1 :spades))
               ((and (eq pst :clubs) (>= (br-suit-len hand :diamonds) 4) (not fit)) '(:bid 1 :diamonds))
               ((and (>= hcp 13) bal) '(:bid 3 :nt))
               ((and (>= hcp 10) bal) '(:bid 2 :nt))
               ((and fit (>= hcp 10)) (list :bid 3 pst))
               ((and fit (>= hcp 6)) (list :bid 2 pst))
               (t '(:bid 1 :nt)))))
      ;; Responding to weak 2
      ((and (= plvl 2) (member pst '(:diamonds :hearts :spades)))
       (let ((fit (>= (br-suit-len hand pst) 3)))
         (cond ((and fit (>= hcp 15) (member pst '(:hearts :spades))) (list :bid 4 pst))
               ((and fit (>= hcp 12) (member pst '(:hearts :spades))) (list :bid 3 pst))
               ((and (>= hcp 16) bal) '(:bid 3 :nt))
               (t :pass))))
      (t :pass))))

(defun br-ai-rebid (hand my-bids partner-bids last-contract)
  (let* ((hcp (br-hand-hcp hand))
         (tp (+ hcp (br-length-pts hand)))
         (my-first (first my-bids))
         (p-last (car (last partner-bids)))
         (cur-bid (cdr last-contract))
         (cur-lvl (br-bid-level cur-bid))
         (cur-st (br-bid-strain cur-bid))
         (own-contract? (member cur-bid (append my-bids partner-bids) :test #'equal)))
    (cond
      ;; Already at game or higher: pass unless slam values
      ((and own-contract?
            (or (and (eq cur-st :nt) (>= cur-lvl 3))
                (and (member cur-st '(:hearts :spades)) (>= cur-lvl 4))
                (>= cur-lvl 5)))
       :pass)
      ;; Already bid twice: stop to keep auctions crisp
      ((>= (length my-bids) 2) :pass)
      ;; Stayman response after 1NT - 2C
      ((and (equal my-first '(:bid 1 :nt)) (equal p-last '(:bid 2 :clubs)))
       (cond ((>= (br-suit-len hand :hearts) 4) '(:bid 2 :hearts))
             ((>= (br-suit-len hand :spades) 4) '(:bid 2 :spades))
             (t '(:bid 2 :diamonds))))
      ;; Follow-up after Stayman reply (responder bid 2C over 1NT)
      ((and (equal my-first '(:bid 2 :clubs))
            (equal (first partner-bids) '(:bid 1 :nt))
            p-last)
       (let ((pst (br-bid-strain p-last)))
         (cond ((and (member pst '(:hearts :spades)) (>= (br-suit-len hand pst) 4))
                (if (>= hcp 10) (list :bid 4 pst) (list :bid 3 pst)))
               ((>= hcp 10) '(:bid 3 :nt))
               (t '(:bid 2 :nt)))))
      ;; Strong 2C opener rebid
      ((equal my-first '(:bid 2 :clubs))
       (let ((s (br-longest-suit hand)))
         (cond ((and (br-balanced-p hand) (>= hcp 22)) '(:bid 2 :nt))
               ((>= (br-suit-len hand s) 5) (list :bid (if (member s '(:hearts :spades)) 2 3) s))
               (t '(:bid 2 :nt)))))
      ;; Partner invited with 2NT or 3M
      ((and p-last (equal p-last '(:bid 2 :nt)))
       (if (>= hcp 15) '(:bid 3 :nt) :pass))
      ((and p-last (= (br-bid-level p-last) 3) (member (br-bid-strain p-last) '(:hearts :spades)))
       (if (>= tp 15) (list :bid 4 (br-bid-strain p-last)) :pass))
      ;; Partner raised our major to 2M
      ((and p-last (= (br-bid-level p-last) 2) (eq (br-bid-strain p-last) (br-bid-strain my-first))
            (member (br-bid-strain my-first) '(:hearts :spades)))
       (cond ((>= tp 19) (list :bid 4 (br-bid-strain my-first)))
             ((>= tp 16) (list :bid 3 (br-bid-strain my-first)))
             (t :pass)))
      ;; Partner bid a new major at 1-level -> raise with 4+ fit or rebid
      ((and p-last (= (br-bid-level p-last) 1) (member (br-bid-strain p-last) '(:hearts :spades)))
       (let ((pst (br-bid-strain p-last)))
         (cond ((>= (br-suit-len hand pst) 4)
                (cond ((>= tp 19) (list :bid 4 pst))
                      ((>= tp 16) (list :bid 3 pst))
                      (t (list :bid 2 pst))))
               ((and (br-balanced-p hand) (<= 18 hcp 19)) '(:bid 2 :nt))
               ((br-balanced-p hand) '(:bid 1 :nt))
               ((and (member (br-bid-strain my-first) *br-suits*)
                     (>= (br-suit-len hand (br-bid-strain my-first)) 6))
                (list :bid 2 (br-bid-strain my-first)))
               (t :pass))))
      (t :pass))))

(defun br-ai-compete (hand dealer calls seat last-contract doubled)
  (let* ((hcp (br-hand-hcp hand))
         (bal (br-balanced-p hand))
         (opp-bid (cdr last-contract))
         (opp-lvl (br-bid-level opp-bid))
         (opp-st (br-bid-strain opp-bid))
         (my-side (br-side seat))
         (partner-seat (br-partner seat))
         (partner-bids (loop for e in calls
                             when (and (eq (car e) partner-seat) (br-bid-p (cdr e)))
                             collect (cdr e)))
         (my-bids (loop for e in calls
                        when (and (eq (car e) seat) (br-bid-p (cdr e)))
                        collect (cdr e))))
    (cond
      ((>= (length my-bids) 1) :pass)
      ;; Support partner's overcall
      ((and partner-bids (not (eq (br-side (car last-contract)) my-side)))
       (let* ((pb (car (last partner-bids)))
              (pst (br-bid-strain pb))
              (fit (and (member pst *br-suits*) (>= (br-suit-len hand pst) 3))))
         (cond ((and fit (>= hcp 13) (member pst '(:hearts :spades)) (< opp-lvl 4))
                (list :bid 4 pst))
               ((and fit (>= hcp 8) (<= opp-lvl 2))
                (list :bid (1+ opp-lvl) pst))
               (t :pass))))
      ;; Penalty double of high opponent contract
      ((and (null doubled)
            (not (eq (br-side (car last-contract)) my-side))
            (>= opp-lvl 4)
            (>= hcp 13)
            (member opp-st *br-suits*)
            (>= (br-suit-len hand opp-st) 4)
            (>= (br-top-honors-count hand opp-st) 2))
       :double)
      ;; Direct 1NT overcall (15-18 balanced with stopper)
      ((and (= opp-lvl 1) bal (<= 15 hcp 18)
            (member opp-st *br-suits*)
            (br-has-stopper-p hand opp-st))
       '(:bid 1 :nt))
      ;; Suit overcall at 1- or 2-level
      ((<= opp-lvl 2)
       (let* ((candidates (remove opp-st *br-suits*))
              (best (br-longest-suit hand candidates))
              (len (br-suit-len hand best))
              (hon (br-top-honors-count hand best))
              (b1 (list :bid 1 best))
              (b2 (list :bid 2 best)))
         (cond ((and (>= len 5) (>= hon 2) (<= 8 hcp 16) (br-legal-bid? dealer calls seat b1)) b1)
               ((and (>= len 5) (>= hon 2) (<= 10 hcp 16) (br-legal-bid? dealer calls seat b2)) b2)
               ;; Takeout double
               ((and (null doubled)
                     (>= hcp 12)
                     (member opp-st *br-suits*)
                     (<= (br-suit-len hand opp-st) 2)
                     (every (lambda (s) (>= (br-suit-len hand s) 3)) candidates))
                :double)
               (t :pass))))
      (t :pass))))

(defun br-ai-choose-bid (hand dealer calls seat)
  "Choose a legal SAYC-inspired bid for SEAT."
  (when (> (length calls) 24)
    (return-from br-ai-choose-bid :pass))
  (let* ((st (br-auction-state dealer calls))
         (lc (getf st :last-contract))
         (dbl (getf st :doubled))
         (partner-seat (br-partner seat))
         (my-bids (loop for e in calls when (and (eq (car e) seat) (br-bid-p (cdr e))) collect (cdr e)))
         (p-bids (loop for e in calls when (and (eq (car e) partner-seat) (br-bid-p (cdr e))) collect (cdr e)))
         (opp-bids (loop for e in calls
                         when (and (not (eq (br-side (car e)) (br-side seat)))
                                   (br-bid-p (cdr e)))
                         collect (cdr e)))
         (cand
          (cond
            ((null lc) (br-ai-opening-bid hand))
            ((and (null my-bids) p-bids (null opp-bids))
             (br-ai-respond hand (car (last p-bids))))
            ((and my-bids (null opp-bids))
             (br-ai-rebid hand my-bids p-bids lc))
            ((and my-bids (eq (br-side (car lc)) (br-side seat)))
             (br-ai-rebid hand my-bids p-bids lc))
            (t (br-ai-compete hand dealer calls seat lc dbl)))))
    (br-safe-bid dealer calls seat cand)))

;;; ---------------- Card Play AI ----------------

(defun br-lowest-card (cards)
  (let ((best (first cards)))
    (dolist (c (rest cards) best)
      (when (< (br-card-rank c) (br-card-rank best))
        (setf best c)))))

(defun br-highest-card (cards)
  (let ((best (first cards)))
    (dolist (c (rest cards) best)
      (when (> (br-card-rank c) (br-card-rank best))
        (setf best c)))))

(defun br-cheapest-winner (cards best-card led-suit trump-strain)
  (let ((winners (remove-if-not (lambda (c) (br-card-beats? c best-card led-suit trump-strain)) cards)))
    (when winners (br-lowest-card winners))))

(defun br-choose-lead (hand trump-strain)
  (let* ((trump? (and trump-strain (not (eq trump-strain :nt))))
         (non-trump-suits (if trump? (remove trump-strain *br-suits*) *br-suits*))
         (avail-suits (remove-if (lambda (s) (zerop (br-suit-len hand s))) non-trump-suits)))
    (when (null avail-suits)
      ;; Only trumps left
      (return-from br-choose-lead (br-highest-card hand)))
    ;; 1. Lead Ace from AK
    (dolist (s avail-suits)
      (let ((ranks (mapcar #'br-card-rank (br-suit-cards hand s))))
        (when (and (member 14 ranks) (member 13 ranks))
          (return-from br-choose-lead (br-card s 14)))))
    ;; 2. Lead top of touching honor sequence (KQ, QJ, JT)
    (dolist (s avail-suits)
      (let* ((cards (sort (copy-list (br-suit-cards hand s)) #'> :key #'br-card-rank))
             (ranks (mapcar #'br-card-rank cards)))
        (when (and (>= (length ranks) 2)
                   (>= (first ranks) 11)
                   (= (first ranks) (1+ (second ranks))))
          (return-from br-choose-lead (first cards)))))
    ;; 3. In trump contracts, consider a non-trump singleton for a ruff
    (when (and trump? (plusp (br-suit-len hand trump-strain)))
      (dolist (s avail-suits)
        (when (= (br-suit-len hand s) 1)
          (let ((c (first (br-suit-cards hand s))))
            (when (<= (br-card-rank c) 11)
              (return-from br-choose-lead c))))))
    ;; 4. Fourth-best from longest available suit (avoid leading away from unsupported Ace if possible)
    (let* ((s (br-longest-suit hand avail-suits))
           (cards (sort (copy-list (br-suit-cards hand s)) #'> :key #'br-card-rank)))
      (cond ((>= (length cards) 4) (nth 3 cards))
            ((= (length cards) 3) (br-lowest-card cards))
            (t (first cards))))))

(defun br-choose-discard (hand trump-strain)
  (let* ((trump? (and trump-strain (not (eq trump-strain :nt))))
         (non-trumps (if trump?
                         (remove-if (lambda (c) (eq (br-card-suit c) trump-strain)) hand)
                         hand))
         (pool (if non-trumps non-trumps hand)))
    ;; Prefer lowest rank card from a suit with low honor value
    (let ((best (first pool)))
      (dolist (c (rest pool) best)
        (let ((rc (br-card-rank c))
              (rb (br-card-rank best)))
          (when (or (< rc rb)
                    (and (= rc rb)
                         (< (br-suit-hcp hand (br-card-suit c))
                            (br-suit-hcp hand (br-card-suit best)))))
            (setf best c)))))))

(defun br-ai-choose-card (hand trump-strain current-trick seat)
  "Choose a smart, 100% legal card for SEAT."
  (let ((legal (br-legal-cards hand current-trick)))
    (when (null (cdr legal))
      (return-from br-ai-choose-card (first legal)))
    (when (null current-trick)
      (return-from br-ai-choose-card (br-choose-lead legal trump-strain)))
    (let* ((led-suit (br-card-suit (cdar current-trick)))
           (pos (length current-trick))
           (win-play (br-trick-winning-play current-trick trump-strain))
           (win-seat (car win-play))
           (win-card (cdr win-play))
           (partner-winning? (eq win-seat (br-partner seat)))
           (following? (eq (br-card-suit (first legal)) led-suit))
           (trump? (and trump-strain (not (eq trump-strain :nt)))))
      (cond
        ;; Following suit
        (following?
         (cond
           ;; 4th hand: beat cheaply if opponents winning, else duck low
           ((= pos 3)
            (if partner-winning?
                (br-lowest-card legal)
                (or (br-cheapest-winner legal win-card led-suit trump-strain)
                    (br-lowest-card legal))))
           ;; 3rd hand: partner winning strongly -> duck; else 3rd hand high
           ((= pos 2)
            (if (and partner-winning?
                     (or (>= (br-card-rank win-card) 12)
                         (and trump? (eq (br-card-suit win-card) trump-strain))))
                (br-lowest-card legal)
                (let ((high (br-highest-card legal)))
                  (if (br-card-beats? high win-card led-suit trump-strain)
                      ;; Play lowest of touching top sequence
                      (let* ((sorted (sort (copy-list legal) #'> :key #'br-card-rank))
                             (pick (first sorted)))
                        (loop for c in (rest sorted)
                              while (= (br-card-rank c) (1- (br-card-rank pick)))
                              do (when (br-card-beats? c win-card led-suit trump-strain)
                                   (setf pick c)))
                        pick)
                      (br-lowest-card legal)))))
           ;; 2nd hand: usually 2nd hand low, or cover an honor with an honor
           (t
            (if (and (>= (br-card-rank win-card) 11)
                     (br-cheapest-winner legal win-card led-suit trump-strain))
                (let ((cover (br-cheapest-winner legal win-card led-suit trump-strain)))
                  (if (>= (br-card-rank cover) 12) cover (br-lowest-card legal)))
                (br-lowest-card legal)))))
        ;; Void in led suit: ruff if opponents winning and we can overruff, else discard
        (t
         (let* ((trumps (when trump? (br-suit-cards legal trump-strain)))
                (winning-trump (when (and trumps (not partner-winning?))
                                 (br-cheapest-winner trumps win-card led-suit trump-strain))))
           (cond
             ((and winning-trump
                   (or (= pos 3)
                       (not partner-winning?)))
              winning-trump)
             (t (br-choose-discard legal trump-strain)))))))))

(defun br-simulate-deal (&key (board-no 1) rng)
  "Simulate one complete 4-bot deal from shuffle through auction, 13 tricks, and scoring."
  (let* ((dealer (br-board-dealer board-no))
         (vul (br-board-vul board-no))
         (hands (br-deal-hands rng))
         (calls nil)
         (ast nil))
    ;; Auction
    (loop
      (setf ast (br-auction-state dealer calls))
      (unless (eq (getf ast :status) :bidding) (return))
      (let* ((turn (getf ast :turn))
             (hand (cdr (assoc turn hands)))
             (bid (br-ai-choose-bid hand dealer calls turn)))
        (unless (br-legal-bid? dealer calls turn bid)
          (error "Illegal AI bid ~s by ~s" bid turn))
        (setf calls (append calls (list (cons turn bid))))))
    (when (eq (getf ast :status) :passed-out)
      (return-from br-simulate-deal
        (list :status :passed-out :board-no board-no :dealer dealer :vul vul :calls calls :score 0)))
    ;; Play 13 tricks
    (let* ((contract (getf ast :contract))
           (strain (getf contract :strain))
           (declarer (getf contract :declarer))
           (rem-hands (mapcar (lambda (kv) (cons (car kv) (copy-list (cdr kv)))) hands))
           (leader (br-next-seat declarer))
           (ns-tricks 0)
           (ew-tricks 0)
           (tricks nil))
      (loop repeat 13 do
        (let ((plays nil)
              (seat leader))
          (loop repeat 4 do
            (let* ((cell (assoc seat rem-hands))
                   (hand (cdr cell))
                   (card (br-ai-choose-card hand strain plays seat))
                   (legal (br-legal-cards hand plays)))
              (unless (member card legal :test #'equal)
                (error "Illegal AI play ~s by ~s" card seat))
              (setf (cdr cell) (remove card hand :test #'equal :count 1))
              (setf plays (append plays (list (cons seat card))))
              (setf seat (br-next-seat seat))))
          (let ((winner (br-trick-winner plays strain)))
            (if (eq (br-side winner) :ns) (incf ns-tricks) (incf ew-tricks))
            (push (list :plays plays :winner winner) tricks)
            (setf leader winner))))
      (let* ((dec-side (br-side declarer))
             (dec-tricks (if (eq dec-side :ns) ns-tricks ew-tricks))
             (vul? (br-vulnerable-p vul dec-side))
             (res (br-score-contract (getf contract :level) strain (getf contract :doubled) vul? dec-tricks)))
        (list :status :scored
              :board-no board-no
              :dealer dealer
              :vul vul
              :calls calls
              :contract contract
              :ns-tricks ns-tricks
              :ew-tricks ew-tricks
              :tricks (nreverse tricks)
              :result res)))))

;;; ---------------- Beginner-Friendly Plain-English Hints ----------------

(defun br-suit-word (suit)
  (ecase suit
    (:clubs "clubs")
    (:diamonds "diamonds")
    (:hearts "hearts")
    (:spades "spades")
    (:nt "no-trump")))

(defun br-suit-singular (suit)
  (ecase suit
    (:clubs "club")
    (:diamonds "diamond")
    (:hearts "heart")
    (:spades "spade")
    (:nt "no-trump")))

(defun br-card-pretty (card)
  (format nil "~a~a" (br-rank-label (br-card-rank card)) (br-suit-symbol (br-card-suit card))))

(defun br-ai-hint-bid (hand dealer calls seat)
  "Return plist (:bid BID :code CODE :label LABEL :reason STRING) explaining why."
  (let* ((bid (br-ai-choose-bid hand dealer calls seat))
         (hcp (br-hand-hcp hand))
         (tp (+ hcp (br-length-pts hand)))
         (bal (br-balanced-p hand))
         (st (br-auction-state dealer calls))
         (lc (getf st :last-contract))
         (partner-seat (br-partner seat))
         (my-bids (loop for e in calls when (and (eq (car e) seat) (br-bid-p (cdr e))) collect (cdr e)))
         (p-bids (loop for e in calls when (and (eq (car e) partner-seat) (br-bid-p (cdr e))) collect (cdr e)))
         (opp-bids (loop for e in calls
                         when (and (not (eq (br-side (car e)) (br-side seat)))
                                   (br-bid-p (cdr e)))
                         collect (cdr e)))
         (label (br-bid-label bid))
         (reason
          (cond
            ;; 1. Opening bid
            ((null lc)
             (cond
               ((eq bid :pass)
                (format nil "You have ~d HCP (and ~d total points) — below the ~d+ points usually needed to open, so Pass." hcp tp 13))
               ((equal bid '(:bid 2 :clubs))
                (format nil "You have a powerhouse ~d HCP (22+) — open a strong, artificial 2♣." hcp))
               ((equal bid '(:bid 2 :nt))
                (format nil "You have ~d HCP with a balanced hand (20–21 HCP) — open 2NT." hcp))
               ((equal bid '(:bid 1 :nt))
                (format nil "You have ~d HCP with a balanced hand (15–17 HCP) — open 1NT." hcp))
               ((and (br-bid-p bid) (= (br-bid-level bid) 1) (member (br-bid-strain bid) '(:hearts :spades)))
                (let ((s (br-bid-strain bid)))
                  (format nil "You have ~d HCP and ~d ~a — open your 5+ card major (~a)."
                          hcp (br-suit-len hand s) (br-suit-word s) label)))
               ((and (br-bid-p bid) (= (br-bid-level bid) 1))
                (format nil "You have ~d HCP with no 5-card major — open your better minor (~a)." hcp label))
               ((and (br-bid-p bid) (= (br-bid-level bid) 2))
                (let ((s (br-bid-strain bid)))
                  (format nil "You have ~d HCP with a strong 6-card ~a suit — open a preemptive weak ~a."
                          hcp (br-suit-word s) label)))
               ((and (br-bid-p bid) (= (br-bid-level bid) 3))
                (let ((s (br-bid-strain bid)))
                  (format nil "You have ~d HCP with a ~d-card ~a suit — preempt at the 3-level (~a)."
                          hcp (br-suit-len hand s) (br-suit-word s) label)))
               (t (format nil "With ~d HCP, open ~a." hcp label))))
            ;; 2. First response to partner's opening
            ((and (null my-bids) p-bids (null opp-bids))
             (let* ((pb (car (last p-bids)))
                    (plbl (br-bid-label pb))
                    (pst (br-bid-strain pb))
                    (plvl (br-bid-level pb)))
               (cond
                 ((eq bid :pass)
                  (if (and (= plvl 1) (eq pst :nt))
                      (format nil "Partner opened 1NT and you have ~d HCP — not enough for game, so Pass." hcp)
                      (format nil "Partner opened ~a and you have ~d HCP — too weak to respond, so Pass." plbl hcp)))
                 ((and (= plvl 1) (eq pst :nt) (equal bid '(:bid 2 :clubs)))
                  (format nil "Partner opened 1NT and you have ~d HCP with a 4-card major — bid 2♣ (Stayman) to ask if partner has a 4-card major." hcp))
                 ((and (= plvl 1) (eq pst :nt) (br-bid-p bid) (eq (br-bid-strain bid) :nt))
                  (format nil "Partner opened 1NT (15–17) and you have ~d HCP — bid ~a ~a."
                          hcp label
                          (cond ((>= (br-bid-level bid) 6) "for a small slam")
                                ((>= (br-bid-level bid) 4) "to invite slam")
                                ((= (br-bid-level bid) 3) "for game")
                                (t "to invite game"))))
                 ((and (= plvl 2) (eq pst :clubs) (equal bid '(:bid 2 :diamonds)))
                  (format nil "Partner opened a strong 2♣ — bid 2♦ (waiting) to let partner describe their hand." ))
                 ((and (br-bid-p bid) (eq (br-bid-strain bid) pst) (member pst *br-suits*))
                  (format nil "Partner opened ~a and you have ~d HCP with ~d ~a — support partner by raising to ~a."
                          plbl hcp (br-suit-len hand pst) (br-suit-word pst) label))
                 ((and (br-bid-p bid) (member (br-bid-strain bid) '(:hearts :spades)))
                  (let ((s (br-bid-strain bid)))
                    (format nil "Partner opened ~a and you have ~d HCP with ~d ~a — bid ~a to show your major suit."
                            plbl hcp (br-suit-len hand s) (br-suit-word s) label)))
                 ((and (br-bid-p bid) (eq (br-bid-strain bid) :nt))
                  (format nil "Partner opened ~a and you have ~d HCP~:[~; balanced~] without a suit fit — respond ~a."
                          plbl hcp bal label))
                 (t
                  (let ((s (and (br-bid-p bid) (br-bid-strain bid))))
                    (format nil "Partner opened ~a and you have ~d HCP~@[ with ~d ~a~] — respond ~a."
                            plbl hcp (and s (member s *br-suits*) (br-suit-len hand s))
                            (and s (member s *br-suits*) (br-suit-word s)) label))))))
            ;; 3. Rebid after we have already bid
            (my-bids
             (let ((my-first (first my-bids))
                   (p-last (car (last p-bids))))
               (cond
                 ((eq bid :pass)
                  (format nil "With ~d HCP, the current contract (~a) is a good stopping spot — Pass."
                          hcp (br-bid-label (cdr lc))))
                 ((and (equal my-first '(:bid 1 :nt)) (equal p-last '(:bid 2 :clubs)))
                  (if (equal bid '(:bid 2 :diamonds))
                      "Partner asked for a 4-card major with 2♣ Stayman — bid 2♦ to show you have neither 4-card major."
                      (format nil "Partner asked for a 4-card major with 2♣ Stayman — show your 4+ card major (~a)." label)))
                 ((and (br-bid-p bid) (member (br-bid-strain bid) *br-suits*)
                       p-last (eq (br-bid-strain bid) (br-bid-strain p-last)))
                  (format nil "You have ~d HCP and ~d ~a to fit partner's ~a — raise to ~a."
                          hcp (br-suit-len hand (br-bid-strain bid))
                          (br-suit-word (br-bid-strain bid)) (br-bid-label p-last) label))
                 (t
                  (format nil "With ~d HCP, continue the auction with ~a." hcp label)))))
            ;; 4. Competitive bidding (opponents opened)
            (t
             (let ((opp-lbl (br-bid-label (cdr lc))))
               (cond
                 ((eq bid :pass)
                  (format nil "Opponents bid ~a and you have ~d HCP — safest choice here is Pass." opp-lbl hcp))
                 ((eq bid :double)
                  (if (<= (br-bid-level (cdr lc)) 2)
                      (format nil "Opponents bid ~a; you have ~d HCP with support for the unbid suits — make a takeout Double (X)." opp-lbl hcp)
                      (format nil "You have ~d HCP with strong trump honors against ~a — Double (X) for penalty." hcp opp-lbl)))
                 ((and (br-bid-p bid) (eq (br-bid-strain bid) :nt))
                  (format nil "Opponents bid ~a; you have ~d HCP balanced with a stopper — overcall ~a." opp-lbl hcp label))
                 ((br-bid-p bid)
                  (let ((s (br-bid-strain bid)))
                    (if (and p-bids (eq s (br-bid-strain (car (last p-bids)))))
                        (format nil "Partner overcalled ~a and you have ~d HCP with ~d ~a — raise to ~a."
                                (br-bid-label (car (last p-bids))) hcp (br-suit-len hand s) (br-suit-word s) label)
                        (format nil "Opponents bid ~a; you have ~d HCP and ~d ~a — overcall ~a."
                                opp-lbl hcp (br-suit-len hand s) (br-suit-word s) label))))
                 (t (format nil "Recommended call: ~a." label))))))))
    (list :bid bid :code (br-bid-code bid) :label label :reason reason)))

(defun br-ai-hint-card (hand trump-strain current-trick seat)
  "Return plist (:card CARD :code CODE :label LABEL :reason STRING) explaining why."
  (let* ((legal (br-legal-cards hand current-trick))
         (card (br-ai-choose-card hand trump-strain current-trick seat))
         (c-suit (br-card-suit card))
         (c-rank (br-card-rank card))
         (clbl (br-card-pretty card))
         (trump? (and trump-strain (not (eq trump-strain :nt))))
         (reason
          (cond
            ((null (cdr legal))
             (if (null (cdr hand))
                 (format nil "Play your final card (~a)." clbl)
                 (format nil "~a is your only legal card in ~a." clbl (br-suit-word c-suit))))
            ;; Leading a new trick
            ((null current-trick)
             (let* ((scards (sort (copy-list (br-suit-cards hand c-suit)) #'> :key #'br-card-rank))
                    (ranks (mapcar #'br-card-rank scards)))
               (cond
                 ((and (= c-rank 14) (member 13 ranks))
                  (format nil "Lead ~a from Ace-King to win the trick and keep the lead." clbl))
                 ((and (>= c-rank 11) (member (1- c-rank) ranks))
                  (format nil "Lead ~a — top of a touching honor sequence to drive out higher honors." clbl))
                 ((and trump? (not (eq c-suit trump-strain)) (= (length scards) 1))
                  (format nil "Lead your singleton ~a hoping to trump (ruff) a later round of ~a." clbl (br-suit-word c-suit)))
                 ((>= (length scards) 4)
                  (format nil "Lead ~a (4th-best from your ~d-card ~a suit) to develop tricks."
                          clbl (length scards) (br-suit-word c-suit)))
                 (t
                  (format nil "Lead ~a from your ~a suit." clbl (br-suit-word c-suit))))))
            ;; Following or discarding/ruffing
            (t
             (let* ((led-suit (br-card-suit (cdar current-trick)))
                    (pos (length current-trick))
                    (win-play (br-trick-winning-play current-trick trump-strain))
                    (win-seat (car win-play))
                    (win-card (cdr win-play))
                    (partner-winning? (eq win-seat (br-partner seat)))
                    (following? (eq c-suit led-suit))
                    (beats? (br-card-beats? card win-card led-suit trump-strain)))
               (cond
                 (following?
                  (cond
                    ((and (= pos 3) partner-winning?)
                     (format nil "Partner is already winning this trick — follow suit with your lowest ~a (~a)."
                             (br-suit-singular led-suit) clbl))
                    ((and (= pos 3) beats?)
                     (format nil "You play last — win the trick as cheaply as possible with ~a." clbl))
                    ((= pos 3)
                     (format nil "You cannot beat ~a — follow suit with your lowest ~a (~a)."
                             (br-card-pretty win-card) (br-suit-singular led-suit) clbl))
                    ((and (= pos 2) partner-winning?)
                     (format nil "Partner is already winning with ~a — conserve your high cards and play ~a."
                             (br-card-pretty win-card) clbl))
                    ((and (= pos 2) beats?)
                     (format nil "Third hand high — play ~a to try to win the trick for your side." clbl))
                    ((= pos 2)
                     (format nil "You cannot beat ~a — follow suit with your lowest ~a (~a)."
                             (br-card-pretty win-card) (br-suit-singular led-suit) clbl))
                    ((and (= pos 1) beats? (>= (br-card-rank win-card) 11))
                     (format nil "Cover an honor with an honor — play ~a over ~a." clbl (br-card-pretty win-card)))
                    (t
                     (format nil "Second hand low — follow suit with your lowest ~a (~a) and save higher cards."
                             (br-suit-singular led-suit) clbl))))
                 ;; Void in led suit
                 ((and trump? (eq c-suit trump-strain) beats?)
                  (format nil "You are void in ~a and opponents are winning — trump (ruff) with your lowest winning ~a (~a)."
                          (br-suit-word led-suit) (br-suit-singular trump-strain) clbl))
                 (partner-winning?
                  (format nil "Void in ~a while partner is winning — discard a low card (~a) from a weak suit."
                          (br-suit-word led-suit) clbl))
                 (t
                  (format nil "Void in ~a — discard your lowest unneeded card (~a)."
                          (br-suit-word led-suit) clbl))))))))
    (list :card card :code (br-card-code card) :label clbl :reason reason)))
