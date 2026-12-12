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

;;; A void in No-Trump is a hole: the opponents hold that suit and, once they get the
;;; lead, run it with nothing to stop them.  So on the paths below that would bid
;;; No-Trump without asking about shape, a hand with a void bids a suit instead.

(defvar *br-no-nt-with-void* t
  "When true, a hand with a void bids a suit where the bidding would otherwise reach
No-Trump without looking at shape.  The Hint binds it to nil to see what it changed.")

(defun br-void-suits (hand)
  "The suits HAND holds no cards in."
  (remove-if-not (lambda (s) (zerop (br-suit-len hand s))) *br-suits*))

(defun br-void-instead-of-nt (hand nt-bid &key shown prefer)
  "NT-BID, unless HAND is void in a suit partner has not shown (SHOWN, a list of
suits); then a suit bid in its place.  The suit is PREFER, or else HAND's longest
suit: a hand with a void always has five or more cards somewhere.  A major is bid at
game when NT-BID was a game bid, and anything else at the 3-level."
  (let ((void (and *br-no-nt-with-void*
                   (br-bid-p nt-bid)
                   (eq (br-bid-strain nt-bid) :nt)
                   (find-if (lambda (s) (not (member s shown))) (br-void-suits hand)))))
    (if (null void)
        nt-bid
        (let ((suit (or prefer (br-longest-suit hand))))
          (list :bid
                (if (and (>= (br-bid-level nt-bid) 3) (member suit '(:hearts :spades))) 4 3)
                suit)))))

(defparameter *br-default-conventions*
  '(:weak-twos t
    :takeout-neg-doubles t
    :rkcb-1430 nil
    :gerber nil)
  "Active bidding conventions plist (beginner-friendly SAYC defaults).")

(defun br-conv-on? (conv key)
  (getf (or conv *br-default-conventions*) key))

(defun br-ace-count (hand)
  (count 14 hand :key #'br-card-rank))

(defun br-keycard-count (hand trump-suit)
  (+ (br-ace-count hand)
     (if (and trump-suit (member (br-card trump-suit 13) hand :test #'equal)) 1 0)))

(defun br-rkcb-1430-reply (hand trump-suit)
  (let ((kc (br-keycard-count hand trump-suit))
        (has-q (and trump-suit (member (br-card trump-suit 12) hand :test #'equal))))
    (case kc
      ((1 4) '(:bid 5 :clubs))
      ((0 3) '(:bid 5 :diamonds))
      (2 (if has-q '(:bid 5 :spades) '(:bid 5 :hearts)))
      (t '(:bid 5 :clubs)))))

(defun br-gerber-reply (aces)
  (case (mod aces 4)
    (0 '(:bid 4 :diamonds))
    (1 '(:bid 4 :hearts))
    (2 '(:bid 4 :spades))
    (t '(:bid 4 :nt))))

(defun br-gerber-aces-from-bid (bid)
  (cond ((equal bid '(:bid 4 :diamonds)) 0)
        ((equal bid '(:bid 4 :hearts)) 1)
        ((equal bid '(:bid 4 :spades)) 2)
        ((equal bid '(:bid 4 :nt)) 3)
        (t nil)))

(defun br-blackwood-reply (aces)
  (case (mod aces 4)
    (0 '(:bid 5 :clubs))
    (1 '(:bid 5 :diamonds))
    (2 '(:bid 5 :hearts))
    (t '(:bid 5 :spades))))

(defun br-blackwood-aces-from-bid (bid)
  (cond ((equal bid '(:bid 5 :clubs)) 0)
        ((equal bid '(:bid 5 :diamonds)) 1)
        ((equal bid '(:bid 5 :hearts)) 2)
        ((equal bid '(:bid 5 :spades)) 3)
        (t nil)))

(defun br-agreed-suit (my-bids partner-bids)
  "Return the last suit strain bid by our partnership, or nil."
  (loop for b in (reverse (append my-bids partner-bids))
        for st = (and (br-bid-p b) (br-bid-strain b))
        when (member st *br-suits*) return st))

(defun br-safe-bid (dealer calls seat candidate)
  (if (and candidate (br-legal-bid? dealer calls seat candidate))
      candidate
      :pass))

(defun br-ai-opening-bid (hand &optional conv)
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
      ;; Weak 2-level opening in S, H, or D (when :weak-twos convention is enabled)
      ((and (br-conv-on? conv :weak-twos)
            (<= 5 hcp 10)
            (or (and (= ns 6) (>= (br-top-honors-count hand :spades) 2) (< nh 4))
                (and (= nh 6) (>= (br-top-honors-count hand :hearts) 2) (< ns 4))
                (and (= nd 6) (>= (br-top-honors-count hand :diamonds) 2) (< ns 4) (< nh 4))))
       (cond ((= ns 6) '(:bid 2 :spades))
             ((= nh 6) '(:bid 2 :hearts))
             (t '(:bid 2 :diamonds))))
      ((and (<= 5 hcp 10) (>= nc 7) (>= (br-top-honors-count hand :clubs) 2))
       '(:bid 3 :clubs))
      (t :pass))))

(defun br-ai-respond (hand p-bid &optional conv)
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
      ;; Responding to 1NT (15-17): Jacoby Transfers + Stayman + NT raises
      ((and (= plvl 1) (eq pst :nt))
       (cond ((and (>= ns 5) (>= ns nh)) '(:bid 2 :hearts))   ; Jacoby Transfer -> 2S
             ((>= nh 5) '(:bid 2 :diamonds))                 ; Jacoby Transfer -> 2H
             ((and (br-conv-on? conv :gerber) (>= hcp 16)) '(:bid 4 :clubs))
             ((>= hcp 18) '(:bid 6 :nt))
             ((>= hcp 16) '(:bid 4 :nt))
             ((>= hcp 10)
              (if (or (>= ns 4) (>= nh 4)) '(:bid 2 :clubs) (br-void-instead-of-nt hand '(:bid 3 :nt))))
             ((>= hcp 8)
              (if (or (>= ns 4) (>= nh 4)) '(:bid 2 :clubs) (br-void-instead-of-nt hand '(:bid 2 :nt))))
             (t :pass)))
      ;; Responding to 2NT (20-21)
      ((and (= plvl 2) (eq pst :nt))
       (cond ((and (br-conv-on? conv :gerber) (>= hcp 12)) '(:bid 4 :clubs))
             ((>= hcp 13) '(:bid 6 :nt))
             ((>= hcp 5)
              (cond ((>= ns 5) '(:bid 4 :spades))
                    ((>= nh 5) '(:bid 4 :hearts))
                    (t (br-void-instead-of-nt hand '(:bid 3 :nt)))))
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

(defun br-ai-rebid (hand my-bids partner-bids last-contract &optional conv)
  (let* ((hcp (br-hand-hcp hand))
         (tp (+ hcp (br-length-pts hand)))
         (my-first (first my-bids))
         (p-last (car (last partner-bids)))
         (cur-bid (cdr last-contract))
         (cur-lvl (br-bid-level cur-bid))
         (cur-st (br-bid-strain cur-bid))
         (own-contract? (member cur-bid (append my-bids partner-bids) :test #'equal)))
    (cond
      ;; Answering partner's Gerber 4C over 1NT/2NT
      ((and (br-conv-on? conv :gerber)
            (equal p-last '(:bid 4 :clubs))
            (member my-first '((:bid 1 :nt) (:bid 2 :nt)) :test #'equal))
       (br-gerber-reply (br-ace-count hand)))
      ;; Continuing after we asked Gerber 4C and partner replied 4D/4H/4S/4NT
      ((and (br-conv-on? conv :gerber)
            (equal (car (last my-bids)) '(:bid 4 :clubs))
            p-last
            (br-gerber-aces-from-bid p-last))
       (let* ((p-aces (br-gerber-aces-from-bid p-last))
              (my-aces (br-ace-count hand))
              (total-aces (if (and (= p-aces 0) (= my-aces 0)) 4 (+ p-aces my-aces))))
         (cond ((and (>= total-aces 4) (>= hcp 18)) '(:bid 7 :nt))
               ((>= total-aces 3) '(:bid 6 :nt))
               (t '(:bid 4 :nt)))))
      ;; Answering partner's Blackwood / RKCB 1430 4NT (when our side already bid a suit)
      ((and (equal p-last '(:bid 4 :nt))
            (br-agreed-suit my-bids partner-bids))
       (if (br-conv-on? conv :rkcb-1430)
           (br-rkcb-1430-reply hand (br-agreed-suit my-bids partner-bids))
           (br-blackwood-reply (br-ace-count hand))))
      ;; Continuing after we asked Blackwood 4NT and partner answered 5C/5D/5H/5S
      ((and (equal (car (last my-bids)) '(:bid 4 :nt))
            p-last
            (br-blackwood-aces-from-bid p-last))
       (let* ((p-aces (br-blackwood-aces-from-bid p-last))
              (my-aces (br-ace-count hand))
              (total-aces (if (and (= p-aces 0) (= my-aces 0)) 4 (+ p-aces my-aces)))
              (suit (or (br-agreed-suit my-bids partner-bids) :nt)))
         (cond ((and (>= total-aces 4) (>= hcp 18)) (list :bid 7 suit))
               ((>= total-aces 3) (list :bid 6 suit))
               ((member suit *br-suits*) (list :bid 5 suit))
               (t :pass))))
      ;; Quantitative 4NT over 1NT -> accept 6NT with 17 HCP
      ((and (equal my-first '(:bid 1 :nt)) (equal p-last '(:bid 4 :nt)))
       (if (>= hcp 17) '(:bid 6 :nt) :pass))
      ;; Slam try via Blackwood 4NT when partner jumped to game/3M and we hold powerhouse values
      ((and own-contract?
            (member cur-st '(:hearts :spades))
            (<= cur-lvl 4)
            (not (member '(:bid 4 :nt) my-bids :test #'equal))
            (>= tp 19)
            (>= (br-suit-len hand cur-st) 3)
            p-last
            (or (>= (br-bid-level p-last) 3)
                (and (= (br-bid-level p-last) 2) (not (equal my-first '(:bid 1 :nt))))))
       '(:bid 4 :nt))
      ;; Already at game or higher: pass unless slam values handled above
      ((and own-contract?
            (or (and (eq cur-st :nt) (>= cur-lvl 3))
                (and (member cur-st '(:hearts :spades)) (>= cur-lvl 4))
                (>= cur-lvl 5)))
       :pass)
      ;; Opener accepting Jacoby Transfer (1NT - 2D -> 2H, 1NT - 2H -> 2S)
      ((and (equal my-first '(:bid 1 :nt)) (equal p-last '(:bid 2 :diamonds)) (= (length my-bids) 1))
       '(:bid 2 :hearts))
      ((and (equal my-first '(:bid 1 :nt)) (equal p-last '(:bid 2 :hearts)) (= (length my-bids) 1))
       '(:bid 2 :spades))
      ;; Responder follow-up after Jacoby Transfer was accepted
      ((and (= (length my-bids) 1)
            (equal (first partner-bids) '(:bid 1 :nt))
            (or (and (equal my-first '(:bid 2 :diamonds)) (equal p-last '(:bid 2 :hearts)))
                (and (equal my-first '(:bid 2 :hearts)) (equal p-last '(:bid 2 :spades)))))
       (let* ((suit (br-bid-strain p-last))
              (len (br-suit-len hand suit)))
         (cond ((>= hcp 16) '(:bid 4 :nt))
               ((>= hcp 10) (if (>= len 6) (list :bid 4 suit) (br-void-instead-of-nt hand '(:bid 3 :nt) :prefer suit)))
               ((>= hcp 8) (if (>= len 6) (list :bid 3 suit) (br-void-instead-of-nt hand '(:bid 2 :nt) :prefer suit)))
               (t :pass))))
      ;; Opener follow-up after responder's 2NT/3NT following a Jacoby Transfer
      ((and (equal my-first '(:bid 1 :nt))
            (= (length my-bids) 2)
            (member (br-bid-strain (second my-bids)) '(:hearts :spades))
            (member p-last '((:bid 2 :nt) (:bid 3 :nt)) :test #'equal))
       (let ((suit (br-bid-strain (second my-bids))))
         (cond ((equal p-last '(:bid 3 :nt))
                (if (>= (br-suit-len hand suit) 3) (list :bid 4 suit) :pass))
               ((>= hcp 16)
                (if (>= (br-suit-len hand suit) 3) (list :bid 4 suit) '(:bid 3 :nt)))
               (t (if (>= (br-suit-len hand suit) 3) (list :bid 3 suit) :pass)))))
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
       (let* ((pst (br-bid-strain p-last))
              (shown (and (member pst '(:hearts :spades)) (list pst))))
         (cond ((and (member pst '(:hearts :spades)) (>= (br-suit-len hand pst) 4))
                (if (>= hcp 10) (list :bid 4 pst) (list :bid 3 pst)))
               ((>= hcp 10) (br-void-instead-of-nt hand '(:bid 3 :nt) :shown shown))
               (t (br-void-instead-of-nt hand '(:bid 2 :nt) :shown shown)))))
      ;; Strong 2C opener rebid
      ((equal my-first '(:bid 2 :clubs))
       (let ((s (br-longest-suit hand)))
         (cond ((and (br-balanced-p hand) (>= hcp 22)) '(:bid 2 :nt))
               ((>= (br-suit-len hand s) 5) (list :bid (if (member s '(:hearts :spades)) 2 3) s))
               (t '(:bid 2 :nt)))))
      ;; Partner invited with 2NT or 3M
      ((and p-last (equal p-last '(:bid 2 :nt)))
       (if (>= hcp 15)
           (br-void-instead-of-nt hand '(:bid 3 :nt)
                                  :shown (remove-if-not (lambda (s) (member s *br-suits*))
                                                        (mapcar #'br-bid-strain partner-bids)))
           :pass))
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

(defun br-ai-compete (hand dealer calls seat last-contract doubled &optional conv)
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
      ;; Negative Double when partner opened 1-level and RHO overcalled (6+ HCP, 4+ unbid major)
      ((and (br-conv-on? conv :takeout-neg-doubles)
            partner-bids
            (null doubled)
            (not (eq (br-side (car last-contract)) my-side))
            (= (br-bid-level (first partner-bids)) 1)
            (<= opp-lvl 2)
            (>= hcp (if (= opp-lvl 1) 6 8))
            (some (lambda (m)
                    (and (not (eq m opp-st))
                         (not (eq m (br-bid-strain (first partner-bids))))
                         (>= (br-suit-len hand m) 4)))
                  '(:hearts :spades)))
       :double)
      ;; Support partner's opening/overcall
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
               ;; Takeout double (when :takeout-neg-doubles is enabled)
               ((and (br-conv-on? conv :takeout-neg-doubles)
                     (null doubled)
                     (>= hcp 12)
                     (member opp-st *br-suits*)
                     (<= (br-suit-len hand opp-st) 2)
                     (every (lambda (s) (>= (br-suit-len hand s) 3)) candidates))
                :double)
               (t :pass))))
      (t :pass))))

(defun br-ai-choose-bid (hand dealer calls seat &optional conv)
  "Choose a legal SAYC-inspired bid for SEAT under active CONVENTIONS."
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
            ((null lc) (br-ai-opening-bid hand conv))
            ((and (null my-bids) p-bids (null opp-bids))
             (br-ai-respond hand (car (last p-bids)) conv))
            ((and my-bids (null opp-bids))
             (br-ai-rebid hand my-bids p-bids lc conv))
            ((and my-bids (eq (br-side (car lc)) (br-side seat)))
             (br-ai-rebid hand my-bids p-bids lc conv))
            (t (br-ai-compete hand dealer calls seat lc dbl conv)))))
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

(defun br-ai-choose-card-fast (hand trump-strain current-trick seat &optional declarer)
  "Fast heuristic card play policy used directly and inside Monte Carlo rollouts."
  (let ((legal (br-legal-cards hand current-trick)))
    (when (null (cdr legal))
      (return-from br-ai-choose-card-fast (first legal)))
    (when (null current-trick)
      ;; Declarer/dummy trump-draw preference when holding strong trumps
      (when (and declarer (eq (br-side seat) (br-side declarer))
                 trump-strain (not (eq trump-strain :nt)))
        (let ((trumps (br-suit-cards legal trump-strain)))
          (when (and (>= (length trumps) 3)
                     (>= (br-card-rank (br-highest-card trumps)) 13))
            (return-from br-ai-choose-card-fast (br-highest-card trumps)))))
      (return-from br-ai-choose-card-fast (br-choose-lead legal trump-strain)))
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

(defun br-dedup-candidates (legal)
  "Collapse touching-rank equivalents in the same suit (keeping lowest of each sequence)."
  (let ((out nil))
    (dolist (s *br-suits* (nreverse out))
      (let ((sc (sort (copy-list (br-suit-cards legal s)) #'< :key #'br-card-rank))
            (prev-rank nil))
        (dolist (c sc)
          (let ((r (br-card-rank c)))
            (unless (and prev-rank (= r (1+ prev-rank)))
              (push c out))
            (setf prev-rank r)))))))

(defun br-observed-voids (completed-tricks current-trick)
  "Return list of (seat . suit) pairs observed void during play."
  (let ((voids nil))
    (flet ((scan (plays)
             (when plays
               (let ((led (br-card-suit (cdar plays))))
                 (dolist (p (rest plays))
                   (unless (eq (br-card-suit (cdr p)) led)
                     (pushnew (cons (car p) led) voids :test #'equal)))))))
      (dolist (tr completed-tricks) (scan (getf tr :plays)))
      (scan current-trick))
    voids))

(defun br-shuffle-list (lst rs)
  (let ((v (coerce lst 'vector)))
    (loop for i from (1- (length v)) downto 1 do
          (let ((j (random (1+ i) rs)))
            (rotatef (svref v i) (svref v j))))
    (coerce v 'list)))

(defun br-sample-deal (seat hand dummy-seat dummy-hand completed-tricks current-trick rs)
  "Sample a plausible 4-hand remaining deal consistent with played cards, known hands, and observed voids."
  (let ((played nil)
        (played-counts (list (cons :north 0) (cons :east 0) (cons :south 0) (cons :west 0)))
        (voids (br-observed-voids completed-tricks current-trick)))
    (dolist (tr completed-tricks)
      (dolist (p (getf tr :plays))
        (push (cdr p) played)
        (incf (cdr (assoc (car p) played-counts)))))
    (dolist (p current-trick)
      (push (cdr p) played)
      (incf (cdr (assoc (car p) played-counts))))
    (let* ((known-dummy? (and dummy-seat dummy-hand (not (eq dummy-seat seat))))
           (known (append played hand (when known-dummy? dummy-hand)))
           (pool (remove-if (lambda (c) (member c known :test #'equal)) (br-make-deck)))
           (unknown-seats (remove-if (lambda (s) (or (eq s seat) (and known-dummy? (eq s dummy-seat))))
                                     *br-seats*))
           (needs (mapcar (lambda (s) (cons s (max 0 (- 13 (cdr (assoc s played-counts))))))
                          unknown-seats))
           (buckets (mapcar (lambda (s) (cons s nil)) unknown-seats))
           (shuffled (br-shuffle-list pool rs)))
      ;; Greedy void-respecting assignment with fallback
      (dolist (c shuffled)
        (let* ((cs (br-card-suit c))
               (target (or (find-if (lambda (s)
                                      (and (< (length (cdr (assoc s buckets))) (cdr (assoc s needs)))
                                           (not (member (cons s cs) voids :test #'equal))))
                                    unknown-seats)
                           (find-if (lambda (s)
                                      (< (length (cdr (assoc s buckets))) (cdr (assoc s needs))))
                                    unknown-seats))))
          (when target
            (push c (cdr (assoc target buckets))))))
      (mapcar (lambda (s)
                (cons s (cond ((eq s seat) (copy-list hand))
                              ((and known-dummy? (eq s dummy-seat)) (copy-list dummy-hand))
                              (t (cdr (assoc s buckets))))))
              *br-seats*))))

(defun br-rollout-tricks (hands trump-strain current-trick seat first-card declarer max-tricks)
  "Play FIRST-CARD for SEAT then roll out up to MAX-TRICKS tricks; return tricks won by SEAT's side."
  (let* ((my-side (br-side seat))
         (rem (mapcar (lambda (kv) (cons (car kv) (copy-list (cdr kv)))) hands))
         (cell0 (assoc seat rem))
         (plays (append current-trick (list (cons seat first-card))))
         (cur-seat (br-next-seat seat))
         (won 0)
         (tricks-left max-tricks))
    (setf (cdr cell0) (remove first-card (cdr cell0) :test #'equal :count 1))
    (loop while (plusp tricks-left) do
          (loop while (< (length plays) 4) do
                (let* ((cell (assoc cur-seat rem))
                       (h (cdr cell)))
                  (when (null h) (return-from br-rollout-tricks won))
                  (let ((c (br-ai-choose-card-fast h trump-strain plays cur-seat declarer)))
                    (setf (cdr cell) (remove c h :test #'equal :count 1))
                    (setf plays (append plays (list (cons cur-seat c))))
                    (setf cur-seat (br-next-seat cur-seat)))))
          (let ((w (br-trick-winner plays trump-strain)))
            (when (eq (br-side w) my-side) (incf won))
            (setf cur-seat w plays nil)
            (decf tricks-left)
            (when (null (cdr (assoc cur-seat rem))) (return))))
    won))

(defun br-ai-choose-card (hand trump-strain current-trick seat
                          &key dummy-hand completed-tricks declarer (samples 8) (budget-ms 45))
  "Choose a smart, 100% legal card for SEAT using heuristic + fast bounded Monte Carlo lookahead."
  (let ((legal (br-legal-cards hand current-trick)))
    (when (null (cdr legal))
      (return-from br-ai-choose-card (first legal)))
    (let* ((fast-pick (br-ai-choose-card-fast hand trump-strain current-trick seat declarer))
           (cands (br-dedup-candidates legal)))
      (when (or (null (cdr cands))
                (and (null dummy-hand) (null completed-tricks) (null declarer)))
        (return-from br-ai-choose-card fast-pick))
      (unless (member fast-pick cands :test #'equal)
        (push fast-pick cands))
      ;; Cap candidates to keep latency strictly under budget-ms
      (when (> (length cands) 6)
        (setf cands (cons fast-pick (subseq (remove fast-pick cands :test #'equal) 0 5))))
      (let* ((dummy-seat (when declarer (br-partner declarer)))
             (scores (make-array (length cands) :initial-element 0.0))
             (rs (make-random-state nil))
             (deadline (+ (get-internal-real-time)
                          (floor (* budget-ms internal-time-units-per-second) 1000)))
             (depth (min 4 (length hand)))
             (done 0))
        (dotimes (s samples)
          (declare (ignorable s))
          (when (and (> done 0) (>= (get-internal-real-time) deadline)) (return))
          (let ((deal (br-sample-deal seat hand dummy-seat dummy-hand completed-tricks current-trick rs)))
            (loop for c in cands for idx from 0 do
                  (incf (aref scores idx)
                        (br-rollout-tricks deal trump-strain current-trick seat c declarer depth))))
          (incf done))
        (let ((best fast-pick)
              (best-val -1.0))
          (loop for c in cands for idx from 0 do
                (let* ((avg (if (plusp done) (/ (aref scores idx) (float done)) 0.0))
                       ;; Small tie-breaker favoring fast heuristic and conserving higher spot cards
                       (bonus (+ (if (equal c fast-pick) 0.08 0.0)
                                 (* -0.001 (br-card-rank c))))
                       (val (+ avg bonus)))
                  (when (> val best-val)
                    (setf best c best-val val))))
          best)))))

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
                   (dummy-seat (br-partner declarer))
                   (dummy-h (when (or tricks plays) (cdr (assoc dummy-seat rem-hands))))
                   (card (br-ai-choose-card hand strain plays seat
                                            :dummy-hand dummy-h
                                            :completed-tricks (reverse tricks)
                                            :declarer declarer
                                            :samples 4 :budget-ms 15))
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

(defun br-ai-hint-bid (hand dealer calls seat &optional conv)
  "Return plist (:bid BID :code CODE :label LABEL :reason STRING) explaining why."
  (let* ((bid (br-ai-choose-bid hand dealer calls seat conv))
         ;; what the bidding would say with no thought for a void
         (plain (let ((*br-no-nt-with-void* nil)) (br-ai-choose-bid hand dealer calls seat conv)))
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
            ;; 0. A void turned No-Trump into a suit bid
            ((and (br-bid-p plain) (eq (br-bid-strain plain) :nt)
                  (br-bid-p bid) (member (br-bid-strain bid) *br-suits*))
             (let* ((p-suits (remove-if-not (lambda (s) (member s *br-suits*)) (mapcar #'br-bid-strain p-bids)))
                    (voids (or (remove-if (lambda (s) (member s p-suits)) (br-void-suits hand))
                               (br-void-suits hand)))
                    (s (br-bid-strain bid)))
               (format nil "With ~d HCP you might bid ~a, but you're void in ~{~a~^ and ~}: in No-Trump the opponents could run them, so bid your suit — ~a with your ~d ~a."
                       hcp (br-bid-label plain) (mapcar #'br-suit-word voids)
                       label (br-suit-len hand s) (br-suit-word s))))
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
                 ((and (= plvl 1) (eq pst :nt) (equal bid '(:bid 2 :diamonds)))
                  (format nil "Partner opened 1NT and you have ~d hearts — bid 2♦ (Jacoby Transfer) to ask partner to bid 2♥." (br-suit-len hand :hearts)))
                 ((and (= plvl 1) (eq pst :nt) (equal bid '(:bid 2 :hearts)))
                  (format nil "Partner opened 1NT and you have ~d spades — bid 2♥ (Jacoby Transfer) to ask partner to bid 2♠." (br-suit-len hand :spades)))
                 ((and (br-conv-on? conv :gerber) (member plvl '(1 2)) (eq pst :nt) (equal bid '(:bid 4 :clubs)))
                  (format nil "Partner opened ~a and you have ~d HCP — bid 4♣ (Gerber) to ask partner for Aces." plbl hcp))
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
                 ((and (br-conv-on? conv :gerber) (equal p-last '(:bid 4 :clubs))
                       (member my-first '((:bid 1 :nt) (:bid 2 :nt)) :test #'equal))
                  (format nil "Partner asked for Aces with Gerber 4♣ — you hold ~d Ace~:p, so reply ~a." (br-ace-count hand) label))
                 ((and (equal p-last '(:bid 4 :nt)) (br-agreed-suit my-bids p-bids))
                  (if (br-conv-on? conv :rkcb-1430)
                      (format nil "Partner asked for keycards (RKCB 1430) — you hold ~d keycard~:p, so reply ~a."
                              (br-keycard-count hand (br-agreed-suit my-bids p-bids)) label)
                      (format nil "Partner asked for Aces with Blackwood 4NT — you hold ~d Ace~:p, so reply ~a." (br-ace-count hand) label)))
                 ((equal bid '(:bid 4 :nt))
                  (format nil "With ~d HCP and a strong fit, bid 4NT (Blackwood) to ask partner how many Aces they hold." hcp))
                 ((and (equal my-first '(:bid 1 :nt)) (equal p-last '(:bid 2 :diamonds)) (equal bid '(:bid 2 :hearts)))
                  "Partner bid 2♦ (Jacoby Transfer to hearts) — complete the transfer by bidding 2♥.")
                 ((and (equal my-first '(:bid 1 :nt)) (equal p-last '(:bid 2 :hearts)) (equal bid '(:bid 2 :spades)))
                  "Partner bid 2♥ (Jacoby Transfer to spades) — complete the transfer by bidding 2♠.")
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
                  (cond ((and p-bids (<= (br-bid-level (cdr lc)) 2))
                         (format nil "Partner opened and opponents overcalled ~a; you have ~d HCP with a 4+ card unbid major — make a Negative Double (X)." opp-lbl hcp))
                        ((<= (br-bid-level (cdr lc)) 2)
                         (format nil "Opponents bid ~a; you have ~d HCP with support for the unbid suits — make a takeout Double (X)." opp-lbl hcp))
                        (t (format nil "You have ~d HCP with strong trump honors against ~a — Double (X) for penalty." hcp opp-lbl))))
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

(defun br-explain-bid (calls index &optional conv)
  "Return a crisp 1-line plain-English SAYC meaning for call INDEX in chronological CALLS."
  (let* ((entry (nth index calls))
         (seat (car entry))
         (bid (cdr entry))
         (prior (subseq calls 0 index))
         (partner (br-partner seat))
         (side (br-side seat))
         (prior-contracts (remove-if-not (lambda (e) (br-bid-p (cdr e))) prior))
         (my-prior (loop for e in prior when (and (eq (car e) seat) (br-bid-p (cdr e))) collect (cdr e)))
         (p-prior (loop for e in prior when (and (eq (car e) partner) (br-bid-p (cdr e))) collect (cdr e)))
         (opp-prior (loop for e in prior when (and (not (eq (br-side (car e)) side)) (br-bid-p (cdr e))) collect (cdr e)))
         (last-c (car (last prior-contracts)))
         (p-first (first p-prior))
         (p-last (car (last p-prior)))
         (my-first (first my-prior))
         (lbl (br-bid-label bid)))
    (cond
      ((eq bid :pass)
       (cond ((null prior-contracts) "Pass: fewer than 13 points (no opening bid)")
             ((and last-c (eq (br-side (car last-c)) side))
              (format nil "Pass: content with partnership's ~a contract" (br-bid-label (cdr last-c))))
             (t "Pass: no further action")))
      ((eq bid :double)
       (cond ((and (br-conv-on? conv :takeout-neg-doubles)
                   p-prior (null my-prior) last-c (<= (br-bid-level (cdr last-c)) 2))
              "Negative Double: 6+ HCP showing 4+ cards in the unbid major(s) after opponents' overcall")
             ((and last-c (<= (br-bid-level (cdr last-c)) 2) (null my-prior))
              (format nil "Takeout Double: 12+ HCP, short in ~a, support for unbid suits"
                      (br-suit-word (br-bid-strain (cdr last-c)))))
             (t (format nil "Penalty Double: strong defense expecting to defeat ~a"
                        (if last-c (br-bid-label (cdr last-c)) "the contract")))))
      ((eq bid :redouble)
       "Redouble: strong confidence in making the doubled contract")
      ;; Opening bids (first non-pass bid of the auction)
      ((null prior-contracts)
       (let ((lvl (br-bid-level bid)) (st (br-bid-strain bid)))
         (cond ((and (= lvl 1) (eq st :nt)) "Opening 1NT: 15–17 HCP, balanced")
               ((and (= lvl 2) (eq st :nt)) "Opening 2NT: 20–21 HCP, balanced")
               ((and (= lvl 2) (eq st :clubs)) "Opening 2♣: strong artificial forcing (22+ HCP)")
               ((and (= lvl 1) (member st '(:hearts :spades)))
                (format nil "Opening ~a: 13+ pts, 5+ ~a" lbl (br-suit-word st)))
               ((= lvl 1)
                (format nil "Opening ~a: 13+ pts, better minor (3+ ~a)" lbl (br-suit-word st)))
               ((= lvl 2)
                (format nil "Weak ~a: 5–10 HCP, 6-card ~a suit (preemptive)" lbl (br-suit-word st)))
               ((>= lvl 3)
                (format nil "Preempt ~a: 5–10 HCP, long ~a suit" lbl (br-suit-word st)))
               (t (format nil "Opening ~a" lbl)))))
      ;; Gerber 4C over 1NT/2NT & responses
      ((and (br-conv-on? conv :gerber)
            (equal bid '(:bid 4 :clubs))
            (member p-first '((:bid 1 :nt) (:bid 2 :nt)) :test #'equal))
       "Gerber 4♣: asking partner how many Aces they hold over No-Trump")
      ((and (br-conv-on? conv :gerber)
            (equal p-last '(:bid 4 :clubs))
            (member my-first '((:bid 1 :nt) (:bid 2 :nt)) :test #'equal)
            (br-gerber-aces-from-bid bid))
       (let ((a (br-gerber-aces-from-bid bid)))
         (if (= a 0) "Gerber reply: 0 or 4 Aces" (format nil "Gerber reply: ~d Ace~:p" a))))
      ;; Blackwood / RKCB 1430 4NT & responses
      ((and (equal bid '(:bid 4 :nt)) (br-agreed-suit my-prior p-prior))
       (if (br-conv-on? conv :rkcb-1430)
           "RKCB 1430 (4NT): asking partner for keycards (4 Aces + King of trumps)"
           "Blackwood 4NT: asking partner how many Aces they hold"))
      ((and (equal p-last '(:bid 4 :nt)) (br-agreed-suit my-prior p-prior) (br-blackwood-aces-from-bid bid))
       (if (br-conv-on? conv :rkcb-1430)
           (cond ((equal bid '(:bid 5 :clubs)) "RKCB 1430 reply: 1 or 4 keycards")
                 ((equal bid '(:bid 5 :diamonds)) "RKCB 1430 reply: 0 or 3 keycards")
                 ((equal bid '(:bid 5 :hearts)) "RKCB 1430 reply: 2 keycards without Trump Queen")
                 (t "RKCB 1430 reply: 2 keycards with Trump Queen"))
           (let ((a (br-blackwood-aces-from-bid bid)))
             (if (= a 0)
                 "Blackwood reply: 0 or 4 Aces"
                 (format nil "Blackwood reply: ~d Ace~:p" a)))))
      ;; Responses directly over partner's 1NT
      ((and (null my-prior) (equal p-first '(:bid 1 :nt)) (null opp-prior))
       (cond ((equal bid '(:bid 2 :clubs)) "Stayman: 8+ HCP, asks partner for a 4-card major")
             ((equal bid '(:bid 2 :diamonds)) "Jacoby Transfer: shows 5+ hearts, asks partner to bid 2♥")
             ((equal bid '(:bid 2 :hearts)) "Jacoby Transfer: shows 5+ spades, asks partner to bid 2♠")
             ((equal bid '(:bid 2 :nt)) "Invitational 2NT: 8–9 HCP, balanced")
             ((equal bid '(:bid 3 :nt)) "Game 3NT: 10–15 HCP, balanced")
             ((equal bid '(:bid 4 :nt)) "Quantitative 4NT: 16–17 HCP, inviting 6NT")
             ((equal bid '(:bid 6 :nt)) "Small slam 6NT: 18+ HCP, balanced")
             (t (format nil "Response ~a over 1NT" lbl))))
      ;; Opener's Stayman / Jacoby Transfer completions
      ((and (equal my-first '(:bid 1 :nt)) (= (length my-prior) 1) (equal p-last '(:bid 2 :diamonds)) (equal bid '(:bid 2 :hearts)))
       "Transfer acceptance: completing partner's Jacoby Transfer to hearts")
      ((and (equal my-first '(:bid 1 :nt)) (= (length my-prior) 1) (equal p-last '(:bid 2 :hearts)) (equal bid '(:bid 2 :spades)))
       "Transfer acceptance: completing partner's Jacoby Transfer to spades")
      ((and (equal my-first '(:bid 1 :nt)) (= (length my-prior) 1) (equal p-last '(:bid 2 :clubs)))
       (cond ((equal bid '(:bid 2 :diamonds)) "Stayman reply: denies a 4-card major")
             ((equal bid '(:bid 2 :hearts)) "Stayman reply: shows 4+ hearts")
             ((equal bid '(:bid 2 :spades)) "Stayman reply: shows 4+ spades")
             (t (format nil "Rebid ~a" lbl))))
      ;; Responses to partner's suit opening
      ((and (null my-prior) p-first (null opp-prior))
       (let ((lvl (br-bid-level bid)) (st (br-bid-strain bid)) (pst (br-bid-strain p-first)))
         (cond ((and (equal p-first '(:bid 2 :clubs)) (equal bid '(:bid 2 :diamonds)))
                "Waiting 2♦: artificial response to strong 2♣")
               ((eq st pst)
                (cond ((= lvl 2) (format nil "Simple raise: 6–9 pts with support for ~a" (br-suit-word st)))
                      ((= lvl 3) (format nil "Limit raise: 10–12 pts with support for ~a (invitational)" (br-suit-word st)))
                      ((>= lvl 4) (format nil "Game raise: 13+ pts with support for ~a" (br-suit-word st)))
                      (t (format nil "Raise to ~a" lbl))))
               ((eq st :nt)
                (cond ((= lvl 1) "1NT response: 6–9 HCP, no fit or biddable 1-level major")
                      ((= lvl 2) "Invitational 2NT: 10–12 HCP, balanced")
                      ((= lvl 3) "Game 3NT: 13–15 HCP, balanced")
                      (t (format nil "No-trump response ~a" lbl))))
               ((= lvl 1)
                (format nil "New suit ~a: 6+ HCP, 4+ ~a (forcing one round)" lbl (br-suit-word st)))
               (t (format nil "New suit ~a: 10+ HCP, 4+ ~a" lbl (br-suit-word st))))))
      ;; Competitive overcalls
      ((and (null my-prior) (null p-prior) opp-prior)
       (let ((st (br-bid-strain bid)))
         (if (eq st :nt)
             "1NT overcall: 15–18 HCP, balanced, with a stopper in opponents' suit"
             (format nil "Overcall ~a: 8–16 HCP, good 5+ card ~a suit" lbl (br-suit-word st)))))
      ;; Slam / Game / Rebid general descriptions
      ((>= (br-bid-level bid) 6)
       (format nil "Slam bid ~a: expecting ~d+ tricks" lbl (+ 6 (br-bid-level bid))))
      ((or (equal bid '(:bid 3 :nt)) (equal bid '(:bid 4 :hearts)) (equal bid '(:bid 4 :spades)))
       (format nil "Game bid ~a: aiming for game bonus" lbl))
      (t (format nil "Continuation ~a" lbl)))))

(defun br-ai-hint-card (hand trump-strain current-trick seat &key dummy-hand completed-tricks declarer)
  "Return plist (:card CARD :code CODE :label LABEL :reason STRING) explaining why."
  (let* ((legal (br-legal-cards hand current-trick))
         (card (br-ai-choose-card hand trump-strain current-trick seat
                                  :dummy-hand dummy-hand
                                  :completed-tricks completed-tricks
                                  :declarer declarer))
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

;;; ---------------- Time-Bounded Double-Dummy Analyzer ----------------

(defun br-dd-equivalent-prune (legal all-hands &optional current-trick)
  "Prune cards that are strictly equivalent given the cards still in ALL-HANDS and the
cards already played to CURRENT-TRICK (a list of (seat . card)): a card on the table
still separates two ranks, so A and 6 are not equivalent over a played 8."
  (let ((present (make-array 52 :initial-element nil)))
    (flet ((mark (c)
             (setf (aref present (+ (* (position (br-card-suit c) *br-suits*) 13) (- (br-card-rank c) 2))) t)))
      (dolist (kv all-hands) (mapc #'mark (cdr kv)))
      (dolist (p current-trick) (mark (cdr p))))
    (let ((out nil))
      (dolist (s *br-suits* (nreverse out))
        (let* ((si (* (position s *br-suits*) 13))
               (sc (sort (copy-list (br-suit-cards legal s)) #'> :key #'br-card-rank))
               (prev-r nil))
          (dolist (c sc)
            (let ((r (br-card-rank c)))
              (unless (and prev-r
                           (loop for mid from (1+ r) below prev-r
                                 never (aref present (+ si (- mid 2)))))
                (push c out))
              (setf prev-r r))))))))

(defun br-dd-order-moves (moves current-trick trump-strain)
  (if (null current-trick)
      (sort (copy-list moves) #'> :key #'br-card-rank)
      (let* ((led-suit (br-card-suit (cdar current-trick)))
             (win-card (cdr (br-trick-winning-play current-trick trump-strain)))
             (winners nil) (losers nil))
        (dolist (c moves)
          (if (br-card-beats? c win-card led-suit trump-strain)
              (push c winners)
              (push c losers)))
        (append (sort winners #'< :key #'br-card-rank)
                (sort losers #'< :key #'br-card-rank)))))

(defun br-dd-rollout-full (hands declarer strain)
  "Fast full-visibility double-dummy rollout from trick 1 to end; returns tricks won by declarer's side."
  (let* ((dec-side (br-side declarer))
         (rem (mapcar (lambda (kv) (cons (car kv) (copy-list (cdr kv)))) hands))
         (leader (br-next-seat declarer))
         (won 0)
         (n-tricks (length (cdr (assoc declarer rem)))))
    (loop repeat n-tricks do
          (let ((plays nil)
                (seat leader))
            (loop repeat 4 do
                  (let* ((cell (assoc seat rem))
                         (h (cdr cell))
                         (c (br-ai-choose-card-fast h strain plays seat declarer)))
                    (setf (cdr cell) (remove c h :test #'equal :count 1))
                    (setf plays (append plays (list (cons seat c))))
                    (setf seat (br-next-seat seat))))
            (let ((w (br-trick-winner plays strain)))
              (when (eq (br-side w) dec-side) (incf won))
              (setf leader w))))
    won))

(defun br-dd-solve (hands declarer strain &key (budget-ms 90) leader current-trick)
  "Strictly time-bounded alpha-beta Double-Dummy solver with equivalent-card pruning and
transposition table. Returns plist (:tricks N :exact? BOOL :nodes K :elapsed-ms MS):
the tricks declarer's side takes from here with best play by all four hands.
By default from the opening lead; LEADER is the seat to play next and CURRENT-TRICK
the (seat . card) plays already on the table, to solve from a position in the play
(HANDS then holds the cards not yet played)."
  (let* ((t0 (get-internal-real-time))
         (deadline (+ t0 (floor (* budget-ms internal-time-units-per-second) 1000)))
         (dec-side (br-side declarer))
         (leader (or leader (br-next-seat declarer)))
         ;; the tricks still to be won, the one on the table included
         (n-tricks (reduce #'max hands :key (lambda (kv) (length (cdr kv)))))
         (tt (make-hash-table :test 'equal))
         (nodes 0)
         (timed-out nil))
    (when (zerop n-tricks)
      (return-from br-dd-solve (list :tricks 0 :exact? t :nodes 0 :elapsed-ms 0)))
    (labels
        ((state-key (lead rem)
           (list lead
                 (cdr (assoc :north rem))
                 (cdr (assoc :east rem))
                 (cdr (assoc :south rem))
                 (cdr (assoc :west rem))))
         (ab (rem seat plays tricks-left alpha beta)
           (incf nodes)
           (when (and (null plays) (= (logand nodes 63) 0)
                      (>= (get-internal-real-time) deadline))
             (setf timed-out t)
             (throw 'br-dd-timeout nil))
           (when (zerop tricks-left)
             (return-from ab 0))
           ;; Transposition lookup at trick start
           (when (null plays)
             (let ((cached (gethash (state-key seat rem) tt)))
               (when cached (return-from ab cached))))
           (let* ((hand (cdr (assoc seat rem)))
                  (legal (br-legal-cards hand plays))
                  (moves (br-dd-order-moves (br-dd-equivalent-prune legal rem plays) plays strain))
                  (max-node? (eq (br-side seat) dec-side))
                  (alpha0 alpha)
                  (beta0 beta)
                  (best (if max-node? -1 99)))
             (dolist (card moves)
               (let* ((new-rem (mapcar (lambda (kv)
                                         (if (eq (car kv) seat)
                                             (cons seat (remove card (cdr kv) :test #'equal :count 1))
                                             kv))
                                       rem))
                      (new-plays (append plays (list (cons seat card))))
                      (val (if (< (length new-plays) 4)
                               (ab new-rem (br-next-seat seat) new-plays tricks-left alpha beta)
                               (let* ((w (br-trick-winner new-plays strain))
                                      (pt (if (eq (br-side w) dec-side) 1 0)))
                                 (+ pt (ab new-rem w nil (1- tricks-left)
                                           (- alpha pt) (- beta pt)))))))
                 (if max-node?
                     (progn
                       (when (> val best) (setf best val))
                       (when (> best alpha) (setf alpha best))
                       (when (>= alpha beta) (return)))
                     (progn
                       (when (< val best) (setf best val))
                       (when (< best beta) (setf beta best))
                       (when (>= alpha beta) (return))))))
             ;; Only a value strictly inside the window this node was searched with is
             ;; exact; outside it is a bound from a cut-off and must not be reused as a value.
             (when (and (null plays) (not timed-out) (< alpha0 best beta0)
                        (< (hash-table-count tt) 20000))
               (setf (gethash (state-key seat rem) tt) best))
             best)))
      (let* ((exact-val (catch 'br-dd-timeout
                          (ab hands leader current-trick n-tricks 0 n-tricks)))
             (tricks (if (and (not timed-out) (integerp exact-val))
                         exact-val
                         (br-dd-rollout-full hands declarer strain)))
             (ms (round (/ (* 1000.0 (- (get-internal-real-time) t0))
                           internal-time-units-per-second))))
        (list :tricks tricks
              :exact? (and (not timed-out) (integerp exact-val))
              :nodes nodes
              :elapsed-ms ms)))))

(defun br-dd-analyze-deal (initial-hands declarer played-strain &key (budget-ms 110))
  "Analyze optimal declarer trick potential for PLAYED-STRAIN plus quick all-strain comparison."
  (when (and initial-hands declarer played-strain)
    (let* ((t0 (get-internal-real-time))
           (main (br-dd-solve initial-hands declarer played-strain :budget-ms (min 80 budget-ms)))
           (by-strain
            (loop for st in *br-strains*
                  collect (cons st (if (eq st played-strain)
                                       (getf main :tricks)
                                       (br-dd-rollout-full initial-hands declarer st)))))
           (ms (round (/ (* 1000.0 (- (get-internal-real-time) t0))
                         internal-time-units-per-second))))
      (list :declarer declarer
            :strain played-strain
            :tricks (getf main :tricks)
            :exact? (getf main :exact?)
            :by-strain by-strain
            :elapsed-ms ms))))

(defun br-simulate-fixed-deal (initial-hands board-no &optional conv)
  "Fast (<2ms) 4-bot replay of INITIAL-HANDS at BOARD-NO for IMP Table 2 comparison.
Returns plist (:ns-net INT :contract STR :result STR)."
  (let* ((dealer (br-board-dealer board-no))
         (vul (br-board-vul board-no))
         (calls nil)
         (ast nil))
    (loop
      (setf ast (br-auction-state dealer calls))
      (unless (eq (getf ast :status) :bidding) (return))
      (let* ((turn (getf ast :turn))
             (hand (cdr (assoc turn initial-hands)))
             (bid (br-ai-choose-bid hand dealer calls turn conv)))
        (setf calls (append calls (list (cons turn bid))))))
    (when (eq (getf ast :status) :passed-out)
      (return-from br-simulate-fixed-deal
        (list :ns-net 0 :contract "Passed out" :result "0")))
    (let* ((c (getf ast :contract))
           (strain (getf c :strain))
           (dec (getf c :declarer))
           (dec-side (br-side dec))
           (dec-tricks (br-dd-rollout-full initial-hands dec strain))
           (vul? (br-vulnerable-p vul dec-side))
           (res (br-score-contract (getf c :level) strain (getf c :doubled) vul? dec-tricks))
           (dscore (getf res :declarer-score))
           (ns-net (if (eq dec-side :ns) dscore (- dscore))))
      (list :ns-net ns-net
            :contract (br-contract-label c)
            :result (getf res :summary)))))
