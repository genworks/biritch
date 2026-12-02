;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/rules.lisp -- auction legality, declarer/dummy, follow-suit, trick winner, and Duplicate scoring.
;;; Biritch, Contract Bridge in Gendl.  The deployable single file is built from
;;; source/ in file-ordering.sexp order by build/handover.lisp.

(in-package :biritch)

;;; ---------------- Bidding Auction Engine ----------------

(defun br-bid-p (x)
  (and (consp x) (eq (first x) :bid)
       (integerp (second x)) (<= 1 (second x) 7)
       (member (third x) *br-strains*)))

(defun br-bid-level (b) (second b))
(defun br-bid-strain (b) (third b))

(defun br-bid-rank (b)
  (+ (* (1- (br-bid-level b)) 5)
     (position (br-bid-strain b) *br-strains*)))

(defun br-bid-code (bid)
  (cond ((eq bid :pass) "P")
        ((eq bid :double) "X")
        ((eq bid :redouble) "XX")
        ((br-bid-p bid)
         (format nil "~d~a" (br-bid-level bid)
                 (ecase (br-bid-strain bid)
                   (:clubs "C") (:diamonds "D") (:hearts "H") (:spades "S") (:nt "N"))))
        (t "")))

(defun br-parse-bid (code)
  (let ((u (string-upcase (string-trim " " (or code "")))))
    (cond ((or (string= u "P") (string= u "PASS")) :pass)
          ((or (string= u "X") (string= u "DBL") (string= u "DOUBLE")) :double)
          ((or (string= u "XX") (string= u "RDBL") (string= u "REDOUBLE")) :redouble)
          ((and (<= 2 (length u) 3) (digit-char-p (char u 0)))
           (let* ((lvl (digit-char-p (char u 0)))
                  (rest (subseq u 1))
                  (st (cond ((string= rest "C") :clubs)
                            ((string= rest "D") :diamonds)
                            ((string= rest "H") :hearts)
                            ((string= rest "S") :spades)
                            ((or (string= rest "N") (string= rest "NT")) :nt))))
             (when (and lvl (<= 1 lvl 7) st)
               (list :bid lvl st))))
          (t nil))))

(defun br-bid-label (bid)
  (cond ((eq bid :pass) "Pass")
        ((eq bid :double) "X")
        ((eq bid :redouble) "XX")
        ((br-bid-p bid)
         (format nil "~d~a" (br-bid-level bid) (br-suit-symbol (br-bid-strain bid))))
        (t "")))

(defun br-contract-label (contract)
  (if (null contract)
      "No contract"
      (format nil "~d~a~a by ~a"
              (getf contract :level)
              (br-suit-symbol (getf contract :strain))
              (case (getf contract :doubled)
                (:double " X")
                (:redouble " XX")
                (t ""))
              (br-seat-label (getf contract :declarer)))))

(defun br-auction-state (dealer calls)
  "Pure auction analyzer over chronological list of (seat . bid)."
  (let ((last-contract nil)
        (doubled nil)
        (trailing-passes 0)
        (turn dealer))
    (dolist (entry calls)
      (let ((seat (car entry))
            (bid (cdr entry)))
        (cond ((eq bid :pass)
               (incf trailing-passes))
              ((eq bid :double)
               (setf doubled :double trailing-passes 0))
              ((eq bid :redouble)
               (setf doubled :redouble trailing-passes 0))
              ((br-bid-p bid)
               (setf last-contract (cons seat bid)
                     doubled nil
                     trailing-passes 0)))
        (setf turn (br-next-seat seat))))
    (cond
      ((and (null last-contract) (>= trailing-passes 4))
       (list :status :passed-out :last-contract nil :doubled nil :turn nil))
      ((and last-contract (>= trailing-passes 3))
       (let* ((win-seat (car last-contract))
              (win-bid (cdr last-contract))
              (win-side (br-side win-seat))
              (win-strain (br-bid-strain win-bid))
              (declarer (loop for entry in calls
                              for s = (car entry)
                              for b = (cdr entry)
                              when (and (br-bid-p b)
                                        (eq (br-side s) win-side)
                                        (eq (br-bid-strain b) win-strain))
                              return s)))
         (list :status :contract
               :last-contract last-contract
               :doubled doubled
               :turn nil
               :contract (list :level (br-bid-level win-bid)
                               :strain win-strain
                               :doubled doubled
                               :declarer (or declarer win-seat)
                               :dummy (br-partner (or declarer win-seat))))))
      (t
       (list :status :bidding
             :last-contract last-contract
             :doubled doubled
             :trailing-passes trailing-passes
             :turn turn)))))

(defun br-legal-bid? (dealer calls seat bid)
  (let ((st (br-auction-state dealer calls)))
    (when (and (eq (getf st :status) :bidding)
               (eq seat (getf st :turn)))
      (let ((lc (getf st :last-contract))
            (dbl (getf st :doubled)))
        (cond ((eq bid :pass) t)
              ((eq bid :double)
               (and lc (null dbl) (not (eq (br-side seat) (br-side (car lc))))))
              ((eq bid :redouble)
               (and lc (eq dbl :double) (eq (br-side seat) (br-side (car lc)))))
              ((br-bid-p bid)
               (or (null lc) (> (br-bid-rank bid) (br-bid-rank (cdr lc)))))
              (t nil))))))

(defun br-legal-bids (dealer calls seat)
  (let ((out nil))
    (when (br-legal-bid? dealer calls seat :pass) (push :pass out))
    (when (br-legal-bid? dealer calls seat :double) (push :double out))
    (when (br-legal-bid? dealer calls seat :redouble) (push :redouble out))
    (loop for lvl from 1 to 7 do
          (dolist (st *br-strains*)
            (let ((b (list :bid lvl st)))
              (when (br-legal-bid? dealer calls seat b)
                (push b out)))))
    (nreverse out)))

;;; ---------------- Card Play Engine ----------------

(defun br-legal-cards (hand current-trick)
  (if (null current-trick)
      (copy-list hand)
      (let* ((led-suit (br-card-suit (cdar current-trick)))
             (follow (remove-if-not (lambda (c) (eq (br-card-suit c) led-suit)) hand)))
        (if follow follow (copy-list hand)))))

(defun br-card-beats? (cand best led-suit trump-strain)
  (let ((cs (br-card-suit cand))
        (bs (br-card-suit best))
        (trump? (and trump-strain (not (eq trump-strain :nt)))))
    (cond
      ((and trump? (eq cs trump-strain) (not (eq bs trump-strain))) t)
      ((and trump? (eq bs trump-strain) (not (eq cs trump-strain))) nil)
      ((eq cs bs) (> (br-card-rank cand) (br-card-rank best)))
      ((eq cs led-suit) t)
      (t nil))))

(defun br-trick-winning-play (plays trump-strain)
  "Return (seat . card) winning PLAYS (non-empty list in play order)."
  (let* ((led-suit (br-card-suit (cdar plays)))
         (best (first plays)))
    (dolist (p (rest plays) best)
      (when (br-card-beats? (cdr p) (cdr best) led-suit trump-strain)
        (setf best p)))))

(defun br-trick-winner (plays trump-strain)
  (car (br-trick-winning-play plays trump-strain)))

;;; ---------------- Exact Duplicate Bridge Scoring ----------------

(defun br-score-contract (level strain doubled vulnerable? tricks-won)
  "Exact Duplicate Bridge scoring. Returns plist with :declarer-score, :made?, :diff,
:trick-score, :game-bonus, :slam-bonus, :insult-bonus, :overtrick-score, :penalty, :summary."
  (let* ((required (+ 6 level))
         (diff (- tricks-won required)))
    (if (>= diff 0)
        (let* ((base (ecase strain
                       ((:clubs :diamonds) (* 20 level))
                       ((:hearts :spades) (* 30 level))
                       (:nt (+ 10 (* 30 level)))))
               (mult (ecase doubled ((nil) 1) (:double 2) (:redouble 4)))
               (trick-score (* base mult))
               (game-bonus (if (>= trick-score 100)
                               (if vulnerable? 500 300)
                               50))
               (slam-bonus (cond ((= level 6) (if vulnerable? 750 500))
                                 ((= level 7) (if vulnerable? 1500 1000))
                                 (t 0)))
               (insult-bonus (ecase doubled ((nil) 0) (:double 50) (:redouble 100)))
               (overtrick-score
                (if (zerop diff)
                    0
                    (ecase doubled
                      ((nil) (* diff (if (member strain '(:clubs :diamonds)) 20 30)))
                      (:double (* diff (if vulnerable? 200 100)))
                      (:redouble (* diff (if vulnerable? 400 200))))))
               (total (+ trick-score game-bonus slam-bonus insult-bonus overtrick-score)))
          (list :declarer-score total
                :made? t
                :diff diff
                :trick-score trick-score
                :game-bonus game-bonus
                :slam-bonus slam-bonus
                :insult-bonus insult-bonus
                :overtrick-score overtrick-score
                :penalty 0
                :summary (if (zerop diff)
                             (format nil "Made ~d (+~d)" level total)
                             (format nil "Made ~d +~d (+~d)" level diff total))))
        (let* ((down (- diff))
               (dbl-pen (if vulnerable?
                            (+ 200 (* (max 0 (1- down)) 300))
                            (cond ((= down 1) 100)
                                  ((= down 2) 300)
                                  ((= down 3) 500)
                                  (t (+ 500 (* (- down 3) 300))))))
               (penalty (ecase doubled
                          ((nil) (* down (if vulnerable? 100 50)))
                          (:double dbl-pen)
                          (:redouble (* 2 dbl-pen)))))
          (list :declarer-score (- penalty)
                :made? nil
                :diff diff
                :trick-score 0
                :game-bonus 0
                :slam-bonus 0
                :insult-bonus 0
                :overtrick-score 0
                :penalty penalty
                :summary (format nil "Down ~d (-~d)" down penalty))))))
