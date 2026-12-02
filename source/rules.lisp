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

;;; ---------------- Sure-Tricks Claim Analyzer ----------------

(defun br-suit-ranks-desc (cards suit)
  (sort (loop for c in cards when (eq (br-card-suit c) suit) collect (br-card-rank c)) #'>))

(defun br-count-sure-tricks (hands declarer strain)
  "Conservative count of sure top tricks held by DECLARER's partnership across remaining HANDS.
Returns plist (:sure-tricks N :remaining-tricks R :all-sure? BOOL)."
  (let* ((dum (br-partner declarer))
         (dec-side (br-side declarer))
         (my-cards (append (cdr (assoc declarer hands)) (cdr (assoc dum hands))))
         (opp-cards (loop for kv in hands
                          unless (eq (br-side (car kv)) dec-side)
                          append (cdr kv)))
         (rem (length (cdr (assoc declarer hands))))
         (trump? (and strain (not (eq strain :nt))))
         (opp-trumps (if trump? (br-suit-ranks-desc opp-cards strain) nil))
         (my-trumps (if trump? (br-suit-ranks-desc my-cards strain) nil)))
    (when (zerop rem)
      (return-from br-count-sure-tricks (list :sure-tricks 0 :remaining-tricks 0 :all-sure? t)))
    ;; If opponents still hold trumps, declarer's side must outrank their highest trump to draw them
    (let ((sure 0))
      (when trump?
        (let ((opp-hi (or (first opp-trumps) 0)))
          (let ((top-trumps (count-if (lambda (r) (> r opp-hi)) my-trumps)))
            (if (>= top-trumps (length opp-trumps))
                (incf sure (min (length my-trumps)
                                (max (length (br-suit-ranks-desc (cdr (assoc declarer hands)) strain))
                                     (length (br-suit-ranks-desc (cdr (assoc dum hands)) strain)))))
                ;; Defenders hold a trump master -> cannot safely cash side suits as sure
                (return-from br-count-sure-tricks
                  (list :sure-tricks top-trumps :remaining-tricks rem :all-sure? nil))))))
      ;; Count top cashable side-suit tricks (strictly above opponents' highest card in each suit)
      (dolist (s *br-suits*)
        (unless (and trump? (eq s strain))
          (let* ((opp-s (br-suit-ranks-desc opp-cards s))
                 (opp-hi (or (first opp-s) 0))
                 (dec-s (br-suit-ranks-desc (cdr (assoc declarer hands)) s))
                 (dum-s (br-suit-ranks-desc (cdr (assoc dum hands)) s))
                 (top-all (count-if (lambda (r) (> r opp-hi)) (append dec-s dum-s)))
                 (max-len (max (length dec-s) (length dum-s))))
            (incf sure (min top-all max-len)))))
      (let ((capped (min sure rem)))
        (list :sure-tricks capped
              :remaining-tricks rem
              :all-sure? (= capped rem))))))

;;; ---------------- Rubber Bridge Scoring Engine ----------------

(defun br-new-rubber-state ()
  (list :ns-games 0 :ew-games 0
        :ns-below 0 :ew-below 0
        :ns-above 0 :ew-above 0
        :rubbers-completed 0
        :rubber-log nil))

(defun br-rubber-vul (state)
  (let ((ns-v (plusp (or (getf state :ns-games) 0)))
        (ew-v (plusp (or (getf state :ew-games) 0))))
    (cond ((and ns-v ew-v) :both)
          (ns-v :ns)
          (ew-v :ew)
          (t :none))))

(defun br-rubber-totals (state)
  (values (+ (or (getf state :ns-above) 0) (or (getf state :ns-below) 0))
          (+ (or (getf state :ew-above) 0) (or (getf state :ew-below) 0))))

(defun br-apply-rubber-hand (state declarer-side level strain doubled tricks-won)
  "Apply one completed hand to Rubber Bridge STATE.
Returns (values new-state result-plist) with exact Below/Above-the-Line tracking,
automatic game vulnerability, part-score clearing on game, and 500/700 rubber bonuses."
  (let* ((ns-g (or (getf state :ns-games) 0))
         (ew-g (or (getf state :ew-games) 0))
         (ns-b (or (getf state :ns-below) 0))
         (ew-b (or (getf state :ew-below) 0))
         (ns-a (or (getf state :ns-above) 0))
         (ew-a (or (getf state :ew-above) 0))
         (rc (or (getf state :rubbers-completed) 0))
         (vul? (br-vulnerable-p (br-rubber-vul state) declarer-side))
         (required (+ 6 level))
         (diff (- tricks-won required))
         (ns-delta 0)
         (ew-delta 0)
         (below-add 0)
         (above-add 0)
         (rubber-bonus 0)
         (game-won? nil)
         (rubber-won? nil)
         (overtrick-score 0)
         (slam-bonus 0)
         (insult-bonus 0)
         (penalty 0))
    (if (>= diff 0)
        (let* ((base (ecase strain
                       ((:clubs :diamonds) (* 20 level))
                       ((:hearts :spades) (* 30 level))
                       (:nt (+ 10 (* 30 level)))))
               (mult (ecase doubled ((nil) 1) (:double 2) (:redouble 4))))
          (setf below-add (* base mult))
          (setf slam-bonus (cond ((= level 6) (if vul? 750 500))
                                 ((= level 7) (if vul? 1500 1000))
                                 (t 0)))
          (setf insult-bonus (ecase doubled ((nil) 0) (:double 50) (:redouble 100)))
          (setf overtrick-score
                (if (zerop diff)
                    0
                    (ecase doubled
                      ((nil) (* diff (if (member strain '(:clubs :diamonds)) 20 30)))
                      (:double (* diff (if vul? 200 100)))
                      (:redouble (* diff (if vul? 400 200))))))
          (setf above-add (+ overtrick-score slam-bonus insult-bonus))
          (if (eq declarer-side :ns)
              (progn
                (incf ns-b below-add)
                (incf ns-a above-add)
                (when (>= ns-b 100)
                  (setf game-won? t)
                  (incf ns-g)
                  (incf ns-a ns-b) (incf ew-a ew-b)
                  (setf ns-b 0 ew-b 0)
                  (when (>= ns-g 2)
                    (setf rubber-won? t
                          rubber-bonus (if (zerop ew-g) 700 500))
                    (incf ns-a rubber-bonus)
                    (incf rc)
                    (setf ns-g 0 ew-g 0))))
              (progn
                (incf ew-b below-add)
                (incf ew-a above-add)
                (when (>= ew-b 100)
                  (setf game-won? t)
                  (incf ew-g)
                  (incf ns-a ns-b) (incf ew-a ew-b)
                  (setf ns-b 0 ew-b 0)
                  (when (>= ew-g 2)
                    (setf rubber-won? t
                          rubber-bonus (if (zerop ns-g) 700 500))
                    (incf ew-a rubber-bonus)
                    (incf rc)
                    (setf ns-g 0 ew-g 0)))))
          (let ((tot (+ below-add above-add rubber-bonus)))
            (if (eq declarer-side :ns) (setf ns-delta tot) (setf ew-delta tot))))
        (let* ((down (- diff))
               (dbl-pen (if vul?
                            (+ 200 (* (max 0 (1- down)) 300))
                            (cond ((= down 1) 100)
                                  ((= down 2) 300)
                                  ((= down 3) 500)
                                  (t (+ 500 (* (- down 3) 300)))))))
          (setf penalty (ecase doubled
                          ((nil) (* down (if vul? 100 50)))
                          (:double dbl-pen)
                          (:redouble (* 2 dbl-pen))))
          (if (eq declarer-side :ns)
              (progn (incf ew-a penalty) (setf ew-delta penalty))
              (progn (incf ns-a penalty) (setf ns-delta penalty)))))
    (let* ((new-state (list :ns-games ns-g :ew-games ew-g
                            :ns-below ns-b :ew-below ew-b
                            :ns-above ns-a :ew-above ew-a
                            :rubbers-completed rc
                            :rubber-log (getf state :rubber-log)))
           (dscore (if (>= diff 0) (+ below-add above-add rubber-bonus) (- penalty)))
           (summary (cond (rubber-won?
                           (format nil "Made ~d~:[~; +~d~] — Rubber! (+~d)" level (plusp diff) diff dscore))
                          (game-won?
                           (format nil "Made ~d~:[~; +~d~] — Game! (+~d)" level (plusp diff) diff dscore))
                          ((>= diff 0)
                           (if (zerop diff)
                               (format nil "Made ~d (+~d)" level dscore)
                               (format nil "Made ~d +~d (+~d)" level diff dscore)))
                          (t (format nil "Down ~d (-~d)" (- diff) penalty)))))
      (values new-state
              (list :declarer-score dscore
                    :made? (>= diff 0)
                    :diff diff
                    :trick-score below-add
                    :game-bonus 0
                    :rubber-bonus rubber-bonus
                    :game-won? game-won?
                    :rubber-won? rubber-won?
                    :slam-bonus slam-bonus
                    :insult-bonus insult-bonus
                    :overtrick-score overtrick-score
                    :penalty penalty
                    :ns-delta ns-delta
                    :ew-delta ew-delta
                    :rubber? t
                    :summary summary)))))

;;; ---------------- IMP Conversion & PBN / LIN Export / Import ----------------

(defparameter *br-imp-thresholds*
  #(10 40 80 120 160 210 260 310 360 420 490 590 740 890 1090 1290 1490 1740 1990 2240 2490 2990 3490 3990))

(defun br-score-diff-to-imps (diff)
  "Standard WBF/ACBL signed IMP conversion for raw score difference DIFF."
  (let* ((a (abs diff))
         (mag (or (position-if (lambda (lim) (<= a lim)) *br-imp-thresholds*) 24)))
    (cond ((plusp diff) mag)
          ((minusp diff) (- mag))
          (t 0))))

(defun br-pbn-rank-char (rank)
  (case rank (14 #\A) (13 #\K) (12 #\Q) (11 #\J) (10 #\T) (t (digit-char rank))))

(defun br-parse-pbn-rank (ch)
  (case (char-upcase ch)
    (#\A 14) (#\K 13) (#\Q 12) (#\J 11) (#\T 10)
    (t (let ((d (digit-char-p ch))) (when (and d (<= 2 d 9)) d)))))

(defun br-hand-to-pbn (hand)
  "Format a single hand as S.H.D.C in descending rank order."
  (format nil "~{~a~^.~}"
          (loop for s in '(:spades :hearts :diamonds :clubs)
                collect (coerce (mapcar #'br-pbn-rank-char
                                        (sort (loop for c in hand when (eq (br-card-suit c) s) collect (br-card-rank c)) #'>))
                                'string))))

(defun br-hand-to-lin (hand)
  "Format a single hand as S...H...D...C... for BBO .lin md|...|."
  (with-output-to-string (out)
    (loop for s in '(:spades :hearts :diamonds :clubs)
          for ch across "SHDC" do
          (write-char ch out)
          (dolist (r (sort (loop for c in hand when (eq (br-card-suit c) s) collect (br-card-rank c)) #'>))
            (write-char (br-pbn-rank-char r) out)))))

(defun br-pbn-bid-str (bid)
  (cond ((eq bid :pass) "Pass")
        ((eq bid :double) "X")
        ((eq bid :redouble) "XX")
        ((br-bid-p bid)
         (format nil "~d~a" (br-bid-level bid)
                 (ecase (br-bid-strain bid) (:clubs "C") (:diamonds "D") (:hearts "H") (:spades "S") (:nt "NT"))))
        (t "Pass")))

(defun br-lin-bid-str (bid)
  (cond ((eq bid :pass) "p")
        ((eq bid :double) "d")
        ((eq bid :redouble) "r")
        ((br-bid-p bid)
         (format nil "~d~a" (br-bid-level bid)
                 (ecase (br-bid-strain bid) (:clubs "C") (:diamonds "D") (:hearts "H") (:spades "S") (:nt "N"))))
        (t "p")))

(defun br-export-pbn (initial-hands board-no dealer vul calls contract ns-tricks ew-tricks)
  "Export deal in standard Portable Bridge Notation (.pbn)."
  (when initial-hands
    (with-output-to-string (out)
      (format out "[Event \"Biritch\"]~%")
      (format out "[Board \"~d\"]~%" (or board-no 1))
      (format out "[Dealer \"~a\"]~%" (br-seat-short (or dealer :north)))
      (format out "[Vulnerable \"~a\"]~%"
              (ecase (or vul :none) (:none "None") (:ns "NS") (:ew "EW") (:both "All")))
      (format out "[Deal \"N:~a ~a ~a ~a\"]~%"
              (br-hand-to-pbn (cdr (assoc :north initial-hands)))
              (br-hand-to-pbn (cdr (assoc :east initial-hands)))
              (br-hand-to-pbn (cdr (assoc :south initial-hands)))
              (br-hand-to-pbn (cdr (assoc :west initial-hands))))
      (when contract
        (format out "[Declarer \"~a\"]~%" (br-seat-short (getf contract :declarer)))
        (format out "[Contract \"~d~a~a\"]~%"
                (getf contract :level)
                (ecase (getf contract :strain) (:clubs "C") (:diamonds "D") (:hearts "H") (:spades "S") (:nt "NT"))
                (case (getf contract :doubled) (:double "X") (:redouble "XX") (t "")))
        (let ((dec-tricks (if (eq (br-side (getf contract :declarer)) :ns) ns-tricks ew-tricks)))
          (format out "[Result \"~d\"]~%" (or dec-tricks 0))))
      (when calls
        (format out "[Auction \"~a\"]~%" (br-seat-short (or dealer :north)))
        (loop for entry in calls for i from 1 do
              (write-string (br-pbn-bid-str (cdr entry)) out)
              (write-char (if (zerop (mod i 4)) #\Newline #\Space) out))
        (unless (zerop (mod (length calls) 4)) (terpri out))))))

(defun br-export-lin (initial-hands board-no dealer vul calls)
  "Export deal in standard BBO .lin format."
  (when initial-hands
    (let ((dnum (ecase (or dealer :north) (:south 1) (:west 2) (:north 3) (:east 4)))
          (vch (ecase (or vul :none) (:none "o") (:ns "n") (:ew "e") (:both "b"))))
      (with-output-to-string (out)
        (format out "st||md|~d~a,~a,~a,|rh||ah|Board ~d|sv|~a|"
                dnum
                (br-hand-to-lin (cdr (assoc :south initial-hands)))
                (br-hand-to-lin (cdr (assoc :west initial-hands)))
                (br-hand-to-lin (cdr (assoc :north initial-hands)))
                (or board-no 1)
                vch)
        (dolist (entry calls)
          (format out "mb|~a|" (br-lin-bid-str (cdr entry))))
        (write-string "pg||" out)))))

(defun br-split-char (str ch)
  (let ((out nil) (start 0) (len (length str)))
    (loop for i from 0 below len do
          (when (char= (char str i) ch)
            (push (subseq str start i) out)
            (setf start (1+ i))))
    (push (subseq str start len) out)
    (nreverse out)))

(defun br-validate-four-hands (hands)
  "Verify HANDS maps all 4 seats to 13 valid cards with 52 unique cards total."
  (when (and (= (length hands) 4)
             (every (lambda (s) (= 13 (length (cdr (assoc s hands))))) *br-seats*))
    (let ((all (loop for kv in hands append (cdr kv))))
      (when (= 52 (length (remove-duplicates all :test #'equal)))
        (mapcar (lambda (s) (cons s (br-sort-hand (cdr (assoc s hands))))) *br-seats*)))))

(defun br-parse-pbn-hand (str)
  (let ((parts (br-split-char (string-trim '(#\Space #\Tab #\Return #\Newline) str) #\.)))
    (when (= (length parts) 4)
      (let ((cards nil))
        (loop for part in parts for suit in '(:spades :hearts :diamonds :clubs) do
              (loop for ch across part do
                    (let ((r (br-parse-pbn-rank ch)))
                      (unless r (return-from br-parse-pbn-hand nil))
                      (push (br-card suit r) cards))))
        (when (= (length cards) 13) cards)))))

(defun br-parse-lin-hand (str)
  (let ((s (string-upcase (string-trim '(#\Space #\Tab #\Return #\Newline) str)))
        (cur-suit nil)
        (cards nil))
    (when (zerop (length s)) (return-from br-parse-lin-hand nil))
    (loop for ch across s do
          (case ch
            (#\S (setf cur-suit :spades))
            (#\H (setf cur-suit :hearts))
            (#\D (setf cur-suit :diamonds))
            (#\C (setf cur-suit :clubs))
            (t (let ((r (br-parse-pbn-rank ch)))
                 (unless (and cur-suit r) (return-from br-parse-lin-hand nil))
                 (push (br-card cur-suit r) cards)))))
    (when (= (length cards) 13) cards)))

(defun br-pbn-tag-value (text tag)
  (let* ((needle (format nil "[~a \"" tag))
         (p (search needle text :test #'char-equal)))
    (when p
      (let* ((start (+ p (length needle)))
             (end (position #\" text :start start)))
        (when end (subseq text start end))))))

(defun br-import-deal-string (raw-text)
  "Strictly parse and validate a .pbn or BBO .lin deal string.
Returns plist (:hands ALIST :board-no INT :dealer SEAT :vul VUL) or nil if invalid."
  (when (and (stringp raw-text) (<= 10 (length raw-text) 8000))
    (let ((txt (string-trim '(#\Space #\Tab #\Return #\Newline) raw-text)))
      ;; Case 1: BBO .lin md|...|
      (let ((md-pos (search "md|" txt :test #'char-equal)))
        (when md-pos
          (let* ((start (+ md-pos 3))
                 (end (position #\| txt :start start)))
            (when (and end (> end (+ start 10)))
              (let* ((body (subseq txt start end))
                     (dch (char body 0))
                     (dealer (case dch (#\1 :south) (#\2 :west) (#\3 :north) (#\4 :east)))
                     (parts (br-split-char (subseq body 1) #\,)))
                (when (and dealer (>= (length parts) 3))
                  (let* ((hs (br-parse-lin-hand (first parts)))
                         (hw (br-parse-lin-hand (second parts)))
                         (hn (br-parse-lin-hand (third parts)))
                         (he (if (and (>= (length parts) 4) (plusp (length (string-trim " " (fourth parts)))))
                                 (br-parse-lin-hand (fourth parts))
                                 (when (and hs hw hn)
                                   (let ((used (append hs hw hn)))
                                     (remove-if (lambda (c) (member c used :test #'equal)) (br-make-deck))))))
                         (valid (when (and hs hw hn he)
                                  (br-validate-four-hands
                                   (list (cons :north hn) (cons :east he) (cons :south hs) (cons :west hw))))))
                    (when valid
                      (let* ((sv-pos (search "sv|" txt :test #'char-equal))
                             (vch (when (and sv-pos (< (+ sv-pos 3) (length txt)))
                                    (char-downcase (char txt (+ sv-pos 3)))))
                             (vul (case vch (#\n :ns) (#\e :ew) (#\b :both) (t :none))))
                        (return-from br-import-deal-string
                          (list :hands valid :board-no 1 :dealer dealer :vul vul)))))))))))
      ;; Case 2: PBN [Deal "X:..."] or bare X:...
      (let* ((deal-val (or (br-pbn-tag-value txt "Deal") txt))
             (colon (position #\: deal-val)))
        (when (and colon (= colon 1))
          (let* ((first-seat (br-parse-seat (subseq deal-val 0 1)))
                 (rest-str (string-trim " " (subseq deal-val 2)))
                 (tokens (remove-if (lambda (x) (zerop (length x))) (br-split-char rest-str #\Space))))
            (when (and first-seat (= (length tokens) 4))
              (let* ((s1 first-seat)
                     (s2 (br-next-seat s1))
                     (s3 (br-next-seat s2))
                     (s4 (br-next-seat s3))
                     (h1 (br-parse-pbn-hand (first tokens)))
                     (h2 (br-parse-pbn-hand (second tokens)))
                     (h3 (br-parse-pbn-hand (third tokens)))
                     (h4 (br-parse-pbn-hand (fourth tokens)))
                     (valid (when (and h1 h2 h3 h4)
                              (br-validate-four-hands
                               (list (cons s1 h1) (cons s2 h2) (cons s3 h3) (cons s4 h4))))))
                (when valid
                  (let* ((b-str (br-pbn-tag-value txt "Board"))
                         (bno (or (and b-str (ignore-errors (parse-integer b-str :junk-allowed t))) 1))
                         (d-str (br-pbn-tag-value txt "Dealer"))
                         (dealer (or (and d-str (br-parse-seat d-str)) (br-board-dealer bno)))
                         (v-str (br-pbn-tag-value txt "Vulnerable"))
                         (vul (cond ((null v-str) (br-board-vul bno))
                                    ((string-equal v-str "NS") :ns)
                                    ((string-equal v-str "EW") :ew)
                                    ((or (string-equal v-str "All") (string-equal v-str "Both")) :both)
                                    (t :none))))
                    (list :hands valid :board-no (max 1 bno) :dealer dealer :vul vul)))))))))))
