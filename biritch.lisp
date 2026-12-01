;;; Biritch: Contract Bridge in your browser, written in Gendl. AGPL-3.0-or-later.
;;; Single deployable model file (no in-package form, zero foreign definitions).

;;; ---------------- Concurrency, Escaping & Sanitization ----------------

(defvar *br-lock* (bt:make-recursive-lock "biritch-registry"))
(defvar *br-bot-delay* 0.18)
(defvar *br-ps-pretty* nil)

(defmacro br-with-lock (&body body)
  `(bt:with-recursive-lock-held (*br-lock*) ,@body))

(defun br-ps (form)
  (let ((ps:*ps-print-pretty* *br-ps-pretty*))
    (ps:ps* form)))

(defun br-esc (x)
  "HTML-escape text and attribute values (& < > double-quote single-quote)."
  (let ((s (if (stringp x) x (princ-to-string (or x "")))))
    (with-output-to-string (out)
      (loop for ch across s do
            (case ch
              (#\& (write-string "&amp;" out))
              (#\< (write-string "&lt;" out))
              (#\> (write-string "&gt;" out))
              (#\" (write-string "&quot;" out))
              (#\' (write-string "&#39;" out))
              (t (write-char ch out)))))))

(defun br-clean-name (n)
  "Strict [a-z0-9-] allowlist for table names (max 32 chars, fallback table-1)."
  (let* ((raw (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return)
                                            (if (stringp n) n ""))))
         (clean (with-output-to-string (out)
                  (loop for ch across raw
                        when (or (and (char>= ch #\a) (char<= ch #\z))
                                 (and (char>= ch #\0) (char<= ch #\9))
                                 (char= ch #\-))
                        do (write-char ch out))))
         (trimmed (string-trim "-" clean)))
    (cond ((zerop (length trimmed)) "table-1")
          ((> (length trimmed) 32) (string-right-trim "-" (subseq trimmed 0 32)))
          (t trimmed))))

(defun br-valid-key? (k)
  (and (stringp k) (<= 8 (length k) 64)
       (not (string= k "computer"))
       (every #'alphanumericp k)))

(defun br-random-table-name ()
  (let ((rs (make-random-state t)))
    (coerce (loop repeat 6 collect (code-char (+ 97 (random 26 rs)))) 'string)))

;;; ---------------- Core Contract Bridge Domain ----------------

(defparameter *br-seats* '(:north :east :south :west))
(defparameter *br-suits* '(:clubs :diamonds :hearts :spades))
(defparameter *br-display-suits* '(:spades :hearts :clubs :diamonds))
(defparameter *br-strains* '(:clubs :diamonds :hearts :spades :nt))

;; Standard 16-board Duplicate Bridge vulnerability rotation (1-indexed)
(defparameter *br-vul-cycle*
  #(:none :ns :ew :both
    :ns :ew :both :none
    :ew :both :none :ns
    :both :none :ns :ew))

(defun br-next-seat (seat)
  (ecase seat
    (:north :east)
    (:east :south)
    (:south :west)
    (:west :north)))

(defun br-partner (seat)
  (ecase seat
    (:north :south)
    (:south :north)
    (:east :west)
    (:west :east)))

(defun br-side (seat)
  (ecase seat
    ((:north :south) :ns)
    ((:east :west) :ew)))

(defun br-other-side (side)
  (ecase side (:ns :ew) (:ew :ns)))

(defun br-seat-label (seat)
  (ecase seat
    (:north "North")
    (:east "East")
    (:south "South")
    (:west "West")))

(defun br-seat-short (seat)
  (ecase seat
    (:north "N")
    (:east "E")
    (:south "S")
    (:west "W")))

(defun br-parse-seat (s)
  (let ((u (string-upcase (string-trim " " (or s "")))))
    (cond ((or (string= u "NORTH") (string= u "N")) :north)
          ((or (string= u "EAST") (string= u "E")) :east)
          ((or (string= u "SOUTH") (string= u "S")) :south)
          ((or (string= u "WEST") (string= u "W")) :west)
          (t nil))))

(defun br-board-dealer (board-no)
  (nth (mod (max 0 (1- board-no)) 4) *br-seats*))

(defun br-board-vul (board-no)
  (svref *br-vul-cycle* (mod (max 0 (1- board-no)) 16)))

(defun br-vulnerable-p (vul side)
  (case vul
    (:both t)
    (:ns (eq side :ns))
    (:ew (eq side :ew))
    (t nil)))

(defun br-vul-label (vul)
  (ecase vul
    (:none "None Vul")
    (:ns "N-S Vul")
    (:ew "E-W Vul")
    (:both "Both Vul")))

(defun br-suit-char (suit)
  (ecase suit
    (:clubs #\C)
    (:diamonds #\D)
    (:hearts #\H)
    (:spades #\S)))

(defun br-suit-symbol (suit)
  (ecase suit
    (:clubs "♣")
    (:diamonds "♦")
    (:hearts "♥")
    (:spades "♠")
    (:nt "NT")))

(defun br-suit-css-class (suit)
  (ecase suit
    (:clubs "br-s-c")
    (:diamonds "br-s-d")
    (:hearts "br-s-h")
    (:spades "br-s-s")
    (:nt "br-s-nt")))

(defun br-card (suit rank) (cons suit rank))
(defun br-card-suit (c) (car c))
(defun br-card-rank (c) (cdr c))

(defun br-rank-code-char (rank)
  (case rank
    (14 #\A) (13 #\K) (12 #\Q) (11 #\J) (10 #\T)
    (t (digit-char rank))))

(defun br-rank-label (rank)
  (case rank
    (14 "A") (13 "K") (12 "Q") (11 "J") (10 "10")
    (t (format nil "~d" rank))))

(defun br-card-code (c)
  (format nil "~c~c" (br-suit-char (br-card-suit c)) (br-rank-code-char (br-card-rank c))))

(defun br-parse-card (code)
  (when (and (stringp code) (= (length code) 2))
    (let* ((sc (char-upcase (char code 0)))
           (rc (char-upcase (char code 1)))
           (suit (case sc (#\C :clubs) (#\D :diamonds) (#\H :hearts) (#\S :spades)))
           (rank (case rc
                   (#\A 14) (#\K 13) (#\Q 12) (#\J 11) (#\T 10)
                   (t (let ((d (digit-char-p rc))) (when (and d (<= 2 d 9)) d))))))
      (when (and suit rank) (br-card suit rank)))))

(defun br-card-hcp (c)
  (case (br-card-rank c) (14 4) (13 3) (12 2) (11 1) (t 0)))

(defun br-hand-hcp (hand)
  (loop for c in hand sum (br-card-hcp c)))

(defun br-make-deck ()
  (loop for s in *br-suits*
        append (loop for r from 2 to 14 collect (br-card s r))))

(defun br-shuffle-deck (&optional rng)
  (let ((vec (coerce (br-make-deck) 'vector))
        (rs (or rng (make-random-state t))))
    (loop for i from 51 downto 1 do
          (let ((j (random (1+ i) rs)))
            (rotatef (svref vec i) (svref vec j))))
    (coerce vec 'list)))

(defun br-sort-hand (cards)
  (sort (copy-list cards)
        (lambda (a b)
          (let ((sa (position (br-card-suit a) *br-display-suits*))
                (sb (position (br-card-suit b) *br-display-suits*)))
            (if (/= sa sb) (< sa sb) (> (br-card-rank a) (br-card-rank b)))))))

(defun br-deal-hands (&optional rng)
  (let ((deck (br-shuffle-deck rng)))
    (list (cons :north (br-sort-hand (subseq deck 0 13)))
          (cons :east  (br-sort-hand (subseq deck 13 26)))
          (cons :south (br-sort-hand (subseq deck 26 39)))
          (cons :west  (br-sort-hand (subseq deck 39 52))))))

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

;;; ---------------- Graphical SVG Playing Cards ----------------

(defparameter *br-svg-defs*
  "<svg xmlns='http://www.w3.org/2000/svg' aria-hidden='true' style='position:absolute;width:0;height:0;overflow:hidden'>
<defs>
  <linearGradient id='br-card-bg' x1='0' y1='0' x2='1' y2='1'>
    <stop offset='0%' stop-color='#fffefb'/>
    <stop offset='100%' stop-color='#f4efe3'/>
  </linearGradient>
  <linearGradient id='br-court-gold' x1='0' y1='0' x2='1' y2='1'>
    <stop offset='0%' stop-color='#f3d26a'/>
    <stop offset='50%' stop-color='#d4a017'/>
    <stop offset='100%' stop-color='#9f700c'/>
  </linearGradient>
  <linearGradient id='br-back-grad' x1='0' y1='0' x2='1' y2='1'>
    <stop offset='0%' stop-color='#1e3a5f'/>
    <stop offset='100%' stop-color='#132642'/>
  </linearGradient>
  <pattern id='br-back-pat' width='12' height='12' patternUnits='userSpaceOnUse'>
    <path d='M 6,0 L 12,6 L 6,12 L 0,6 Z' fill='none' stroke='#d4af37' stroke-width='0.75' stroke-opacity='0.55'/>
    <circle cx='6' cy='6' r='1.3' fill='#d4af37' fill-opacity='0.6'/>
  </pattern>
  <symbol id='br-sym-s' viewBox='-10 -10 20 20'>
    <path fill='currentColor' d='M 0,-9 C -3,-4 -8.5,-1 -8.5,3 C -8.5,6 -6,7.5 -3.5,7.5 C -1.8,7.5 -0.8,6.5 -0.5,5.5 C -0.7,7.5 -2,8.8 -3.8,9.3 L 3.8,9.3 C 2,8.8 0.7,7.5 0.5,5.5 C 0.8,6.5 1.8,7.5 3.5,7.5 C 6,7.5 8.5,6 8.5,3 C 8.5,-1 3,-4 0,-9 Z'/>
  </symbol>
  <symbol id='br-sym-h' viewBox='-10 -10 20 20'>
    <path fill='currentColor' d='M 0,9 C -2.5,5.5 -8.8,2 -8.8,-2.8 C -8.8,-6.2 -6,-8.6 -3.2,-8.6 C -1.4,-8.6 -0.2,-7.3 0,-5.8 C 0.2,-7.3 1.4,-8.6 3.2,-8.6 C 6,-8.6 8.8,-6.2 8.8,-2.8 C 8.8,2 2.5,5.5 0,9 Z'/>
  </symbol>
  <symbol id='br-sym-d' viewBox='-10 -10 20 20'>
    <path fill='currentColor' d='M 0,-9.2 Q 3.2,-3.2 8.2,0 Q 3.2,3.2 0,9.2 Q -3.2,3.2 -8.2,0 Q -3.2,-3.2 0,-9.2 Z'/>
  </symbol>
  <symbol id='br-sym-c' viewBox='-10 -10 20 20'>
    <circle fill='currentColor' cx='0' cy='-4.3' r='4.1'/>
    <circle fill='currentColor' cx='-4.3' cy='1.2' r='4.0'/>
    <circle fill='currentColor' cx='4.3' cy='1.2' r='4.0'/>
    <path fill='currentColor' d='M -1.5,1 L 1.5,1 C 1.5,5.5 2.4,7.8 4.2,9.2 L -4.2,9.2 C -2.4,7.8 -1.5,5.5 -1.5,1 Z'/>
  </symbol>
</defs>
</svg>")

(defun br-suit-sym-id (suit)
  (ecase suit
    (:spades "#br-sym-s")
    (:hearts "#br-sym-h")
    (:diamonds "#br-sym-d")
    (:clubs "#br-sym-c")))

(defun br-pip-coords (rank)
  "List of (x y flip?) coordinates inside 100x140 card face for ranks 2..10."
  (case rank
    (2 '((50 32 nil) (50 108 t)))
    (3 '((50 30 nil) (50 70 nil) (50 110 t)))
    (4 '((33 32 nil) (67 32 nil) (33 108 t) (67 108 t)))
    (5 '((33 32 nil) (67 32 nil) (50 70 nil) (33 108 t) (67 108 t)))
    (6 '((33 30 nil) (67 30 nil) (33 70 nil) (67 70 nil) (33 110 t) (67 110 t)))
    (7 '((33 30 nil) (67 30 nil) (50 50 nil) (33 70 nil) (67 70 nil) (33 110 t) (67 110 t)))
    (8 '((33 30 nil) (67 30 nil) (50 50 nil) (33 70 nil) (67 70 nil) (50 90 t) (33 110 t) (67 110 t)))
    (9 '((33 28 nil) (67 28 nil) (33 56 nil) (67 56 nil) (50 70 nil) (33 84 t) (67 84 t) (33 112 t) (67 112 t)))
    (10 '((33 28 nil) (67 28 nil) (50 42 nil) (33 56 nil) (67 56 nil) (33 84 t) (67 84 t) (50 98 t) (33 112 t) (67 112 t)))
    (t nil)))

(defun br-use-pip (sym-id x y sz &optional flip?)
  (let ((hx (- x (/ sz 2.0)))
        (hy (- y (/ sz 2.0))))
    (if flip?
        (format nil "<use href='~a' x='~,1f' y='~,1f' width='~d' height='~d' transform='rotate(180 ~d ~d)'/>"
                sym-id hx hy sz sz x y)
        (format nil "<use href='~a' x='~,1f' y='~,1f' width='~d' height='~d'/>"
                sym-id hx hy sz sz))))

(defun br-ace-art (suit)
  (let ((sym (br-suit-sym-id suit)))
    (if (eq suit :spades)
        (format nil "<circle cx='50' cy='70' r='27' fill='none' stroke='url(#br-court-gold)' stroke-width='1.4' stroke-dasharray='3 2'/>
<circle cx='50' cy='70' r='23' fill='none' stroke='currentColor' stroke-opacity='0.22' stroke-width='1'/>
<use href='#br-sym-s' x='29' y='47' width='42' height='42'/>
<path d='M 36,96 Q 50,104 64,96' fill='none' stroke='url(#br-court-gold)' stroke-width='1.5' stroke-linecap='round'/>
<path d='M 36,44 Q 50,36 64,44' fill='none' stroke='url(#br-court-gold)' stroke-width='1.5' stroke-linecap='round'/>")
        (format nil "<rect x='23' y='24' width='54' height='92' rx='4' fill='none' stroke='currentColor' stroke-opacity='0.14' stroke-width='1'/>
<use href='~a' x='30' y='50' width='40' height='40'/>" sym))))

(defun br-court-art (rank suit)
  "Stylized vector court illustration (J/Q/K) with gold frame and heraldic emblem."
  (let ((sym (br-suit-sym-id suit)))
    (with-output-to-string (out)
      (write-string
       "<rect x='21' y='20' width='58' height='100' rx='4' fill='#faf4e4' stroke='url(#br-court-gold)' stroke-width='1.5'/>
<rect x='24' y='23' width='52' height='94' rx='2.5' fill='none' stroke='currentColor' stroke-opacity='0.24' stroke-width='0.9'/>
<path d='M 24,70 L 76,70' stroke='url(#br-court-gold)' stroke-width='0.9' stroke-opacity='0.55'/>" out)
      ;; Upper & mirrored lower royal motif
      (let ((emblem
             (case rank
               ;; King: 5-point royal crown + crossed blade
               (13 "<path d='M 33,47 L 36,33 L 43,41 L 50,30 L 57,41 L 64,33 L 67,47 Z' fill='url(#br-court-gold)' stroke='#7a5308' stroke-width='0.9'/>
<rect x='33' y='47' width='34' height='4' rx='1.2' fill='currentColor' fill-opacity='0.85'/>
<circle cx='36' cy='32' r='1.7' fill='#f3d26a'/><circle cx='50' cy='29' r='2' fill='#f3d26a'/><circle cx='64' cy='32' r='1.7' fill='#f3d26a'/>
<path d='M 30,56 L 70,56 L 65,66 L 35,66 Z' fill='currentColor' fill-opacity='0.12' stroke='currentColor' stroke-opacity='0.45' stroke-width='0.9'/>")
               ;; Queen: curved coronet tiara + rosette
               (12 "<path d='M 35,47 Q 42,35 50,31 Q 58,35 65,47 Z' fill='url(#br-court-gold)' stroke='#7a5308' stroke-width='0.9'/>
<path d='M 35,47 Q 50,42 65,47 L 64,51 Q 50,47 36,51 Z' fill='currentColor' fill-opacity='0.82'/>
<circle cx='50' cy='30' r='2.3' fill='#fffefb' stroke='#9f700c' stroke-width='0.9'/>
<circle cx='40' cy='37' r='1.7' fill='#fffefb' stroke='#9f700c' stroke-width='0.8'/>
<circle cx='60' cy='37' r='1.7' fill='#fffefb' stroke='#9f700c' stroke-width='0.8'/>
<ellipse cx='50' cy='60' rx='14' ry='5.5' fill='currentColor' fill-opacity='0.12' stroke='url(#br-court-gold)' stroke-width='1'/>")
               ;; Jack: plumed cavalier crest + shield
               (t "<path d='M 36,48 Q 38,35 50,33 Q 62,35 64,48 Z' fill='currentColor' fill-opacity='0.82'/>
<path d='M 50,33 Q 63,25 69,34 Q 61,36 55,39' fill='url(#br-court-gold)' stroke='#7a5308' stroke-width='0.8'/>
<rect x='34' y='47' width='32' height='3.5' rx='1.5' fill='url(#br-court-gold)'/>
<path d='M 39,54 L 61,54 L 58,66 L 50,69 L 42,66 Z' fill='currentColor' fill-opacity='0.14' stroke='currentColor' stroke-opacity='0.5' stroke-width='0.9'/>"))))
        (format out "<g>~a</g><g transform='rotate(180 50 70)'>~a</g>" emblem emblem))
      ;; Central heraldry suit badge
      (format out "<circle cx='50' cy='70' r='13' fill='#fffdf8' stroke='url(#br-court-gold)' stroke-width='1.4'/>
<use href='~a' x='41' y='61' width='18' height='18'/>" sym))))

(defun br-card-svg (card &key mini?)
  "Render a crisp 2.5:3.5 graphical SVG playing card for CARD."
  (let* ((suit (br-card-suit card))
         (rank (br-card-rank card))
         (rlabel (br-rank-label rank))
         (sym (br-suit-sym-id suit))
         (scls (br-suit-css-class suit))
         (fsize (if (= rank 10) 13 15)))
    (with-output-to-string (out)
      (format out "<svg class='br-card-svg ~a~:[~; br-card-mini~]' viewBox='0 0 100 140' xmlns='http://www.w3.org/2000/svg' aria-hidden='true'>"
              scls mini?)
      (write-string
       "<rect x='1.5' y='1.5' width='97' height='137' rx='8' fill='url(#br-card-bg)' stroke='#c5bca8' stroke-width='1.6'/>"
       out)
      ;; Top-left & bottom-right indices
      (format out "<text x='11.5' y='21' text-anchor='middle' font-family='Georgia,serif' font-weight='700' font-size='~d' fill='currentColor'~:[~; letter-spacing='-1'~]>~a</text>~a"
              fsize (= rank 10) rlabel (br-use-pip sym 11.5 31 11))
      (format out "<g transform='rotate(180 50 70)'><text x='11.5' y='21' text-anchor='middle' font-family='Georgia,serif' font-weight='700' font-size='~d' fill='currentColor'~:[~; letter-spacing='-1'~]>~a</text>~a</g>"
              fsize (= rank 10) rlabel (br-use-pip sym 11.5 31 11))
      ;; Center artwork
      (cond
        ((= rank 14) (write-string (br-ace-art suit) out))
        ((>= rank 11) (write-string (br-court-art rank suit) out))
        (t
         (dolist (pt (br-pip-coords rank))
           (write-string (br-use-pip sym (first pt) (second pt) (if (>= rank 9) 16 18) (third pt)) out))))
      (write-string "</svg>" out))))

(defun br-card-back-svg (&key mini?)
  (format nil "<svg class='br-card-svg br-card-back~:[~; br-card-mini~]' viewBox='0 0 100 140' xmlns='http://www.w3.org/2000/svg' aria-hidden='true'>
<rect x='1.5' y='1.5' width='97' height='137' rx='8' fill='#fffdf8' stroke='#c5bca8' stroke-width='1.6'/>
<rect x='7' y='7' width='86' height='126' rx='5' fill='url(#br-back-grad)'/>
<rect x='11' y='11' width='78' height='118' rx='3.5' fill='url(#br-back-pat)' stroke='#d4af37' stroke-width='1.1'/>
<circle cx='50' cy='70' r='15' fill='#162d4d' stroke='#d4af37' stroke-width='1.3'/>
<path d='M 50,58 L 53.5,66.5 L 62,70 L 53.5,73.5 L 50,82 L 46.5,73.5 L 38,70 L 46.5,66.5 Z' fill='#d4af37'/>
</svg>" mini?))

;;; ---------------- CSS Stylesheet ----------------

(defparameter *br-css*
  "
/* Biritch Contract Bridge theme */
.br-wrap{max-width:1160px;margin:0 auto;padding:8px 10px 24px;box-sizing:border-box;font-family:system-ui,-apple-system,Segoe UI,Roboto,sans-serif;color:#1f2937}
.br-wrap *{box-sizing:border-box}

/* 2-color default and 4-color deck custom properties */
.br-wrap{--suit-s:#18181b;--suit-h:#c81e1e;--suit-d:#c81e1e;--suit-c:#18181b;--suit-nt:#1e293b}
.br-wrap.br-four-color{--suit-s:#18181b;--suit-h:#c81e1e;--suit-d:#1d4ed8;--suit-c:#15803d;--suit-nt:#1e293b}
.br-s-s{color:var(--suit-s)}
.br-s-h{color:var(--suit-h)}
.br-s-d{color:var(--suit-d)}
.br-s-c{color:var(--suit-c)}
.br-s-nt{color:var(--suit-nt)}

/* Landing hero */
#br-hero{max-width:920px;margin:12px auto 20px;text-align:center}
.br-hero-banner{background:radial-gradient(circle at 50% 30%,#217346 0%,#12472b 75%,#0c331e 100%);color:#f8fafc;border-radius:18px;padding:28px 20px 26px;border:5px solid #4a2c1a;box-shadow:0 12px 28px rgba(0,0,0,.22);margin-bottom:20px}
.br-hero-fan{display:flex;justify-content:center;align-items:flex-end;margin:0 auto 14px;height:112px}
.br-hero-fan .br-fan-item{width:72px;margin:0 -14px;filter:drop-shadow(0 5px 8px rgba(0,0,0,.35));transition:transform .2s}
.br-hero-fan .br-fan-item:nth-child(1){transform:rotate(-14deg) translateY(8px)}
.br-hero-fan .br-fan-item:nth-child(2){transform:rotate(-7deg) translateY(2px)}
.br-hero-fan .br-fan-item:nth-child(3){transform:rotate(0deg)}
.br-hero-fan .br-fan-item:nth-child(4){transform:rotate(7deg) translateY(2px)}
.br-hero-fan .br-fan-item:nth-child(5){transform:rotate(14deg) translateY(8px)}
.br-title{font-family:Georgia,serif;font-size:clamp(30px,5vw,44px);font-weight:700;margin:0 0 6px;letter-spacing:.02em;color:#fffdf6}
.br-pitch{font-size:16px;color:#d1fae5;margin:0 auto;max-width:560px;line-height:1.45}
.br-live-pill{display:inline-block;margin-top:12px;padding:4px 12px;border-radius:999px;background:rgba(255,255,255,.15);color:#fef3c7;font-size:13px;font-weight:600}

.br-cards-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(270px,1fr));gap:16px;text-align:left;margin-bottom:16px}
.br-panel-card{background:#fff;border:1px solid #e5e7eb;border-radius:14px;padding:20px;box-shadow:0 2px 8px rgba(0,0,0,.05)}
.br-panel-card h2{font-size:19px;font-weight:700;margin:0 0 8px;color:#111827}
.br-note{font-size:13.5px;color:#4b5563;line-height:1.45;margin:10px 0 0}
.br-free{font-size:13px;color:#6b7280;margin:14px 0 0}

/* Buttons */
.br-btn{display:inline-flex;align-items:center;justify-content:center;gap:6px;padding:9px 16px;border-radius:9px;border:1px solid #d1d5db;background:#fff;color:#1f2937;font-size:14px;font-weight:600;cursor:pointer;text-decoration:none;transition:background .15s,border-color .15s,transform .1s}
.br-btn:hover:not(:disabled){background:#f3f4f6;border-color:#9ca3af}
.br-btn:disabled{opacity:.45;cursor:not-allowed}
.br-btn-primary{background:#166534;border-color:#14532d;color:#fff}
.br-btn-primary:hover:not(:disabled){background:#15803d;border-color:#166534}
.br-btn-lg{padding:12px 22px;font-size:16px;border-radius:11px;width:100%}
.br-btn-sm{padding:6px 11px;font-size:12.5px;border-radius:7px}
.br-btn-dark{background:rgba(255,255,255,.12);border-color:rgba(255,255,255,.25);color:#f8fafc}
.br-btn-dark:hover:not(:disabled){background:rgba(255,255,255,.22);border-color:rgba(255,255,255,.45)}
.br-btn-dark.br-active{background:#fbbf24;border-color:#f59e0b;color:#1f2937}

/* Top header bar at table */
.br-topbar{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px;background:#0f2e1d;color:#f8fafc;padding:9px 14px;border-radius:12px 12px 0 0;border:1px solid #1e4d33;border-bottom:none}
.br-top-group{display:flex;flex-wrap:wrap;align-items:center;gap:8px}
.br-badge{display:inline-flex;align-items:center;gap:5px;padding:4px 10px;border-radius:999px;font-size:12.5px;font-weight:700;background:rgba(255,255,255,.13);color:#f8fafc;white-space:nowrap}
.br-badge-vul-none{background:rgba(34,197,94,.22);color:#bbf7d0}
.br-badge-vul-hot{background:rgba(239,68,68,.3);color:#fecaca}
.br-badge-contract{background:#fef3c7;color:#1f2937;font-size:13.5px}
.br-badge-score{background:rgba(255,255,255,.16);color:#fef08a}

/* Green baize felt table */
.br-felt{background:radial-gradient(ellipse at 50% 45%,#22794a 0%,#165b37 58%,#0e3e24 100%);border:6px solid #4a2c1a;border-radius:0 0 18px 18px;box-shadow:inset 0 0 42px rgba(0,0,0,.38),0 12px 30px rgba(0,0,0,.22);padding:12px 12px 16px;color:#f8fafc;position:relative;overflow:hidden}
.br-table-grid{display:grid;grid-template-columns:minmax(72px,145px) 1fr minmax(72px,145px);grid-template-rows:auto minmax(220px,auto) auto;gap:10px;align-items:center}
.br-seat-n{grid-column:1 / 4;grid-row:1;display:flex;flex-direction:column;align-items:center;gap:6px}
.br-seat-w{grid-column:1;grid-row:2;display:flex;flex-direction:column;align-items:center;gap:6px}
.br-center{grid-column:2;grid-row:2;display:flex;flex-direction:column;align-items:center;justify-content:center;min-width:0}
.br-seat-e{grid-column:3;grid-row:2;display:flex;flex-direction:column;align-items:center;gap:6px}
.br-seat-s{grid-column:1 / 4;grid-row:3;display:flex;flex-direction:column;align-items:center;gap:8px;margin-top:4px}

/* Seat plaques */
.br-plaque{display:inline-flex;flex-wrap:wrap;align-items:center;justify-content:center;gap:5px;padding:4px 10px;border-radius:999px;background:rgba(7,26,15,.62);border:1.5px solid rgba(255,255,255,.18);font-size:12.5px;font-weight:600;color:#e5e7eb;max-width:100%}
.br-plaque.br-turn{border-color:#fbbf24;background:rgba(251,191,36,.22);color:#fef3c7;box-shadow:0 0 12px rgba(251,191,36,.35)}
.br-tag{font-size:10.5px;font-weight:700;padding:1px 6px;border-radius:999px;text-transform:uppercase;letter-spacing:.03em}
.br-tag-d{background:#f59e0b;color:#111827}
.br-tag-dec{background:#38bdf8;color:#0f172a}
.br-tag-dum{background:#a7f3d0;color:#064e3b}
.br-tag-hcp{background:rgba(255,255,255,.15);color:#fef08a}
.br-tag-vul{background:#dc2626;color:#fff}

/* SVG Playing Cards */
.br-card-svg{display:block;width:100%;height:auto;border-radius:6px;user-select:none}
.br-hand-fan{display:flex;justify-content:center;align-items:flex-end;flex-wrap:nowrap;padding:10px 6px 2px;max-width:100%}
.br-card-btn{appearance:none;border:none;background:transparent;padding:0;margin:0;width:clamp(46px,6.4vw,76px);margin-left:clamp(-24px,-1.6vw,-14px);cursor:pointer;position:relative;transition:transform .14s ease,filter .14s ease;filter:drop-shadow(0 3px 6px rgba(0,0,0,.34));flex-shrink:0}
.br-card-btn:first-child{margin-left:0}
.br-card-btn.br-legal:hover,.br-card-btn.br-legal:focus-visible{transform:translateY(-13px);z-index:20;filter:drop-shadow(0 10px 14px rgba(251,191,36,.48));outline:none}
.br-card-btn.br-legal .br-card-svg{box-shadow:0 0 0 1.5px rgba(251,191,36,.7);border-radius:7px}
.br-card-btn.br-illegal{opacity:.56;cursor:not-allowed;filter:grayscale(.25) drop-shadow(0 2px 4px rgba(0,0,0,.25))}
.br-card-btn.br-static{cursor:default}

.br-hand-north .br-card-btn{width:clamp(40px,5.2vw,62px);margin-left:clamp(-22px,-1.5vw,-12px)}
.br-hand-north .br-card-btn:first-child{margin-left:0}

.br-hand-side{display:flex;flex-wrap:wrap;justify-content:center;max-width:136px;gap:2px}
.br-side-backs{display:flex;align-items:center;justify-content:center}
.br-side-back-item{width:34px;margin-left:-24px;filter:drop-shadow(0 2px 3px rgba(0,0,0,.3))}
.br-side-back-item:first-child{margin-left:0}
.br-side-count{font-size:12px;color:#d1fae5;font-weight:600;margin-top:2px}
.br-side-dummy-card{width:34px;margin-left:-12px;margin-top:2px;filter:drop-shadow(0 2px 3px rgba(0,0,0,.3))}
.br-side-dummy-card:first-child{margin-left:0}

/* Center Trick Mat */
.br-trick-mat{position:relative;width:min(340px,100%);min-height:220px;border-radius:16px;background:rgba(8,32,19,.34);border:1.5px dashed rgba(255,255,255,.18);display:grid;grid-template-columns:1fr 1fr 1fr;grid-template-rows:1fr 1fr 1fr;place-items:center;padding:8px}
.br-trick-slot-n{grid-column:2;grid-row:1}
.br-trick-slot-w{grid-column:1;grid-row:2}
.br-trick-slot-e{grid-column:3;grid-row:2}
.br-trick-slot-s{grid-column:2;grid-row:3}
.br-trick-compass{grid-column:2;grid-row:2;width:44px;height:44px;border-radius:50%;background:rgba(15,46,29,.8);border:1.5px solid rgba(251,191,36,.45);display:flex;align-items:center;justify-content:center;font-size:11px;font-weight:700;color:#fef3c7;letter-spacing:.04em}
.br-trick-card{width:clamp(54px,7vw,70px);filter:drop-shadow(0 4px 8px rgba(0,0,0,.45))}
.br-trick-faded .br-trick-card{opacity:.72}
.br-trick-banner{margin-top:6px;padding:4px 12px;border-radius:999px;background:rgba(7,26,15,.72);color:#fef3c7;font-size:12.5px;font-weight:600;text-align:center}

/* Bidding Area & Bidding Box */
.br-bid-area{width:min(460px,100%);background:rgba(255,253,248,.96);color:#1f2937;border-radius:14px;padding:12px;box-shadow:0 8px 24px rgba(0,0,0,.32);border:1px solid #d6d3c9}
.br-auction-tbl{width:100%;border-collapse:collapse;font-size:13px;margin-bottom:10px;text-align:center}
.br-auction-tbl th{background:#f3f4f6;color:#374151;padding:4px 6px;border-bottom:1px solid #d1d5db;font-weight:700}
.br-auction-tbl td{padding:4px 6px;border-bottom:1px solid #f3f4f6;font-weight:700}
.br-bid-pass-txt{color:#15803d}
.br-bid-dbl-txt{color:#dc2626}
.br-bid-rdbl-txt{color:#1d4ed8}

.br-bid-grid{display:grid;grid-template-columns:repeat(5,1fr);gap:4px;margin-bottom:8px}
.br-bid-btn{appearance:none;border:1px solid #d1d5db;background:#fff;border-radius:6px;padding:5px 2px;font-size:13.5px;font-weight:700;cursor:pointer;min-height:33px;transition:background .12s,transform .08s}
.br-bid-btn:hover:not(:disabled){background:#fef3c7;border-color:#d97706;transform:translateY(-1px)}
.br-bid-btn:disabled{background:#f3f4f6;color:#9ca3af;border-color:#e5e7eb;opacity:.42;cursor:not-allowed}
.br-bid-actions{display:grid;grid-template-columns:2fr 1fr 1fr;gap:6px}
.br-act-pass{background:#15803d;border-color:#166534;color:#fff}
.br-act-pass:hover:not(:disabled){background:#16a34a}
.br-act-dbl{background:#dc2626;border-color:#b91c1c;color:#fff}
.br-act-dbl:hover:not(:disabled){background:#ef4444}
.br-act-rdbl{background:#1d4ed8;border-color:#1e40af;color:#fff}
.br-act-rdbl:hover:not(:disabled){background:#2563eb}
.br-wait-msg{text-align:center;font-size:13.5px;font-weight:600;color:#4b5563;padding:8px 4px}

/* Score Overlay Card */
.br-score-card{width:min(420px,100%);background:#fffdf8;color:#1f2937;border-radius:14px;padding:16px 18px;box-shadow:0 10px 28px rgba(0,0,0,.38);border:2px solid #d4a017;text-align:center}
.br-score-card h3{margin:0 0 6px;font-size:20px;font-family:Georgia,serif;color:#111827}
.br-score-big{font-size:24px;font-weight:800;margin:6px 0}
.br-score-pos{color:#15803d}
.br-score-neg{color:#b91c1c}
.br-score-rows{margin:10px 0 14px;text-align:left;font-size:13px;border-top:1px solid #e5e7eb;padding-top:8px}
.br-score-row{display:flex;justify-content:space-between;padding:2px 0}

/* Last trick popover */
.br-last-trick-box{background:rgba(7,26,15,.86);border:1px solid rgba(251,191,36,.45);border-radius:12px;padding:8px 12px;margin:8px auto 0;max-width:440px;display:flex;flex-wrap:wrap;align-items:center;justify-content:center;gap:10px}
.br-lt-item{display:flex;flex-direction:column;align-items:center;gap:2px;font-size:11px;color:#fef3c7;font-weight:700}
.br-lt-item .br-card-svg{width:46px}

/* Below-table drawer / info bar */
.br-drawer{margin-top:14px;background:#fff;border:1px solid #e5e7eb;border-radius:12px;padding:14px 16px;box-shadow:0 2px 8px rgba(0,0,0,.04)}
.br-drawer-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(240px,1fr));gap:16px}
.br-drawer h3{font-size:14px;font-weight:700;text-transform:uppercase;letter-spacing:.04em;color:#4b5563;margin:0 0 8px}
.br-link-row{display:flex;gap:6px;align-items:center}
.br-link-box{flex:1;min-width:0;padding:6px 9px;border:1px solid #d1d5db;border-radius:7px;font-size:12.5px;font-family:monospace;background:#f9fafb;color:#111827}
.br-seat-list{display:flex;flex-direction:column;gap:6px}
.br-seat-row{display:flex;align-items:center;justify-content:space-between;gap:8px;font-size:13px;padding:5px 8px;background:#f9fafb;border-radius:7px}
.br-notice{background:#fef3c7;color:#92400e;border:1px solid #fcd34d;border-radius:8px;padding:6px 10px;font-size:13px;font-weight:600;margin-bottom:8px;text-align:center}

/* Games lobby */
.br-games-box{max-width:860px;margin:12px auto;background:#fff;border:1px solid #e5e7eb;border-radius:14px;padding:18px;box-shadow:0 4px 14px rgba(0,0,0,.06)}
.br-games-tbl{width:100%;border-collapse:collapse;font-size:13.5px;margin-top:10px}
.br-games-tbl th{text-align:left;padding:7px 8px;border-bottom:2px solid #e5e7eb;color:#4b5563;font-size:12px;text-transform:uppercase}
.br-games-tbl td{padding:8px;border-bottom:1px solid #f3f4f6;vertical-align:middle}

/* Mobile responsiveness (zero horizontal overflow at 390px) */
@media (max-width: 680px) {
  .br-wrap{padding:4px 4px 16px}
  .br-topbar{padding:7px 8px;gap:5px}
  .br-badge{padding:3px 7px;font-size:11.5px}
  .br-felt{padding:8px 4px 12px;border-width:4px}
  .br-table-grid{grid-template-columns:56px 1fr 56px;grid-template-rows:auto auto auto;gap:4px}
  .br-plaque{padding:3px 6px;font-size:11px;gap:3px}
  .br-side-back-item{width:24px;margin-left:-18px}
  .br-side-dummy-card{width:24px;margin-left:-10px}
  .br-hand-fan{padding:6px 2px 2px}
  .br-card-btn{width:46px;margin-left:-21px}
  .br-card-btn:first-child{margin-left:0}
  .br-hand-north .br-card-btn{width:40px;margin-left:-18px}
  .br-hand-north .br-card-btn:first-child{margin-left:0}
  .br-trick-mat{min-height:175px;padding:4px}
  .br-trick-card{width:48px}
  .br-bid-area{padding:8px 6px}
  .br-bid-btn{font-size:12px;min-height:30px;padding:3px 1px}
  .br-hero-fan .br-fan-item{width:54px;margin:0 -12px}
  .br-hero-banner{padding:20px 12px}
}
")

;;; ---------------- Gendl Table, Seats & Registry ----------------

(defparameter *br-max-tables* 400)
(defparameter *br-max-names* 4000)
(defparameter *br-idle-seconds* (* 24 3600))
(defvar *br-tables* (make-hash-table :test 'equal))
(defvar *br-names* (make-hash-table :test 'equal))
(defvar *br-last-prune* 0)

(defun br-remember-name (visitor name)
  (when (and (br-valid-key? visitor) (stringp name))
    (let ((clean (string-trim " " name)))
      (when (plusp (length clean))
        (let ((trimmed (subseq clean 0 (min 24 (length clean)))))
          (br-with-lock
            (when (>= (hash-table-count *br-names*) *br-max-names*)
              (clrhash *br-names*))
            (unless (equal trimmed (gethash visitor *br-names*))
              (setf (gethash visitor *br-names*) trimmed)
              t)))))))

(defun br-holder-name (holder &optional computer?)
  (cond (computer? "Computer")
        ((null holder) "Open")
        ((string= holder "computer") "Computer")
        (t (or (br-with-lock (gethash holder *br-names*)) "Player"))))

(define-object br-seat ()
  :input-slots (seat)
  :computed-slots
  ((holder nil :settable)
   (computer? nil :settable)
   (last-seen 0 :settable)))

(defmacro br-with-self-lock (&body body)
  `(bt:with-recursive-lock-held ((the tbl-lock)) ,@body))

(define-object br-table ()
  :input-slots (name)
  :computed-slots
  ((tbl-lock (bt:make-recursive-lock "biritch-table"))
   (board-no 1 :settable)
   (dealer (br-board-dealer (the board-no)))
   (vul (br-board-vul (the board-no)))
   (hands nil :settable)
   (initial-hands nil :settable)
   (calls nil :settable)
   (phase :waiting :settable)           ; :waiting :bidding :playing :passed-out :scored
   (contract nil :settable)
   (current-trick nil :settable)        ; list of (seat . card) in play order
   (completed-tricks nil :settable)     ; list of (:plays ((s . c)...) :winner s)
   (ns-tricks 0 :settable)
   (ew-tricks 0 :settable)
   (turn nil :settable)
   (hand-result nil :settable)
   (ns-score 0 :settable)
   (ew-score 0 :settable)
   (hand-history nil :settable)
   (generation 0 :settable)
   (bot-busy? nil :settable)
   (last-watched (get-universal-time) :settable)
   (moved-at nil :settable)
   (watchers nil :settable)
   (all-seated? (every (lambda (s) (the-object s holder)) (list-elements (the seats))))
   (dummy-exposed? (and (member (the phase) '(:playing :scored))
                        (or (not (null (the completed-tricks)))
                            (not (null (the current-trick)))))))
  :objects
  ((seats :type 'br-seat :sequence (:size 4)
          :seat (nth (the-child index) *br-seats*)))
  :functions
  ((seat-obj (seat)
     (find seat (list-elements (the seats)) :key (lambda (s) (the-object s seat))))
   (seat-of (visitor)
     (and visitor
          (let ((s (find visitor (list-elements (the seats))
                         :key (lambda (x) (the-object x holder)) :test #'equal)))
            (and s (the-object s seat)))))
   (human-count ()
     (count-if (lambda (s) (and (the-object s holder) (not (the-object s computer?))))
               (list-elements (the seats))))
   (seated-count ()
     (count-if (lambda (s) (the-object s holder)) (list-elements (the seats))))
   (effective-controller (seat)
     (case (the phase)
       (:bidding seat)
       (:playing
        (let* ((c (the contract))
               (dec (getf c :declarer))
               (dum (getf c :dummy)))
          (cond ((or (eq seat dec) (eq seat dum))
                 (let ((dec-obj (the (seat-obj dec)))
                       (dum-obj (the (seat-obj dum))))
                   (if (and dec-obj dum-obj
                            (the-object dec-obj computer?)
                            (the-object dum-obj holder)
                            (not (the-object dum-obj computer?)))
                       dum
                       dec)))
                (t seat))))
       (t nil)))
   (computer-to-act? ()
     (when (and (the all-seated?)
                (member (the phase) '(:bidding :playing))
                (the turn))
       (let* ((ctrl (the (effective-controller (the turn))))
              (so (and ctrl (the (seat-obj ctrl)))))
         (and so (the-object so computer?) t))))
   (visitor-may-act? (visitor)
     (let ((my-seat (the (seat-of visitor))))
       (and my-seat
            (the all-seated?)
            (member (the phase) '(:bidding :playing))
            (the turn)
            (eq my-seat (the (effective-controller (the turn)))))))
   (hand-visible-to? (seat visitor)
     (let ((my-seat (the (seat-of visitor)))
           (ph (the phase)))
       (cond ((member ph '(:scored :passed-out)) t)
             ((and my-seat (eq seat my-seat)) t)
             ((eq ph :playing)
              (let* ((c (the contract))
                     (dec (getf c :declarer))
                     (dum (getf c :dummy)))
                (or (and (eq seat dum) (the dummy-exposed?))
                    (and my-seat (eq seat dec) (eq my-seat (the (effective-controller dec))))
                    (and my-seat (eq seat dum) (eq my-seat (the (effective-controller dum)))))))
             (t nil))))
   (deal-raw! (board-no)
     (let ((dealt (br-deal-hands)))
       (the (set-slot! :generation (1+ (the generation))))
       (the (set-slot! :board-no board-no))
       (the (set-slot! :hands dealt))
       (the (set-slot! :initial-hands (mapcar (lambda (kv) (cons (car kv) (copy-list (cdr kv)))) dealt)))
       (the (set-slot! :calls nil))
       (the (set-slot! :contract nil))
       (the (set-slot! :current-trick nil))
       (the (set-slot! :completed-tricks nil))
       (the (set-slot! :ns-tricks 0))
       (the (set-slot! :ew-tricks 0))
       (the (set-slot! :hand-result nil))
       (the (set-slot! :phase (if (the all-seated?) :bidding :waiting)))
       (the (set-slot! :turn (br-board-dealer board-no)))
       (the (set-slot! :moved-at (get-universal-time)))))
   (ensure-started-raw! ()
     (when (and (the all-seated?) (eq (the phase) :waiting))
       (if (null (the hands))
           (the (deal-raw! (the board-no)))
           (progn
             (the (set-slot! :phase :bidding))
             (the (set-slot! :turn (br-board-dealer (the board-no))))))))
   (apply-bid-raw! (seat bid)
     (when (and (eq (the phase) :bidding)
                (br-legal-bid? (the dealer) (the calls) seat bid))
       (let* ((new-calls (append (the calls) (list (cons seat bid))))
              (ast (br-auction-state (the dealer) new-calls)))
         (the (set-slot! :calls new-calls))
         (the (set-slot! :moved-at (get-universal-time)))
         (ecase (getf ast :status)
           (:bidding
            (the (set-slot! :turn (getf ast :turn))))
           (:passed-out
            (the (set-slot! :phase :passed-out))
            (the (set-slot! :turn nil))
            (the (set-slot! :hand-result (list :passed-out t :summary "Passed out (0)")))
            (the (set-slot! :hand-history
                            (append (the hand-history)
                                    (list (list :board (the board-no)
                                                :contract "Passed out"
                                                :result "0"
                                                :ns-delta 0 :ew-delta 0))))))
           (:contract
            (let ((c (getf ast :contract)))
              (the (set-slot! :contract c))
              (the (set-slot! :phase :playing))
              (the (set-slot! :turn (br-next-seat (getf c :declarer)))))))
         :ok)))
   (apply-play-raw! (seat card)
     (when (and (eq (the phase) :playing)
                (eq seat (the turn)))
       (let* ((hands (the hands))
              (hand (cdr (assoc seat hands)))
              (legal (br-legal-cards hand (the current-trick))))
         (when (member card legal :test #'equal)
           (let* ((new-hand (remove card hand :test #'equal :count 1))
                  (new-hands (mapcar (lambda (kv)
                                       (if (eq (car kv) seat) (cons seat new-hand) kv))
                                     hands))
                  (plays (append (the current-trick) (list (cons seat card)))))
             (the (set-slot! :hands new-hands))
             (the (set-slot! :moved-at (get-universal-time)))
             (if (< (length plays) 4)
                 (progn
                   (the (set-slot! :current-trick plays))
                   (the (set-slot! :turn (br-next-seat seat))))
                 (let* ((strain (getf (the contract) :strain))
                        (winner (br-trick-winner plays strain))
                        (done (append (the completed-tricks)
                                      (list (list :plays plays :winner winner))))
                        (ns (+ (the ns-tricks) (if (eq (br-side winner) :ns) 1 0)))
                        (ew (+ (the ew-tricks) (if (eq (br-side winner) :ew) 1 0))))
                   (the (set-slot! :current-trick nil))
                   (the (set-slot! :completed-tricks done))
                   (the (set-slot! :ns-tricks ns))
                   (the (set-slot! :ew-tricks ew))
                   (if (< (length done) 13)
                       (the (set-slot! :turn winner))
                       (let* ((c (the contract))
                              (dec-side (br-side (getf c :declarer)))
                              (dec-tricks (if (eq dec-side :ns) ns ew))
                              (vul? (br-vulnerable-p (the vul) dec-side))
                              (res (br-score-contract (getf c :level) (getf c :strain)
                                                      (getf c :doubled) vul? dec-tricks))
                              (dscore (getf res :declarer-score))
                              (ns-delta (cond ((and (eq dec-side :ns) (> dscore 0)) dscore)
                                              ((and (eq dec-side :ew) (< dscore 0)) (- dscore))
                                              (t 0)))
                              (ew-delta (cond ((and (eq dec-side :ew) (> dscore 0)) dscore)
                                              ((and (eq dec-side :ns) (< dscore 0)) (- dscore))
                                              (t 0))))
                         (the (set-slot! :phase :scored))
                         (the (set-slot! :turn nil))
                         (the (set-slot! :hand-result (append res (list :ns-delta ns-delta :ew-delta ew-delta))))
                         (the (set-slot! :ns-score (+ (the ns-score) ns-delta)))
                         (the (set-slot! :ew-score (+ (the ew-score) ew-delta)))
                         (the (set-slot! :hand-history
                                         (append (the hand-history)
                                                 (list (list :board (the board-no)
                                                             :contract (br-contract-label c)
                                                             :result (getf res :summary)
                                                             :ns-delta ns-delta
                                                             :ew-delta ew-delta))))))))))
           :ok))))
   (maybe-bot-step! ()
     (let ((launch nil))
       (br-with-self-lock
         (when (and (the (computer-to-act?)) (not (the bot-busy?)))
           (the (set-slot! :bot-busy? t))
           (setf launch (the generation))))
       (when launch
         (let ((tbl self)
               (gen launch))
           (bt:make-thread
            (lambda ()
              (unwind-protect
                   (loop
                     (let ((delay *br-bot-delay*))
                       (when (and (numberp delay) (> delay 0))
                         (let ((extra (if (and (eq (the-object tbl phase) :playing)
                                               (null (the-object tbl current-trick))
                                               (the-object tbl completed-tricks))
                                          (* 2.2 delay)
                                          delay)))
                           (sleep extra))))
                     (let ((acted nil))
                       (bt:with-recursive-lock-held ((the-object tbl tbl-lock))
                         (when (and (= gen (the-object tbl generation))
                                    (the-object tbl (computer-to-act?)))
                           (let ((ph (the-object tbl phase))
                                 (seat (the-object tbl turn)))
                             (cond
                               ((eq ph :bidding)
                                (let* ((hand (cdr (assoc seat (the-object tbl hands))))
                                       (bid (br-ai-choose-bid hand (the-object tbl dealer)
                                                              (the-object tbl calls) seat)))
                                  (setf acted (eq :ok (the-object tbl (apply-bid-raw! seat bid))))))
                               ((eq ph :playing)
                                (let* ((hand (cdr (assoc seat (the-object tbl hands))))
                                       (strain (getf (the-object tbl contract) :strain))
                                       (card (br-ai-choose-card hand strain
                                                                (the-object tbl current-trick) seat)))
                                  (setf acted (eq :ok (the-object tbl (apply-play-raw! seat card))))))))))
                       (unless acted (return))
                       (the-object tbl (notify!))))
                (bt:with-recursive-lock-held ((the-object tbl tbl-lock))
                  (the-object tbl (set-slot! :bot-busy? nil)))
                (ignore-errors (the-object tbl (notify!)))))
            :name (format nil "biritch-bot-~a" (the name)))))))
   (watch! (page)
     (br-with-self-lock
       (the (set-slot! :last-watched (get-universal-time)))
       (unless (member page (the watchers))
         (the (set-slot! :watchers (cons page (the watchers))))))
     :ok)
   (unwatch! (page)
     (br-with-self-lock
       (the (set-slot! :watchers (remove page (the watchers)))))
     :ok)
   (notify! ()
     (let ((ws (br-with-self-lock (copy-list (the watchers)))))
       (dolist (pg ws)
         (unless (and (not (ignore-errors (the-object pg (clear-now?))))
                      (ignore-errors (the-object pg (sync!)) (sheet-changed! pg) t))
           (br-with-self-lock
             (the (set-slot! :watchers (remove pg (the watchers)))))))))
   (touch! (visitor)
     (br-with-self-lock
       (the (set-slot! :last-watched (get-universal-time)))
       (let ((s (and visitor (find visitor (list-elements (the seats))
                                   :key (lambda (x) (the-object x holder)) :test #'equal))))
         (when s (the-object s (set-slot! :last-seen (get-universal-time)))))))
   (setup-solo! (visitor)
     (br-with-self-lock
       (dolist (s (list-elements (the seats)))
         (if (eq (the-object s seat) :south)
             (progn (the-object s (set-slot! :holder visitor))
                    (the-object s (set-slot! :computer? nil))
                    (the-object s (set-slot! :last-seen (get-universal-time))))
             (progn (the-object s (set-slot! :holder "computer"))
                    (the-object s (set-slot! :computer? t))
                    (the-object s (set-slot! :last-seen (get-universal-time))))))
       (the (set-slot! :ns-score 0))
       (the (set-slot! :ew-score 0))
       (the (set-slot! :hand-history nil))
       (the (deal-raw! 1)))
     (the (notify!))
     (the (maybe-bot-step!))
     :ok)
   (take-seat! (visitor seat)
     (let ((res
            (br-with-self-lock
              (let ((so (the (seat-obj seat))))
                (cond
                  ((null so) :invalid)
                  ((and (the-object so holder)
                        (not (the-object so computer?))
                        (not (equal (the-object so holder) visitor)))
                   :taken)
                  (t
                   (dolist (s (list-elements (the seats)))
                     (when (and (equal (the-object s holder) visitor) (not (eq s so)))
                       (the-object s (set-slot! :holder nil))
                       (the-object s (set-slot! :computer? nil))))
                   (the-object so (set-slot! :holder visitor))
                   (the-object so (set-slot! :computer? nil))
                   (the-object so (set-slot! :last-seen (get-universal-time)))
                   (the (ensure-started-raw!))
                   :ok))))))
       (when (eq res :ok)
         (the (notify!))
         (the (maybe-bot-step!)))
       res))
   (leave-seat! (visitor)
     (br-with-self-lock
       (dolist (s (list-elements (the seats)))
         (when (equal (the-object s holder) visitor)
           (the-object s (set-slot! :holder nil))
           (the-object s (set-slot! :computer? nil)))))
     (the (notify!))
     :ok)
   (toggle-computer! (seat)
     (let ((res
            (br-with-self-lock
              (let ((so (the (seat-obj seat))))
                (cond
                  ((null so) :invalid)
                  ((the-object so computer?)
                   (the-object so (set-slot! :holder nil))
                   (the-object so (set-slot! :computer? nil))
                   (the (set-slot! :generation (1+ (the generation))))
                   :ok)
                  ((null (the-object so holder))
                   (the-object so (set-slot! :holder "computer"))
                   (the-object so (set-slot! :computer? t))
                   (the-object so (set-slot! :last-seen (get-universal-time)))
                   (the (ensure-started-raw!))
                   :ok)
                  (t :taken))))))
       (when (eq res :ok)
         (the (notify!))
         (the (maybe-bot-step!)))
       res))
   (fill-computers! ()
     (br-with-self-lock
       (dolist (s (list-elements (the seats)))
         (when (null (the-object s holder))
           (the-object s (set-slot! :holder "computer"))
           (the-object s (set-slot! :computer? t))
           (the-object s (set-slot! :last-seen (get-universal-time)))))
       (the (ensure-started-raw!)))
     (the (notify!))
     (the (maybe-bot-step!))
     :ok)
   (bid! (visitor bid)
     (let ((res
            (br-with-self-lock
              (cond
                ((not (the (visitor-may-act? visitor))) :not-your-turn)
                ((not (eq (the phase) :bidding)) :wrong-phase)
                (t (or (the (apply-bid-raw! (the turn) bid)) :illegal))))))
       (when (eq res :ok)
         (the (notify!))
         (the (maybe-bot-step!)))
       res))
   (play! (visitor card)
     (let ((res
            (br-with-self-lock
              (cond
                ((not (the (visitor-may-act? visitor))) :not-your-turn)
                ((not (eq (the phase) :playing)) :wrong-phase)
                (t (or (the (apply-play-raw! (the turn) card)) :illegal))))))
       (when (eq res :ok)
         (the (notify!))
         (the (maybe-bot-step!)))
       res))
   (next-deal! ()
     (br-with-self-lock
       (the (deal-raw! (1+ (the board-no)))))
     (the (notify!))
     (the (maybe-bot-step!))
     :ok)
   (new-match! ()
     (br-with-self-lock
       (the (set-slot! :ns-score 0))
       (the (set-slot! :ew-score 0))
       (the (set-slot! :hand-history nil))
       (the (deal-raw! 1)))
     (the (notify!))
     (the (maybe-bot-step!))
     :ok)
   (snapshot ()
     (br-with-self-lock
       (list (the board-no)
             (the phase)
             (the turn)
             (length (the calls))
             (length (the current-trick))
             (length (the completed-tricks))
             (the ns-score)
             (the ew-score)
             (the generation)
             (mapcar (lambda (s)
                       (list (the-object s seat)
                             (the-object s holder)
                             (the-object s computer?)
                             (br-holder-name (the-object s holder) (the-object s computer?))))
                     (list-elements (the seats))))))))

(defun br-table-keep? (tbl now)
  (< (- now (the-object tbl last-watched)) *br-idle-seconds*))

(defun br-prune-tables (&optional (room 0))
  "Call with *br-lock* held."
  (let ((now (get-universal-time)) (dead nil))
    (maphash (lambda (k v) (unless (br-table-keep? v now) (push k dead))) *br-tables*)
    (dolist (k dead) (remhash k *br-tables*))
    (let ((excess (- (+ (hash-table-count *br-tables*) room) *br-max-tables*)))
      (when (plusp excess)
        (let ((all nil))
          (maphash (lambda (k v) (push (cons k (the-object v last-watched)) all)) *br-tables*)
          (setf all (sort all #'< :key #'cdr))
          (loop repeat excess for e in all do (remhash (car e) *br-tables*)))))
    (setf *br-last-prune* now)))

(defun br-find-table (name)
  (let ((clean (br-clean-name name)))
    (br-with-lock
      (when (> (- (get-universal-time) *br-last-prune*) 60)
        (br-prune-tables 0))
      (or (gethash clean *br-tables*)
          (progn
            (br-prune-tables 1)
            (let ((tbl (make-object 'br-table :name clean)))
              (the-object tbl (set-slot! :last-watched (get-universal-time)))
              (setf (gethash clean *br-tables*) tbl)))))))

(defun br-fresh-table-name ()
  (br-with-lock
    (loop for n = (br-random-table-name)
          unless (gethash n *br-tables*) return n)))

(defun br-live-tables ()
  (let ((out nil) (now (get-universal-time)))
    (br-with-lock
      (maphash (lambda (k tbl)
                 (when (and (< (- now (the-object tbl last-watched)) 3600)
                            (plusp (the-object tbl (human-count))))
                   (push (cons k tbl) out)))
               *br-tables*))
    (sort out #'> :key (lambda (e) (or (the-object (cdr e) moved-at)
                                       (the-object (cdr e) last-watched))))))

(defun br-live-counts ()
  (let ((people 0) (tables 0))
    (dolist (e (br-live-tables) (values people tables))
      (incf tables)
      (incf people (the-object (cdr e) (human-count))))))

(defun br-games-key ()
  (mapcar (lambda (e)
            (let ((tbl (cdr e)))
              (list (car e)
                    (the-object tbl board-no)
                    (the-object tbl phase)
                    (the-object tbl (seated-count))
                    (the-object tbl (human-count)))))
          (br-live-tables)))

;;; ---------------- Parenscript Client Script ----------------

(defparameter *br-page-body-js*
  (br-ps
   '(progn
     (defun safe-get (st k)
       (ps:try (or (ps:chain st (get-item k)) "") (:catch (x) "")))
     (defun safe-set (st k v)
       (ps:try (ps:chain st (set-item k v)) (:catch (x) nil)))
     (defun safe-rem (st k)
       (ps:try (ps:chain st (remove-item k)) (:catch (x) nil)))
     (defun set-input (id v fire?)
       (let ((e (ps:chain document (get-element-by-id id))))
         (when e
           (unless (eql (ps:@ e value) v)
             (setf (ps:@ e value) v)
             (when fire?
               (ps:chain e (dispatch-event (ps:new (-event "change")))))))))
     (defun gen-key ()
       (let ((k "")
             (chars "abcdefghijklmnopqrstuvwxyz0123456789"))
         (ps:try
          (let ((a (ps:new (-uint8-array 16))))
            (ps:chain crypto (get-random-values a))
            (dotimes (i 16) (setf k (+ k (aref chars (rem (aref a i) 36))))))
          (:catch (x)
            (dotimes (i 16)
              (setf k (+ k (aref chars (ps:chain -math (floor (* (ps:chain -math (random)) 36)))))))))
         k))
     (defun link-for (tt)
       (let ((q (ps:new (-u-r-l-search-params (ps:@ location search)))))
         (cond ((ps:chain q (get "d"))
                (+ (ps:@ location origin) "/prompt-lab/d/" (ps:chain q (get "d"))
                   "?d=" (ps:chain q (get "d")) "&table=" tt))
               ((ps:chain q (get "session"))
                (+ (ps:@ location origin) "/prompt-lab/app?session=" (ps:chain q (get "session"))
                   "&table=" tt))
               (t
                (+ (ps:@ location origin) "/biritch?"
                   (if (ps:chain q (get "backend"))
                       (+ "backend=" (encode-u-r-i-component (ps:chain q (get "backend"))) "&")
                       "")
                   "table=" tt)))))
     (defun sync-ui ()
       (let* ((active (ps:chain document (query-selector "[data-br-table]")))
              (hero (ps:chain document (get-element-by-id "br-hero")))
              (root (ps:chain document (get-element-by-id "br-root")))
              (tt (and active (ps:chain active (get-attribute "data-br-table")))))
         (when hero
           (setf (ps:@ hero style display) (if (and active tt (> (ps:@ tt length) 0)) "none" "")))
         (when (and tt (> (ps:@ tt length) 0))
           (safe-set local-storage "biritch-table" tt)
           (let ((lb (ps:chain document (query-selector ".br-link-box")))
                 (l (link-for tt)))
             (when (and lb (not (eql (ps:@ lb value) l)))
               (setf (ps:@ lb value) l))
             (when (and (ps:@ history replace-state) (not (eql (ps:@ location href) l)))
               (ps:try (ps:chain history (replace-state (ps:@ history state) "" l))
                       (:catch (x) nil)))))
         (when root
           (let ((fc (eql (safe-get local-storage "biritch-4color") "1"))
                 (btn (ps:chain document (get-element-by-id "br-4c-btn"))))
             (if fc
                 (ps:chain root class-list (add "br-four-color"))
                 (ps:chain root class-list (remove "br-four-color")))
             (when btn
               (if fc
                   (ps:chain btn class-list (add "br-active"))
                   (ps:chain btn class-list (remove "br-active"))))))
         (setf (ps:@ document title)
               (if (ps:chain document (query-selector ".br-my-turn"))
                   "Your turn - Biritch"
                   "Biritch - Contract Bridge"))))
     (defun ensure-keys ()
       (let ((k (safe-get local-storage "biritch-visitor")))
         (when (or (not k) (not (ps:chain (ps:regex "/^[a-z0-9]{16}$/") (test k))))
           (setf k (gen-key))
           (safe-set local-storage "biritch-visitor" k))
         (set-input (ps:@ ids key) k nil)
         (set-input (ps:@ ids act) k nil)
         k))
     (setf (ps:@ window br-copy-link)
           (lambda ()
             (let ((e (ps:chain document (query-selector ".br-link-box"))))
               (when e
                 (ps:chain e (select))
                 (ps:try
                  (if (ps:@ navigator clipboard)
                      (ps:chain navigator clipboard (write-text (ps:@ e value)))
                      (ps:chain document (exec-command "copy")))
                  (:catch (x) nil))))))
     (setf (ps:@ window br-toggle-4color)
           (lambda ()
             (let* ((root (ps:chain document (get-element-by-id "br-root")))
                    (now-on (and root (ps:chain root class-list (toggle "br-four-color")))))
               (safe-set local-storage "biritch-4color" (if now-on "1" "0"))
               (let ((btn (ps:chain document (get-element-by-id "br-4c-btn"))))
                 (when btn
                   (if now-on
                       (ps:chain btn class-list (add "br-active"))
                       (ps:chain btn class-list (remove "br-active"))))))))
     (let ((k (ensure-keys))
           (q (ps:new (-u-r-l-search-params (ps:@ location search))))
           (nm (safe-get local-storage "biritch-name")))
       (let ((ne (ps:chain document (get-element-by-id (ps:@ ids name)))))
         (when ne
           (setf (ps:@ ne value) nm)
           (ps:chain ne (add-event-listener
                         "input"
                         (lambda () (safe-set local-storage "biritch-name" (ps:@ ne value)))))))
       (let ((url-t (or (ps:chain q (get "table")) "")))
         (when (> (ps:@ url-t length) 0)
           (set-input (ps:@ ids table) url-t nil))
         (when (eql (typeof gdl-ajax) "function")
           (set-timeout
            (lambda ()
              (ensure-keys)
              (if (> (ps:@ url-t length) 0) (arrive-link) (arrive)))
            200)))
       (let ((root (ps:chain document (get-element-by-id "br-root"))))
         (when (and root (eql (typeof -mutation-observer) "function"))
           (let ((obs (ps:new (-mutation-observer (lambda () (ensure-keys) (sync-ui))))))
             (ps:chain obs (observe root (ps:create "childList" t "subtree" t))))))
       (sync-ui)
       ;; Single lightweight heartbeat interval
       (when (eql (typeof gdl-ajax) "function")
         (set-interval (lambda () (ensure-keys) (poll)) 8000))))))

(defun br-page-js (poll-call arrive-call link-call key-id act-id name-id table-id)
  (format nil "(function(){
function ev(){return {target:document.body,preventDefault:function(){},stopPropagation:function(){}};}
function poll(){var event=ev();~a}
function arrive(){var event=ev();~a}
function arriveLink(){var event=ev();~a}
var ids={key:'~a',act:'~a',name:'~a',table:'~a'};
~a
})();" poll-call arrive-call link-call key-id act-id name-id table-id *br-page-body-js*))

;;; ---------------- HTML Rendering Helpers ----------------

(defun br-bid-html (bid)
  (cond
    ((eq bid :pass) "<span class='br-bid-pass-txt'>Pass</span>")
    ((eq bid :double) "<span class='br-bid-dbl-txt'>X</span>")
    ((eq bid :redouble) "<span class='br-bid-rdbl-txt'>XX</span>")
    ((br-bid-p bid)
     (let ((st (br-bid-strain bid)))
       (format nil "<span class='~a'>~d~a</span>"
               (br-suit-css-class st) (br-bid-level bid) (br-suit-symbol st))))
    (t "")))

(defun br-contract-html (contract)
  (if (null contract)
      "Bidding"
      (let ((st (getf contract :strain)))
        (format nil "<span class='~a'>~d~a</span>~a by ~a"
                (br-suit-css-class st)
                (getf contract :level)
                (br-suit-symbol st)
                (case (getf contract :doubled)
                  (:double " <span class='br-bid-dbl-txt'>X</span>")
                  (:redouble " <span class='br-bid-rdbl-txt'>XX</span>")
                  (t ""))
                (br-esc (br-seat-label (getf contract :declarer)))))))

(defun br-auction-rows (dealer calls)
  "Group auction CALLS into rows ordered W N E S."
  (let* ((order '(:west :north :east :south))
         (lead-blanks (position dealer order))
         (cells (append (make-list lead-blanks :initial-element nil)
                        (mapcar #'cdr calls)))
         (rows nil))
    (loop while cells do
          (let ((row (loop repeat 4 collect (pop cells))))
            (push row rows)))
    (nreverse rows)))

(defun br-render-auction-table (dealer calls)
  (let ((rows (br-auction-rows dealer calls)))
    (with-lhtml-string ()
      (:table :class "br-auction-tbl"
        (:thead (:tr (:th "W") (:th "N") (:th "E") (:th "S")))
        (:tbody
         (if (null rows)
             (htm (:tr (:td :colspan "4" :style "color:#6b7280;font-weight:400"
                            (fmt "Dealer: ~a — awaiting opening call" (br-esc (br-seat-label dealer))))))
             (dolist (row rows)
               (htm (:tr (dolist (cell row)
                           (htm (:td (if cell (str (br-bid-html cell)) (str "&nbsp;"))))))))))))))

(defun br-side-dummy-compact (hand)
  "Compact grouped suit-row view of an exposed West/East dummy hand."
  (with-lhtml-string ()
    (:div :style "background:rgba(255,253,248,.94);color:#1f2937;border-radius:8px;padding:4px 6px;font-size:11.5px;font-weight:700;line-height:1.35;max-width:100%;box-shadow:0 3px 8px rgba(0,0,0,.3)"
      (dolist (s *br-display-suits*)
        (let ((cards (br-suit-cards hand s)))
          (htm
           (:div :class (br-suit-css-class s) :style "white-space:nowrap;overflow:hidden;text-overflow:ellipsis"
                 (str (br-suit-symbol s)) " "
                 (str (if cards
                          (format nil "~{~a~^ ~}" (mapcar (lambda (c) (br-rank-label (br-card-rank c))) cards))
                          "—")))))))))

(defun br-hero-fan-html ()
  (let ((cards (list (br-card :spades 14)
                     (br-card :hearts 13)
                     (br-card :diamonds 12)
                     (br-card :clubs 11)
                     (br-card :spades 10))))
    (with-lhtml-string ()
      (:div :class "br-hero-fan"
        (dolist (c cards)
          (htm (:div :class "br-fan-item" (str (br-card-svg c)))))))))

;;; ---------------- Main Prompt Lab Web App ----------------

(define-object app (datastar-mixin prompt-lab:web-app)
  :input-slots
  ((title "Biritch — Contract Bridge")
   (objects nil))
  :computed-slots
  ((use-x-ite? nil)
   (use-x3dom? nil)
   (use-svgpanzoom? nil)
   (additional-header-content
    (string-append (call-next-method)
                   (the datastar-head-content)
                   "<style>#demo-busy-overlay{display:none !important}</style>"))
   (bound-key nil :settable)
   (visitor-id (or (the bound-key)
                   (let ((k (the key-control value)))
                     (and (br-valid-key? k) k))))
   (my-table-name nil :settable)
   (watch-only nil :settable)
   (seen nil :settable)
   (notice "" :settable)
   (show-games nil :settable)
   (games-seen nil :settable)
   (games-message "" :settable)
   (show-last-trick nil :settable)
   (beat 0 :settable)
   (shared (when (the my-table-name) (br-find-table (the my-table-name))))
   (beat-html
    (with-lhtml-string ()
      (:span :style "display:none" :data-beat (format nil "~d" (the beat)))))
   (name-form
    (with-form-string (:class "grid gap-3")
      (str (the (param-field "Your name (optional)" (the name-control))))))
   (join-form
    (with-form-string (:class "grid gap-3")
      (str (the (param-field "Table name" (the table-control))))))
   (body
    (with-lhtml-string ()
      (:div :id "br-root" :class "br-wrap" :data-init (the datastar-stream-attribute)
        (:style (str *br-css*))
        (str *br-svg-defs*)
        ;; Landing Hero (hidden automatically while seated/watching a table)
        (:div :id "br-hero"
          (:div :class "br-hero-banner"
            (str (br-hero-fan-html))
            (:h1 :class "br-title" "Biritch")
            (:p :class "br-pitch"
                "Contract Bridge in your browser — play immediately against computer players, or open a 4-seat table and share the link with friends.")
            (multiple-value-bind (people tables) (br-live-counts)
              (when (plusp people)
                (htm (:span :class "br-live-pill"
                            (fmt "~d ~:*~[people~;person~:;people~] playing at ~d table~:p right now"
                                 people tables))))))
          (:div :class "br-cards-grid"
            (:div :class "br-panel-card"
              (:h2 "Play the computer")
              (:p :class "br-note" :style "margin-top:0;margin-bottom:14px"
                  "Sit South with a computer partner against East-West computer opponents. Full SAYC-inspired bidding, exact Duplicate scoring, and you play both N-S hands whenever your side declares.")
              (:button :type "button" :id "br-play-computer-btn" :class "br-btn br-btn-primary br-btn-lg"
                       :onclick (the (gdl-ajax-call
                                      :function-key :play-computer
                                      :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                       "Play the computer"))
            (:div :class "br-panel-card"
              (:h2 "Play with friends")
              (str (the name-form))
              (:div :style "margin-top:12px"
                (:button :type "button" :id "br-new-table-btn" :class "br-btn br-btn-lg"
                         :onclick (the (gdl-ajax-call
                                        :function-key :new-table
                                        :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                         "New table"))
              (:p :class "br-note" "Creates a 4-seat table with a shareable link. Empty seats can be taken by friends or filled with Computer players at any time.")
              (:details :style "margin-top:12px"
                (:summary :style "cursor:pointer;font-size:13.5px;font-weight:600;color:#374151" "Join a table by name")
                (:div :style "margin-top:8px"
                  (str (the join-form))
                  (:div :style "display:flex;flex-wrap:wrap;gap:6px;margin-top:8px"
                    (dolist (st *br-seats*)
                      (htm (:button :type "button" :class "br-btn br-btn-sm"
                                    :onclick (the (gdl-ajax-call
                                                   :function-key :join-seat
                                                   :arguments (list (br-seat-short st))
                                                   :form-controls (list (the key-control) (the act-key-control)
                                                                        (the name-control) (the table-control))))
                                    (fmt "Sit ~a" (br-seat-label st)))))
                    (:button :type "button" :class "br-btn br-btn-sm"
                             :onclick (the (gdl-ajax-call
                                            :function-key :watch-named
                                            :form-controls (list (the key-control) (the name-control) (the table-control))))
                             "Watch"))))))
          (:div :style "margin-top:8px"
            (:button :type "button" :class "br-btn"
                     :onclick (the (gdl-ajax-call :function-key :show-games!))
                     "Games being played"))
          (:p :class "br-free" "No ads. No account. Nothing to install."))
        ;; Live Games Lobby
        (str (the games-section div))
        ;; Active Bridge Table
        (str (the table-section div))
        ;; Hidden visitor & action key inputs
        (:div :style "display:none"
          (str (the key-control html-string))
          (str (the act-key-control html-string)))
        (str (the beat-section div))
        (:script
         (str (let ((all (list (the key-control) (the act-key-control) (the name-control) (the table-control))))
                (br-page-js
                 (the (gdl-ajax-call :function-key :poll :quiet? t :form-controls (list (the key-control))))
                 (the (gdl-ajax-call :function-key :arrive :quiet? t :form-controls all))
                 (the (gdl-ajax-call :function-key :arrive-by-link :quiet? t :form-controls all))
                 (symbol-name (the key-control id))
                 (symbol-name (the act-key-control id))
                 (symbol-name (the name-control id))
                 (symbol-name (the table-control id)))))))))
   (games-html
    (progn
      (the games-seen)
      (the games-message)
      (if (not (the show-games))
        ""
        (let ((tables (br-live-tables)))
          (with-lhtml-string ()
            (:div :class "br-games-box"
              (:div :style "display:flex;justify-content:space-between;align-items:center;gap:10px"
                (:h2 :style "margin:0;font-size:20px" "Games being played")
                (:button :type "button" :class "br-btn br-btn-sm"
                         :onclick (the (gdl-ajax-call :function-key :hide-games!)) "Close"))
              (when (plusp (length (the games-message)))
                (htm (:div :class "br-notice" :style "margin-top:10px" (str (br-esc (the games-message))))))
              (if (null tables)
                  (htm (:p :class "br-note" "No active tables right now. Start a game against the computer or open a new table!"))
                  (htm
                   (:table :class "br-games-tbl"
                     (:thead (:tr (:th "Table") (:th "Seats") (:th "Board & Status") (:th "Action")))
                     (:tbody
                      (dolist (entry tables)
                        (let* ((tname (car entry))
                               (tbl (cdr entry))
                               (seated (the-object tbl (seated-count)))
                               (humans (the-object tbl (human-count)))
                               (ph (the-object tbl phase))
                               (c (the-object tbl contract)))
                          (htm
                           (:tr
                            (:td (:strong (str (br-esc tname))))
                            (:td (fmt "~d/4 seated (~d human~:p)" seated humans))
                            (:td (fmt "Board ~d · " (the-object tbl board-no))
                                 (if c (str (br-contract-html c))
                                     (str (ecase ph
                                            (:waiting "Waiting")
                                            (:bidding "Bidding")
                                            (:playing "Playing")
                                            (:passed-out "Passed out")
                                            (:scored "Scored")))))
                            (:td
                             (:div :style "display:flex;gap:6px;flex-wrap:wrap"
                               (:button :type "button" :class "br-btn br-btn-sm"
                                        :onclick (the (gdl-ajax-call :function-key :watch-table
                                                                     :arguments (list tname)
                                                                     :form-controls (list (the key-control))))
                                        "Watch")
                               (when (< seated 4)
                                 (htm
                                  (:button :type "button" :class "br-btn br-btn-primary br-btn-sm"
                                           :onclick (the (gdl-ajax-call :function-key :take-open-seat
                                                                        :arguments (list tname)
                                                                        :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                                           "Take seat")))))))))))))))))))
   (table-html
    (progn
      (the seen)
      (the notice)
      (the show-last-trick)
      (let ((tbl (the shared)))
        (if (null tbl)
            ""
            (the (render-table-html tbl)))))))
  :functions
  ((my-seat ()
     (let ((tbl (the shared))
           (me (the visitor-id)))
       (when (and tbl me (not (the watch-only)))
         (the-object tbl (seat-of me)))))
   (key-ok? ()
     (let ((k (the key-control value))
           (b (the bound-key)))
       (cond ((null b)
              (when (br-valid-key? k) (the (set-slot! :bound-key k)))
              (not (null (the bound-key))))
             ((equal k b) t)
             (t (the-object (the key-control) (set-slot! :value b)) nil))))
   (act-ok? ()
     (the (key-ok?))
     (let ((k (the act-key-control value)))
       (the-object (the act-key-control) (set-slot! :value ""))
       (and (stringp k) (the visitor-id) (string= k (the visitor-id)))))
   (register-name! ()
     (let ((me (the visitor-id))
           (n (string-trim " " (or (the name-control value) ""))))
       (when (and me (plusp (length n)))
         (br-remember-name me n))))
   (switch-table! (name)
     (let ((old (the shared)))
       (when (and old (not (equal name (the my-table-name))))
         (the-object old (unwatch! self))))
     (the (set-slot! :my-table-name name)))
   (sync! ()
     (let* ((tbl (the shared))
            (snap (and tbl (the-object tbl (snapshot)))))
       (unless (equal snap (the seen))
         (the (set-slot! :seen snap)))))
   (session-clean-up ()
     (ignore-errors
       (let ((tbl (the shared)))
         (when tbl (the-object tbl (unwatch! self)))))
     nil)
   ;; ---------------- Rendering Methods ----------------
   (render-seat-plaque (tbl seat)
     (let* ((so (the-object tbl (seat-obj seat)))
            (holder (the-object so holder))
            (comp? (the-object so computer?))
            (who (br-holder-name holder comp?))
            (dealer? (eq seat (the-object tbl dealer)))
            (c (the-object tbl contract))
            (dec? (and c (eq seat (getf c :declarer))))
            (dum? (and c (eq seat (getf c :dummy))))
            (turn? (and (member (the-object tbl phase) '(:bidding :playing))
                        (eq seat (the-object tbl turn))))
            (vul? (br-vulnerable-p (the-object tbl vul) (br-side seat)))
            (is-me? (eq seat (the (my-seat))))
            (hand (cdr (assoc seat (the-object tbl hands))))
            (show-hcp? (and hand (the-object tbl (hand-visible-to? seat (the visitor-id))))))
       (with-lhtml-string ()
         (:div :class (format nil "br-plaque~:[~; br-turn~]" turn?)
           (:span (fmt "~a · ~a" (br-seat-short seat) (br-esc (if is-me? "You" who))))
           (when dealer? (htm (:span :class "br-tag br-tag-d" :title "Dealer" "D")))
           (when vul? (htm (:span :class "br-tag br-tag-vul" :title "Vulnerable" "V")))
           (when dec? (htm (:span :class "br-tag br-tag-dec" "Declarer")))
           (when dum? (htm (:span :class "br-tag br-tag-dum" "Dummy")))
           (when show-hcp? (htm (:span :class "br-tag br-tag-hcp" (fmt "~d HCP" (br-hand-hcp hand)))))))))
   (render-hand-cards (tbl seat css-class)
     (let* ((me (the visitor-id))
            (my-seat (the (my-seat)))
            (hand (cdr (assoc seat (the-object tbl hands))))
            (visible? (the-object tbl (hand-visible-to? seat me)))
            (ph (the-object tbl phase))
            (turn (the-object tbl turn))
            (playable-seat? (and (eq ph :playing)
                                 (eq seat turn)
                                 my-seat
                                 (eq my-seat (the-object tbl (effective-controller seat)))))
            (legal (when playable-seat? (br-legal-cards hand (the-object tbl current-trick)))))
       (with-lhtml-string ()
         (:div :class (format nil "br-hand-fan ~a~:[~; br-my-turn~]" css-class playable-seat?)
           (if (null hand)
               (htm (:span :style "font-size:12px;color:#bbf7d0;opacity:.7" "No cards left"))
               (if visible?
                   (dolist (card hand)
                     (let* ((code (br-card-code card))
                            (ok? (and playable-seat? (member card legal :test #'equal)))
                            (cls (cond (ok? "br-card-btn br-legal")
                                       (playable-seat? "br-card-btn br-illegal")
                                       (t "br-card-btn br-static")))
                            (aria (format nil "~a of ~a" (br-rank-label (br-card-rank card))
                                          (string-capitalize (symbol-name (br-card-suit card))))))
                       (if ok?
                           (htm
                            (:button :type "button" :class cls :data-card (br-esc code)
                                     :aria-label (br-esc aria)
                                     :onclick (the (gdl-ajax-call
                                                    :function-key :play-card
                                                    :arguments (list code)
                                                    :form-controls (list (the act-key-control))))
                                     (str (br-card-svg card))))
                           (htm
                            (:button :type "button" :class cls :data-card (br-esc code)
                                     :disabled "disabled" :aria-label (br-esc aria)
                                     (str (br-card-svg card)))))))
                   ;; Hidden opponent/partner cards as neat backs
                   (loop repeat (min 13 (length hand)) do
                         (htm (:div :class "br-card-btn br-static" (str (br-card-back-svg)))))))))))
   (render-side-hand (tbl seat)
     (let* ((me (the visitor-id))
            (hand (cdr (assoc seat (the-object tbl hands))))
            (visible? (the-object tbl (hand-visible-to? seat me))))
       (with-lhtml-string ()
         (if (null hand)
             (htm (:span :class "br-side-count" "0 cards"))
             (if visible?
                 (str (br-side-dummy-compact hand))
                 (htm
                  (:div :class "br-side-backs"
                    (loop repeat (min 5 (length hand)) do
                          (htm (:div :class "br-side-back-item" (str (br-card-back-svg :mini? t))))))
                  (:div :class "br-side-count" (fmt "~d card~:p" (length hand)))))))))
   (render-bidding-box (tbl)
     (let* ((dealer (the-object tbl dealer))
            (calls (the-object tbl calls))
            (turn (the-object tbl turn))
            (my-seat (the (my-seat)))
            (my-turn? (and my-seat (eq my-seat turn) (the-object tbl all-seated?)))
            (dbl-ok? (and my-turn? (br-legal-bid? dealer calls turn :double)))
            (rdbl-ok? (and my-turn? (br-legal-bid? dealer calls turn :redouble))))
       (with-lhtml-string ()
         (:div :class (format nil "br-bid-area~:[~; br-my-turn~]" my-turn?)
           (str (br-render-auction-table dealer calls))
           (if my-turn?
               (htm
                (:div :class "br-bid-grid"
                  (loop for lvl from 1 to 7 do
                        (dolist (st *br-strains*)
                          (let* ((b (list :bid lvl st))
                                 (ok? (br-legal-bid? dealer calls turn b))
                                 (code (br-bid-code b)))
                            (if ok?
                                (htm
                                 (:button :type "button"
                                          :class (format nil "br-bid-btn ~a" (br-suit-css-class st))
                                          :data-bid (br-esc code)
                                          :onclick (the (gdl-ajax-call
                                                         :function-key :make-bid
                                                         :arguments (list code)
                                                         :form-controls (list (the act-key-control))))
                                          (fmt "~d~a" lvl (br-suit-symbol st))))
                                (htm
                                 (:button :type "button"
                                          :class (format nil "br-bid-btn ~a" (br-suit-css-class st))
                                          :data-bid (br-esc code)
                                          :disabled "disabled"
                                          (fmt "~d~a" lvl (br-suit-symbol st)))))))))
                (:div :class "br-bid-actions"
                  (:button :type "button" :class "br-bid-btn br-act-pass" :data-bid "P"
                           :onclick (the (gdl-ajax-call
                                          :function-key :make-bid
                                          :arguments (list "P")
                                          :form-controls (list (the act-key-control))))
                           "Pass")
                  (if dbl-ok?
                      (htm (:button :type "button" :class "br-bid-btn br-act-dbl" :data-bid "X"
                                    :onclick (the (gdl-ajax-call
                                                   :function-key :make-bid
                                                   :arguments (list "X")
                                                   :form-controls (list (the act-key-control))))
                                    "Double"))
                      (htm (:button :type "button" :class "br-bid-btn br-act-dbl" :data-bid "X" :disabled "disabled" "Double")))
                  (if rdbl-ok?
                      (htm (:button :type "button" :class "br-bid-btn br-act-rdbl" :data-bid "XX"
                                    :onclick (the (gdl-ajax-call
                                                   :function-key :make-bid
                                                   :arguments (list "XX")
                                                   :form-controls (list (the act-key-control))))
                                    "Redouble"))
                      (htm (:button :type "button" :class "br-bid-btn br-act-rdbl" :data-bid "XX" :disabled "disabled" "Redouble")))))
               (htm
                (:div :class "br-wait-msg"
                  (fmt "Waiting for ~a to bid..." (br-esc (br-seat-label turn))))))))))
   (render-trick-mat (tbl bottom-seat left-seat top-seat right-seat)
     (let* ((cur (the-object tbl current-trick))
            (done (the-object tbl completed-tricks))
            (last-done (car (last done)))
            (show-faded? (and (null cur) (not (null last-done))))
            (plays (if cur cur (getf last-done :plays)))
            (turn (the-object tbl turn))
            (c (the-object tbl contract))
            (dec (getf c :declarer))
            (dum (getf c :dummy))
            (my-seat (the (my-seat)))
            (banner
             (cond
               (show-faded?
                (format nil "Trick ~d won by ~a — ~a to lead"
                        (length done)
                        (br-seat-label (getf last-done :winner))
                        (if (and my-seat (eq my-seat (the-object tbl (effective-controller turn))))
                            (if (eq turn my-seat) "your" (format nil "~a's (you play)" (br-seat-label turn)))
                            (br-seat-label turn))))
               ((and my-seat (eq my-seat (the-object tbl (effective-controller turn))))
                (if (eq turn my-seat)
                    "Your turn to play"
                    (format nil "Play from ~a (~a)" (br-seat-label turn)
                            (if (eq turn dum) "Dummy" "Partner Declarer"))))
               (t (format nil "~a to play..." (br-seat-label turn))))))
       (flet ((slot-card (seat) (cdr (assoc seat plays))))
         (with-lhtml-string ()
           (:div :class (format nil "br-trick-mat~:[~; br-trick-faded~]" show-faded?)
             (:div :class "br-trick-slot-n"
               (let ((card (slot-card top-seat)))
                 (when card (htm (:div :class "br-trick-card" (str (br-card-svg card)))))))
             (:div :class "br-trick-slot-w"
               (let ((card (slot-card left-seat)))
                 (when card (htm (:div :class "br-trick-card" (str (br-card-svg card)))))))
             (:div :class "br-trick-compass" (str (br-seat-short turn)))
             (:div :class "br-trick-slot-e"
               (let ((card (slot-card right-seat)))
                 (when card (htm (:div :class "br-trick-card" (str (br-card-svg card)))))))
             (:div :class "br-trick-slot-s"
               (let ((card (slot-card bottom-seat)))
                 (when card (htm (:div :class "br-trick-card" (str (br-card-svg card))))))))
           (:div :class "br-trick-banner"
             (str (br-esc banner))
             (when (and my-seat (eq my-seat dum) (eq my-seat (the-object tbl (effective-controller dec))))
               (htm (:span :style "display:block;font-size:11px;color:#bbf7d0;margin-top:2px"
                           "Partner declared — you play the partnership cards"))))))))
   (render-score-card (tbl)
     (let* ((ph (the-object tbl phase))
            (c (the-object tbl contract))
            (res (the-object tbl hand-result)))
       (with-lhtml-string ()
         (:div :class "br-score-card"
           (if (eq ph :passed-out)
               (htm
                (:h3 (fmt "Board ~d — Passed Out" (the-object tbl board-no)))
                (:p :class "br-note" :style "margin-bottom:14px" "All four players passed. No score."))
               (let* ((made? (getf res :made?))
                      (dec (getf c :declarer))
                      (dec-side (br-side dec)))
                 (htm
                  (:h3 (fmt "Board ~d Complete" (the-object tbl board-no)))
                  (:div :style "font-size:15px;font-weight:700;margin-bottom:4px" (str (br-contract-html c)))
                  (:div :class (format nil "br-score-big ~a" (if made? "br-score-pos" "br-score-neg"))
                        (str (br-esc (or (getf res :summary) ""))))
                  (:div :class "br-score-rows"
                    (:div :class "br-score-row"
                      (:span "Tricks won")
                      (:strong (fmt "N-S ~d · E-W ~d" (the-object tbl ns-tricks) (the-object tbl ew-tricks))))
                    (when (plusp (or (getf res :trick-score) 0))
                      (htm (:div :class "br-score-row" (:span "Trick score") (:strong (fmt "+~d" (getf res :trick-score))))))
                    (when (plusp (or (getf res :game-bonus) 0))
                      (htm (:div :class "br-score-row"
                             (:span (str (if (>= (getf res :game-bonus) 300) "Game bonus" "Part-score bonus")))
                             (:strong (fmt "+~d" (getf res :game-bonus))))))
                    (when (plusp (or (getf res :slam-bonus) 0))
                      (htm (:div :class "br-score-row" (:span "Slam bonus") (:strong (fmt "+~d" (getf res :slam-bonus))))))
                    (when (plusp (or (getf res :insult-bonus) 0))
                      (htm (:div :class "br-score-row" (:span "Doubled/Redoubled bonus") (:strong (fmt "+~d" (getf res :insult-bonus))))))
                    (when (plusp (or (getf res :overtrick-score) 0))
                      (htm (:div :class "br-score-row" (:span "Overtricks") (:strong (fmt "+~d" (getf res :overtrick-score))))))
                    (when (plusp (or (getf res :penalty) 0))
                      (htm (:div :class "br-score-row"
                             (:span (fmt "Undertrick penalty to ~a" (if (eq dec-side :ns) "E-W" "N-S")))
                             (:strong (fmt "+~d" (getf res :penalty))))))
                    (:div :class "br-score-row" :style "border-top:1px solid #d1d5db;margin-top:6px;padding-top:6px"
                      (:span "Match score")
                      (:strong (fmt "N-S ~d · E-W ~d" (the-object tbl ns-score) (the-object tbl ew-score))))))))
           (:button :type "button" :class "br-btn br-btn-primary br-btn-lg"
                    :onclick (the (gdl-ajax-call :function-key :next-deal
                                                 :form-controls (list (the act-key-control))))
                    "Next deal")))))
   (render-waiting-box (tbl)
     (let ((seated (the-object tbl (seated-count))))
       (with-lhtml-string ()
         (:div :class "br-score-card"
           (:h3 "Waiting for players")
           (:p :class "br-note" :style "margin-bottom:12px"
               (fmt "~d of 4 seats filled. Share the table link below with friends, or fill open seats with computer players." seated))
           (:button :type "button" :class "br-btn br-btn-primary br-btn-lg"
                    :onclick (the (gdl-ajax-call :function-key :fill-bots
                                                 :form-controls (list (the act-key-control))))
                    "Fill open seats with Computers")))))
   (render-table-html (tbl)
     (let* ((tname (the-object tbl name))
            (ph (the-object tbl phase))
            (vul (the-object tbl vul))
            (c (the-object tbl contract))
            (done (the-object tbl completed-tricks))
            (last-done (car (last done)))
            (bottom-seat (or (the (my-seat)) :south))
            (left-seat (br-next-seat bottom-seat))
            (top-seat (br-partner bottom-seat))
            (right-seat (br-next-seat top-seat)))
       (with-lhtml-string ()
         (:div :data-br-table (br-esc tname) :data-br-phase (br-esc (string-downcase (symbol-name ph)))
           (when (plusp (length (the notice)))
             (htm (:div :class "br-notice" (str (br-esc (the notice))))))
           ;; Top Status Header Bar
           (:div :class "br-topbar"
             (:div :class "br-top-group"
               (:span :style "font-family:Georgia,serif;font-weight:700;font-size:17px;color:#fef3c7" "Biritch")
               (:span :class "br-badge" (fmt "Board ~d" (the-object tbl board-no)))
               (:span :class "br-badge" (fmt "Dealer: ~a" (br-seat-short (the-object tbl dealer))))
               (:span :class (format nil "br-badge ~a" (if (eq vul :none) "br-badge-vul-none" "br-badge-vul-hot"))
                      (str (br-vul-label vul))))
             (:div :class "br-top-group"
               (:span :class "br-badge br-badge-contract" (str (br-contract-html c)))
               (when (member ph '(:playing :scored))
                 (htm (:span :class "br-badge" (fmt "Tricks N-S ~d · E-W ~d"
                                                    (the-object tbl ns-tricks) (the-object tbl ew-tricks)))))
               (:span :class "br-badge br-badge-score"
                      (fmt "Score N-S ~d · E-W ~d" (the-object tbl ns-score) (the-object tbl ew-score))))
             (:div :class "br-top-group"
               (:button :type "button" :id "br-4c-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :onclick "window.brToggle4color()"
                        "4-Color Deck")
               (when last-done
                 (htm
                  (:button :type "button" :id "br-last-trick-btn"
                           :class (format nil "br-btn br-btn-sm br-btn-dark~:[~; br-active~]" (the show-last-trick))
                           :onclick (the (gdl-ajax-call :function-key :toggle-last-trick))
                           "Last Trick")))
               (:button :type "button" :class "br-btn br-btn-sm br-btn-dark"
                        :onclick (the (gdl-ajax-call :function-key :show-games!))
                        "Games")
               (:button :type "button" :class "br-btn br-btn-sm br-btn-dark"
                        :onclick (the (gdl-ajax-call :function-key :leave-table
                                                     :form-controls (list (the act-key-control))))
                        "Lobby")))
           ;; Green Baize Felt Table
           (:div :class "br-felt"
             (:div :class "br-table-grid"
               ;; Top seat (Partner)
               (:div :class "br-seat-n"
                 (str (the (render-seat-plaque tbl top-seat)))
                 (str (the (render-hand-cards tbl top-seat "br-hand-north"))))
               ;; Left seat (LHO)
               (:div :class "br-seat-w"
                 (str (the (render-seat-plaque tbl left-seat)))
                 (str (the (render-side-hand tbl left-seat))))
               ;; Center Mat (Waiting / Bidding / Trick Play / Score Summary)
               (:div :class "br-center"
                 (ecase ph
                   (:waiting (str (the (render-waiting-box tbl))))
                   (:bidding (str (the (render-bidding-box tbl))))
                   (:playing (str (the (render-trick-mat tbl bottom-seat left-seat top-seat right-seat))))
                   ((:passed-out :scored) (str (the (render-score-card tbl))))))
               ;; Right seat (RHO)
               (:div :class "br-seat-e"
                 (str (the (render-seat-plaque tbl right-seat)))
                 (str (the (render-side-hand tbl right-seat))))
               ;; Bottom seat (Player)
               (:div :class "br-seat-s"
                 (str (the (render-seat-plaque tbl bottom-seat)))
                 (str (the (render-hand-cards tbl bottom-seat "br-hand-south")))))
             ;; Optional Last-Trick Peek Box
             (when (and (the show-last-trick) last-done)
               (htm
                (:div :class "br-last-trick-box"
                  (:span :style "font-size:12px;font-weight:700;color:#fef08a"
                         (fmt "Last Trick (#~d, won by ~a):"
                              (length done) (br-seat-label (getf last-done :winner))))
                  (dolist (p (getf last-done :plays))
                    (htm
                     (:div :class "br-lt-item"
                       (:span (str (br-seat-short (car p))))
                       (str (br-card-svg (cdr p) :mini? t)))))))))
           ;; Below-Table Info Drawer (Share link, Seats, Auction Recap, History)
           (:div :class "br-drawer"
             (:div :class "br-drawer-grid"
               ;; Share & Controls
               (:div
                 (:h3 (fmt "Table ~a" (br-esc tname)))
                 (:div :class "br-link-row"
                   (:input :type "text" :readonly "readonly" :class "br-link-box"
                           :aria-label "Shareable table link"
                           :data-table (br-esc tname) :value "")
                   (:button :type "button" :class "br-btn br-btn-sm" :onclick "window.brCopyLink()" "Copy link"))
                 (:div :style "display:flex;flex-wrap:wrap;gap:6px;margin-top:10px"
                   (:button :type "button" :class "br-btn br-btn-sm"
                            :onclick (the (gdl-ajax-call :function-key :next-deal
                                                         :form-controls (list (the act-key-control))))
                            "Next deal")
                   (:button :type "button" :class "br-btn br-btn-sm"
                            :onclick (the (gdl-ajax-call :function-key :new-match
                                                         :form-controls (list (the act-key-control))))
                            "New match")))
               ;; Seats & Human/Computer toggles
               (:div
                 (:h3 "Seats")
                 (:div :class "br-seat-list"
                   (dolist (st *br-seats*)
                     (let* ((so (the-object tbl (seat-obj st)))
                            (h (the-object so holder))
                            (comp? (the-object so computer?))
                            (is-me? (and h (equal h (the visitor-id)))))
                       (htm
                        (:div :class "br-seat-row"
                          (:span (:strong (str (br-seat-label st))) ": "
                                 (str (br-esc (if is-me? "You" (br-holder-name h comp?)))))
                          (:div :style "display:flex;gap:4px"
                            (when (and (not is-me?) (or (null h) comp?))
                              (htm
                               (:button :type "button" :class "br-btn br-btn-sm"
                                        :onclick (the (gdl-ajax-call
                                                       :function-key :sit-here
                                                       :arguments (list (br-seat-short st))
                                                       :form-controls (list (the key-control) (the act-key-control))))
                                        "Sit")))
                            (when (or (null h) comp?)
                              (htm
                               (:button :type "button" :class "br-btn br-btn-sm"
                                        :onclick (the (gdl-ajax-call
                                                       :function-key :toggle-seat-bot
                                                       :arguments (list (br-seat-short st))
                                                       :form-controls (list (the act-key-control))))
                                        (str (if comp? "Open seat" "Add Bot"))))))))))))
               ;; Auction Recap & Score History
               (:div
                 (:h3 "Auction & History")
                 (when (and (the-object tbl calls) (not (eq ph :bidding)))
                   (str (br-render-auction-table (the-object tbl dealer) (the-object tbl calls))))
                 (if (null (the-object tbl hand-history))
                     (htm (:p :class "br-note" :style "margin:0" "Completed hands will be listed here."))
                     (htm
                      (:table :class "br-auction-tbl"
                        (:thead (:tr (:th "#") (:th "Contract") (:th "Result") (:th "N-S") (:th "E-W")))
                        (:tbody
                         (dolist (h (last (the-object tbl hand-history) 6))
                           (htm (:tr
                                 (:td (fmt "~d" (getf h :board)))
                                 (:td (str (br-esc (getf h :contract))))
                                 (:td (str (br-esc (getf h :result))))
                                 (:td (fmt "~d" (getf h :ns-delta)))
                                 (:td (fmt "~d" (getf h :ew-delta)))))))))))))))))
   ;; ---------------- AJAX Action Handlers ----------------
   (arrive ()
     (when (the (key-ok?))
       (the (register-name!))
       (let ((raw (string-trim " " (or (the table-control value) ""))))
         (when (plusp (length raw))
           (the (switch-table! (br-clean-name raw)))
           (let ((tbl (the shared)))
             (the-object tbl (watch! self))
             (the-object tbl (touch! (the visitor-id)))
             (the (sync!))))))
     nil)
   (arrive-by-link ()
     (when (the (key-ok?))
       (the (register-name!))
       (let ((raw (string-trim " " (or (the table-control value) ""))))
         (when (plusp (length raw))
           (the (set-slot! :watch-only nil))
           (the (switch-table! (br-clean-name raw)))
           (let ((tbl (the shared))
                 (me (the visitor-id)))
             (the-object tbl (watch! self))
             (when (and me (null (the-object tbl (seat-of me))))
               (let ((open-seat (find-if (lambda (st) (null (the-object (the-object tbl (seat-obj st)) holder)))
                                         '(:north :east :west :south))))
                 (when open-seat
                   (the-object tbl (take-seat! me open-seat)))))
             (the-object tbl (touch! me))
             (the (sync!))))))
     nil)
   (play-computer ()
     (when (the (key-ok?))
       (the (register-name!))
       (the (set-slot! :watch-only nil))
       (the (set-slot! :show-games nil))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :notice ""))
       (let ((me (the visitor-id))
             (name (br-fresh-table-name)))
         (when me
           (when (the shared) (the-object (the shared) (leave-seat! me)))
           (the (switch-table! name))
           (the-object (the table-control) (set-slot! :value name))
           (let ((tbl (the shared)))
             (the-object tbl (watch! self))
             (the-object tbl (setup-solo! me))
             (the (sync!))))))
     nil)
   (new-table ()
     (when (the (key-ok?))
       (the (register-name!))
       (the (set-slot! :watch-only nil))
       (the (set-slot! :show-games nil))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :notice ""))
       (let ((me (the visitor-id))
             (name (br-fresh-table-name)))
         (when me
           (when (the shared) (the-object (the shared) (leave-seat! me)))
           (the (switch-table! name))
           (the-object (the table-control) (set-slot! :value name))
           (let ((tbl (the shared)))
             (the-object tbl (watch! self))
             (the-object tbl (take-seat! me :south))
             (the (sync!))))))
     nil)
   (join-seat (seat-code)
     (when (the (key-ok?))
       (the (register-name!))
       (let ((seat (br-parse-seat seat-code))
             (name (br-clean-name (the table-control value)))
             (me (the visitor-id)))
         (when (and seat me)
           (the (set-slot! :watch-only nil))
           (the (set-slot! :show-games nil))
           (when (and (the shared) (not (equal name (the my-table-name))))
             (the-object (the shared) (leave-seat! me)))
           (the (switch-table! name))
           (let ((tbl (the shared)))
             (the-object tbl (watch! self))
             (let ((r (the-object tbl (take-seat! me seat))))
               (the (set-slot! :notice (if (eq r :taken) "That seat is taken by another player." ""))))
             (the (sync!))))))
     nil)
   (sit-here (seat-code)
     (when (and (the shared) (the (act-ok?)))
       (let ((seat (br-parse-seat seat-code))
             (me (the visitor-id)))
         (when (and seat me)
           (the (set-slot! :watch-only nil))
           (let ((r (the-object (the shared) (take-seat! me seat))))
             (the (set-slot! :notice (if (eq r :taken) "That seat is taken." ""))))
           (the (sync!)))))
     nil)
   (watch-named ()
     (the (key-ok?))
     (the (register-name!))
     (let ((name (br-clean-name (the table-control value))))
       (the (set-slot! :watch-only t))
       (the (set-slot! :show-games nil))
       (the (switch-table! name))
       (let ((tbl (the shared)))
         (the-object tbl (watch! self))
         (the (set-slot! :notice ""))
         (the (sync!))))
     nil)
   (make-bid (bid-code)
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (let ((bid (br-parse-bid bid-code)))
         (when bid
           (let ((r (the-object (the shared) (bid! (the visitor-id) bid))))
             (the (set-slot! :notice (if (eq r :ok) "" "That bid is not legal right now."))))
           (the (sync!)))))
     nil)
   (play-card (card-code)
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (let ((card (br-parse-card card-code)))
         (when card
           (let ((r (the-object (the shared) (play! (the visitor-id) card))))
             (the (set-slot! :notice (if (eq r :ok) "" "You must follow suit if able."))))
           (the (sync!)))))
     nil)
   (next-deal ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :notice ""))
       (the-object (the shared) (next-deal!))
       (the (sync!)))
     nil)
   (new-match ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :notice ""))
       (the-object (the shared) (new-match!))
       (the (sync!)))
     nil)
   (toggle-seat-bot (seat-code)
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (let ((seat (br-parse-seat seat-code)))
         (when seat
           (the-object (the shared) (toggle-computer! seat))
           (the (sync!)))))
     nil)
   (fill-bots ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (the-object (the shared) (fill-computers!))
       (the (sync!)))
     nil)
   (toggle-last-trick ()
     (the (set-slot! :show-last-trick (not (the show-last-trick))))
     nil)
   (leave-table ()
     (let ((tbl (the shared))
           (me (the visitor-id)))
       (when (and tbl me (the (act-ok?)))
         (the-object tbl (leave-seat! me)))
       (when tbl (the-object tbl (unwatch! self)))
       (the (set-slot! :my-table-name nil))
       (the (set-slot! :watch-only nil))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :notice ""))
       (the (set-slot! :seen nil)))
     nil)
   (show-games! ()
     (the (set-slot! :games-message ""))
     (the (set-slot! :games-seen (br-games-key)))
     (the (set-slot! :show-games t))
     nil)
   (hide-games! ()
     (the (set-slot! :show-games nil))
     nil)
   (watch-table (tname)
     (let ((clean (br-clean-name tname)))
       (when (br-with-lock (gethash clean *br-tables*))
         (the-object (the table-control) (set-slot! :value clean))
         (the (set-slot! :show-games nil))
         (the (watch-named))))
     nil)
   (take-open-seat (tname)
     (when (the (key-ok?))
       (the (register-name!))
       (let* ((clean (br-clean-name tname))
              (tbl (br-with-lock (gethash clean *br-tables*)))
              (me (the visitor-id)))
         (when (and tbl me)
           (let ((open-seat (find-if (lambda (st) (null (the-object (the-object tbl (seat-obj st)) holder)))
                                     '(:north :east :west :south))))
             (if (null open-seat)
                 (progn
                   (the (set-slot! :games-message "All seats at that table are now full. You can still watch."))
                   (the (set-slot! :games-seen (br-games-key))))
                 (progn
                   (when (and (the shared) (not (equal clean (the my-table-name))))
                     (the-object (the shared) (leave-seat! me)))
                   (the-object (the table-control) (set-slot! :value clean))
                   (the (switch-table! clean))
                   (the-object tbl (watch! self))
                   (the (set-slot! :watch-only nil))
                   (the (set-slot! :show-games nil))
                   (the (set-slot! :games-message ""))
                   (the-object tbl (take-seat! me open-seat))
                   (the (sync!))))))))
     nil)
   (poll ()
     (the (set-slot! :beat (1+ (the beat))))
     (when (the show-games)
       (let ((k (br-games-key)))
         (unless (equal k (the games-seen))
           (the (set-slot! :games-seen k)))))
     (when (the shared)
       (let ((tbl (the shared)))
         (the-object tbl (watch! self))
         (the-object tbl (touch! (the visitor-id)))
         (the-object tbl (maybe-bot-step!))
         (the (sync!))))
     (ignore-errors (sheet-changed! self))
     nil))
  :objects
  ((act-key-control :type 'text-form-control :default "" :domain :string)
   (key-control :type 'text-form-control :default "" :domain :string :ajax-submit-on-change? t)
   (name-control :type 'text-form-control :default "" :domain :string :ajax-submit-on-change? t)
   (table-control :type 'text-form-control :default "" :domain :string :ajax-submit-on-change? t)
   (table-section :type 'base-html-div :inner-html (the table-html))
   (games-section :type 'base-html-div :inner-html (the games-html))
   (beat-section :type 'base-html-div :inner-html (the beat-html))))
