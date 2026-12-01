;;; tests.lisp -- Automated test suite for Biritch Contract Bridge.
;;;
;;; Usage:
;;;   (load "/projects/gw/biritch/tests.lisp")
;;;   (biritch-tests:run-all)

(in-package :cl-user)

(defpackage :biritch-tests
  (:use :cl)
  (:export #:run-all))

(in-package :biritch-tests)

(defun ensure-biritch-loaded ()
  (unless (and (find-package :biritch)
               (fboundp (find-symbol "BR-SCORE-CONTRACT" :biritch)))
    (load "/projects/gw/biritch/load.lisp")))

(defun sym (name)
  (or (find-symbol name :biritch)
      (error "Symbol ~a not found in :biritch" name)))

(defun call-br (name &rest args)
  (apply (symbol-function (sym name)) args))

(defvar *pass-count* 0)
(defvar *fail-count* 0)
(defvar *failures* nil)

(defmacro check (desc form)
  `(if ,form
       (incf *pass-count*)
       (progn
         (incf *fail-count*)
         (push (format nil "FAIL: ~a (~s)" ,desc ',form) *failures*))))

(defun test-deal-integrity ()
  (let* ((hands (call-br "BR-DEAL-HANDS"))
         (all (loop for kv in hands append (cdr kv))))
    (check "4 seats dealt" (= 4 (length hands)))
    (check "13 cards per seat" (every (lambda (kv) (= 13 (length (cdr kv)))) hands))
    (check "52 unique cards" (= 52 (length (remove-duplicates all :test #'equal))))
    (dolist (kv hands)
      (let ((h (cdr kv)))
        (check "hand sorted" (equal h (call-br "BR-SORT-HAND" h)))))
    ;; Verify card code round-trip for every card in deck
    (let ((deck (call-br "BR-MAKE-DECK")))
      (check "deck has 52 cards" (= 52 (length deck)))
      (check "card code roundtrip"
             (every (lambda (c)
                      (equal c (call-br "BR-PARSE-CARD" (call-br "BR-CARD-CODE" c))))
                    deck)))))

(defun test-bidding-legality ()
  ;; Passed-out hand
  (let* ((calls '((:north . :pass) (:east . :pass) (:south . :pass) (:west . :pass)))
         (st (call-br "BR-AUCTION-STATE" :north calls)))
    (check "passed-out detected" (eq :passed-out (getf st :status))))
  ;; Escalation & legality
  (let ((calls '((:north . (:bid 1 :hearts)))))
    (check "1S legal over 1H" (call-br "BR-LEGAL-BID?" :north calls :east '(:bid 1 :spades)))
    (check "1D illegal over 1H" (not (call-br "BR-LEGAL-BID?" :north calls :east '(:bid 1 :diamonds))))
    (check "1H illegal over 1H" (not (call-br "BR-LEGAL-BID?" :north calls :east '(:bid 1 :hearts))))
    (check "X legal by opponent" (call-br "BR-LEGAL-BID?" :north calls :east :double))
    (check "XX illegal before X" (not (call-br "BR-LEGAL-BID?" :north calls :east :redouble))))
  ;; Double / Redouble ownership
  (let ((calls '((:north . (:bid 1 :hearts)) (:east . :double))))
    (check "partner cannot double own side" (not (call-br "BR-LEGAL-BID?" :north calls :south :double)))
    (check "partner can redouble" (call-br "BR-LEGAL-BID?" :north calls :south :redouble))
    (check "2C legal over 1H X" (call-br "BR-LEGAL-BID?" :north calls :south '(:bid 2 :clubs))))
  (let ((calls '((:north . (:bid 1 :hearts)) (:east . :pass))))
    (check "partner cannot double own undoubled contract"
           (not (call-br "BR-LEGAL-BID?" :north calls :south :double))))
  ;; Declarer determination: first player on winning side who bid winning strain
  (let* ((calls '((:north . (:bid 1 :spades))
                  (:east . :pass)
                  (:south . (:bid 2 :spades))
                  (:west . :pass)
                  (:north . (:bid 4 :spades))
                  (:east . :pass)
                  (:south . :pass)
                  (:west . :pass)))
         (st (call-br "BR-AUCTION-STATE" :north calls))
         (c (getf st :contract)))
    (check "contract reached" (eq :contract (getf st :status)))
    (check "declarer is North" (eq :north (getf c :declarer)))
    (check "dummy is South" (eq :south (getf c :dummy))))
  ;; Partner raises partner's suit: first bidder of strain is declarer even when partner made final bid
  (let* ((calls '((:north . (:bid 1 :clubs))
                  (:east . :pass)
                  (:south . (:bid 1 :hearts))
                  (:west . :pass)
                  (:north . (:bid 4 :hearts))
                  (:east . :pass)
                  (:south . :pass)
                  (:west . :pass)))
         (st (call-br "BR-AUCTION-STATE" :north calls))
         (c (getf st :contract)))
    (check "South declared 4H despite North bidding 4H" (eq :south (getf c :declarer)))
    (check "North is dummy" (eq :north (getf c :dummy)))))

(defun score-val (level strain doubled vul? tricks)
  (getf (call-br "BR-SCORE-CONTRACT" level strain doubled vul? tricks) :declarer-score))

(defun test-scoring-matrix ()
  ;; Part-scores
  (check "2C NV making 2 = 90" (= 90 (score-val 2 :clubs nil nil 8)))
  (check "2H NV making 3 (+1) = 140" (= 140 (score-val 2 :hearts nil nil 9)))
  (check "1NT Vul making 2 (+1) = 120" (= 120 (score-val 1 :nt nil t 8)))
  ;; Games
  (check "3NT NV making 3 = 400" (= 400 (score-val 3 :nt nil nil 9)))
  (check "3NT Vul making 3 = 600" (= 600 (score-val 3 :nt nil t 9)))
  (check "4S NV making 4 = 420" (= 420 (score-val 4 :spades nil nil 10)))
  (check "4S Vul making 5 (+1) = 650" (= 650 (score-val 4 :spades nil t 11)))
  (check "5D NV making 5 = 400" (= 400 (score-val 5 :diamonds nil nil 11)))
  (check "5C Vul making 5 = 600" (= 600 (score-val 5 :clubs nil t 11)))
  ;; Doubled / Redoubled made + insult + game conversion + overtricks
  (check "2S X NV making 2 = 470 (120+300+50)" (= 470 (score-val 2 :spades :double nil 8)))
  (check "2S X NV making 3 (+1) = 570" (= 570 (score-val 2 :spades :double nil 9)))
  (check "2S X Vul making 3 (+1) = 870 (120+500+50+200)" (= 870 (score-val 2 :spades :double t 9)))
  (check "2C X NV making 2 = 180 (80+50+50)" (= 180 (score-val 2 :clubs :double nil 8)))
  (check "2S XX Vul making 2 = 840 (240+500+100)" (= 840 (score-val 2 :spades :redouble t 8)))
  (check "2S XX Vul making 3 (+1) = 1240" (= 1240 (score-val 2 :spades :redouble t 9)))
  ;; Small & Grand Slams
  (check "6H NV making 6 = 980" (= 980 (score-val 6 :hearts nil nil 12)))
  (check "6H Vul making 6 = 1430" (= 1430 (score-val 6 :hearts nil t 12)))
  (check "6NT NV making 6 = 990" (= 990 (score-val 6 :nt nil nil 12)))
  (check "6NT Vul making 6 = 1440" (= 1440 (score-val 6 :nt nil t 12)))
  (check "7S NV making 7 = 1510" (= 1510 (score-val 7 :spades nil nil 13)))
  (check "7NT Vul making 7 = 2220" (= 2220 (score-val 7 :nt nil t 13)))
  ;; Undertricks: Undoubled
  (check "NV undoubled down 1 = -50" (= -50 (score-val 4 :spades nil nil 9)))
  (check "NV undoubled down 3 = -150" (= -150 (score-val 4 :spades nil nil 7)))
  (check "Vul undoubled down 2 = -200" (= -200 (score-val 4 :spades nil t 8)))
  ;; Undertricks: Doubled NV
  (check "NV X down 1 = -100" (= -100 (score-val 4 :hearts :double nil 9)))
  (check "NV X down 2 = -300" (= -300 (score-val 4 :hearts :double nil 8)))
  (check "NV X down 3 = -500" (= -500 (score-val 4 :hearts :double nil 7)))
  (check "NV X down 4 = -800" (= -800 (score-val 4 :hearts :double nil 6)))
  (check "NV X down 5 = -1100" (= -1100 (score-val 4 :hearts :double nil 5)))
  ;; Undertricks: Doubled Vul
  (check "Vul X down 1 = -200" (= -200 (score-val 4 :hearts :double t 9)))
  (check "Vul X down 2 = -500" (= -500 (score-val 4 :hearts :double t 8)))
  (check "Vul X down 3 = -800" (= -800 (score-val 4 :hearts :double t 7)))
  ;; Undertricks: Redoubled
  (check "NV XX down 2 = -600" (= -600 (score-val 4 :hearts :redouble nil 8)))
  (check "NV XX down 4 = -1600" (= -1600 (score-val 4 :hearts :redouble nil 6)))
  (check "Vul XX down 2 = -1000" (= -1000 (score-val 4 :hearts :redouble t 8))))

(defun test-trick-and-follow-suit ()
  (let* ((hand (list (cons :hearts 14) (cons :hearts 5) (cons :spades 13)))
         (trick-h (list (cons :west (cons :hearts 10))))
         (trick-c (list (cons :west (cons :clubs 10))))
         (legal-h (call-br "BR-LEGAL-CARDS" hand trick-h))
         (legal-c (call-br "BR-LEGAL-CARDS" hand trick-c)))
    (check "must follow hearts" (= 2 (length legal-h)))
    (check "only hearts legal" (every (lambda (c) (eq :hearts (car c))) legal-h))
    (check "void in clubs allows any card" (= 3 (length legal-c))))
  ;; Trick winner in NT vs Trump
  (let ((plays (list (cons :west (cons :hearts 13))
                     (cons :north (cons :hearts 14))
                     (cons :east (cons :spades 2))
                     (cons :south (cons :hearts 4)))))
    (check "NT: Ace of hearts wins" (eq :north (call-br "BR-TRICK-WINNER" plays :nt)))
    (check "Spades trump: 2 of spades ruffs Ace of hearts"
           (eq :east (call-br "BR-TRICK-WINNER" plays :spades)))
    (check "Diamonds trump: Ace of hearts still wins"
           (eq :north (call-br "BR-TRICK-WINNER" plays :diamonds)))))

(defun test-simulated-deals ()
  (let ((scored-count 0)
        (passed-count 0))
    (loop for b from 1 to 24 do
          (let ((res (call-br "BR-SIMULATE-DEAL" :board-no b)))
            (case (getf res :status)
              (:passed-out
               (incf passed-count)
               (check "passed-out has 4 calls" (= 4 (length (getf res :calls)))))
              (:scored
               (incf scored-count)
               (check "13 tricks played" (= 13 (length (getf res :tricks))))
               (check "ns+ew tricks = 13" (= 13 (+ (getf res :ns-tricks) (getf res :ew-tricks))))
               (check "integer declarer score" (integerp (getf (getf res :result) :declarer-score))))
              (t (check "valid simulation status" nil)))))
    (check "24 deals completed" (= 24 (+ scored-count passed-count)))
    (check "at least 15 deals reached a contract" (>= scored-count 15))))

(defun test-security-and-escaping ()
  (let ((esc (call-br "BR-ESC" "<script>alert('x' & \"y\")</script>")))
    (check "escapes <" (null (search "<" esc)))
    (check "escapes >" (null (search ">" esc)))
    (check "escapes double quote" (null (search "\"" esc)))
    (check "escapes single quote" (null (search "'" esc)))
    (check "contains &amp;" (not (null (search "&amp;" esc))))
    (check "contains &#39;" (not (null (search "&#39;" esc))))
    (check "contains &quot;" (not (null (search "&quot;" esc)))))
  (check "clean-name strips XSS" (string= "scriptalert1script" (call-br "BR-CLEAN-NAME" "<script>Alert(1)!</script>")))
  (check "clean-name keeps a-z0-9-" (string= "my-table-42" (call-br "BR-CLEAN-NAME" "  My-Table-42!! ")))
  (check "clean-name empty fallback" (string= "table-1" (call-br "BR-CLEAN-NAME" "$$$///")))
  (check "clean-name strips leading/trailing hyphens" (string= "abc" (call-br "BR-CLEAN-NAME" "---abc---")))
  (check "clean-name enforces 32 char cap" (<= (length (call-br "BR-CLEAN-NAME" (make-string 80 :initial-element #\a))) 32)))

(defun run-all ()
  (ensure-biritch-loaded)
  (setf *pass-count* 0 *fail-count* 0 *failures* nil)
  (test-deal-integrity)
  (test-bidding-legality)
  (test-scoring-matrix)
  (test-trick-and-follow-suit)
  (test-simulated-deals)
  (test-security-and-escaping)
  (list :passed *pass-count*
        :failed *fail-count*
        :ok (zerop *fail-count*)
        :failures (nreverse *failures*)))
