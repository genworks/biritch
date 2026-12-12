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
                    deck))
      (check "card SVG renders standard and jumbo-index layers"
             (every (lambda (c)
                      (let ((svg (call-br "BR-CARD-SVG" c)))
                        (and (search "br-face-std" svg)
                             (search "br-face-jumbo" svg))))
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
  ;; The 24 deals are random, so how many are passed out varies from run
  ;; to run.  Each board is one check whichever way it ends, so the
  ;; number of checks does not move with the cards.
  (let ((scored-count 0)
        (passed-count 0))
    (loop for b from 1 to 24 do
          (let* ((res (call-br "BR-SIMULATE-DEAL" :board-no b))
                 (status (getf res :status)))
            (case status
              (:passed-out (incf passed-count))
              (:scored (incf scored-count)))
            (check (format nil "board ~d: ~(~a~), and consistent" b status)
                   (case status
                     ;; passed out: four passes and nothing more
                     (:passed-out (= 4 (length (getf res :calls))))
                     ;; played: 13 tricks, shared out, and a whole-number score
                     (:scored (and (= 13 (length (getf res :tricks)))
                                   (= 13 (+ (getf res :ns-tricks) (getf res :ew-tricks)))
                                   (integerp (getf (getf res :result) :declarer-score))))
                     (t nil)))))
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

(defun test-beginner-hints ()
  ;; 1NT balanced opening hint (16 HCP)
  (let* ((h-1nt (list (cons :spades 14) (cons :spades 12) (cons :spades 7) (cons :spades 3)
                      (cons :hearts 13) (cons :hearts 9) (cons :hearts 4)
                      (cons :diamonds 14) (cons :diamonds 11) (cons :diamonds 6)
                      (cons :clubs 12) (cons :clubs 8) (cons :clubs 2)))
         (res (call-br "BR-AI-HINT-BID" h-1nt :south nil :south)))
    (check "1NT hint suggests 1NT" (equal '(:bid 1 :nt) (getf res :bid)))
    (check "1NT hint legal" (call-br "BR-LEGAL-BID?" :south nil :south (getf res :bid)))
    (check "1NT hint has plain-English reason" (and (stringp (getf res :reason)) (> (length (getf res :reason)) 15))))
  ;; 5-card major opening hint (14 HCP, 5 spades)
  (let* ((h-1s (list (cons :spades 14) (cons :spades 13) (cons :spades 10) (cons :spades 6) (cons :spades 2)
                     (cons :hearts 14) (cons :hearts 7) (cons :hearts 3)
                     (cons :diamonds 13) (cons :diamonds 5) (cons :diamonds 4)
                     (cons :clubs 9) (cons :clubs 2)))
         (res (call-br "BR-AI-HINT-BID" h-1s :south nil :south)))
    (check "5-spade hint suggests 1S" (equal '(:bid 1 :spades) (getf res :bid)))
    (check "5-spade hint mentions spades" (not (null (search "spades" (getf res :reason))))))
  ;; Stayman response over partner's 1NT
  (let* ((h-stay (list (cons :spades 13) (cons :spades 11) (cons :spades 7) (cons :spades 3)
                       (cons :hearts 12) (cons :hearts 8) (cons :hearts 4)
                       (cons :diamonds 14) (cons :diamonds 6) (cons :diamonds 2)
                       (cons :clubs 12) (cons :clubs 5) (cons :clubs 3)))
         (calls '((:north . (:bid 1 :nt)) (:east . :pass)))
         (res (call-br "BR-AI-HINT-BID" h-stay :north calls :south)))
    (check "Stayman hint suggests 2C" (equal '(:bid 2 :clubs) (getf res :bid)))
    (check "Stayman hint legal" (call-br "BR-LEGAL-BID?" :north calls :south (getf res :bid)))
    (check "Stayman hint explains Stayman" (not (null (search "Stayman" (getf res :reason))))))
  ;; Card-play hints: lead Ace from AK, ruff when void, follow suit low when partner winning
  (let* ((h-ak (list (cons :spades 14) (cons :spades 13) (cons :spades 5) (cons :hearts 6)))
         (res (call-br "BR-AI-HINT-CARD" h-ak :nt nil :south)))
    (check "AK lead hint picks Ace of spades" (equal (cons :spades 14) (getf res :card)))
    (check "AK lead hint has reason" (and (stringp (getf res :reason)) (> (length (getf res :reason)) 15))))
  (let* ((h-void (list (cons :spades 4) (cons :spades 9) (cons :clubs 3)))
         (trick (list (cons :west (cons :hearts 14)) (cons :north (cons :hearts 2)) (cons :east (cons :hearts 5))))
         (res (call-br "BR-AI-HINT-CARD" h-void :spades trick :south)))
    (check "void ruff hint picks lowest winning trump" (equal (cons :spades 4) (getf res :card)))
    (check "void ruff hint mentions trump/ruff" (not (null (search "ruff" (getf res :reason))))))
  (let* ((h-fol (list (cons :hearts 13) (cons :hearts 3) (cons :clubs 7)))
         (trick (list (cons :west (cons :hearts 5)) (cons :north (cons :hearts 14)) (cons :east (cons :hearts 8))))
         (res (call-br "BR-AI-HINT-CARD" h-fol :nt trick :south)))
    (check "partner-winning hint follows low" (equal (cons :hearts 3) (getf res :card)))
    (check "partner-winning hint legal" (member (getf res :card) (call-br "BR-LEGAL-CARDS" h-fol trick) :test #'equal))
    (check "partner-winning hint explains partner" (not (null (search "Partner" (getf res :reason)))))))

(defun test-undo-takeback ()
  (let* ((delay-sym (sym "*BR-BOT-DELAY*"))
         (old-delay (symbol-value delay-sym))
         (tbl-sym (sym "BR-TABLE"))
         (vkey "testvisitor12345"))
    (unwind-protect
         (progn
           (setf (symbol-value delay-sym) 0)
           (let ((tbl (gdl:make-object tbl-sym :name "undo-unit-test")))
             ;; Set up 4 seats manually: South human, N/E/W computer, South dealer on board 3
             (dolist (s (gdl:list-elements (gdl:the-object tbl seats)))
               (if (eq (gdl:the-object s seat) :south)
                   (progn (gdl:the-object s (set-slot! :holder vkey))
                          (gdl:the-object s (set-slot! :computer? nil)))
                   (progn (gdl:the-object s (set-slot! :holder "computer"))
                          (gdl:the-object s (set-slot! :computer? t)))))
             (gdl:the-object tbl (deal-raw! 3)) ; board 3 -> South is dealer
             (check "solo mode detected" (gdl:the-object tbl (solo-mode-p)))
             (check "undo initially disabled" (not (gdl:the-object tbl (can-undo?))))
             (let ((before-calls (copy-list (gdl:the-object tbl calls)))
                   (before-turn (gdl:the-object tbl turn)))
               (check "South is dealer on board 3" (eq :south before-turn))
               (check "human bid succeeds" (eq :ok (gdl:the-object tbl (bid! vkey '(:bid 1 :clubs)))))
               ;; Let any background bot step settle
               (sleep 0.15)
               (check "undo enabled after human bid" (gdl:the-object tbl (can-undo?)))
               (check "undo succeeds" (eq :ok (gdl:the-object tbl (undo! vkey))))
               (check "calls restored to pre-bid" (equal before-calls (gdl:the-object tbl calls)))
               (check "turn restored to South" (eq :south (gdl:the-object tbl turn)))
               (check "phase restored to bidding" (eq :bidding (gdl:the-object tbl phase)))
               (check "undo stack now empty" (not (gdl:the-object tbl (can-undo?)))))
             ;; Also verify undo is refused when a second human sits at the table
             (gdl:the-object tbl (take-seat! "secondhuman99999" :north))
             (check "non-solo mode detected" (not (gdl:the-object tbl (solo-mode-p))))
             (check "undo refused in multiplayer" (eq :solo-only (gdl:the-object tbl (undo! vkey))))))
      (setf (symbol-value delay-sym) old-delay))))

(defun test-jacoby-blackwood-and-explanations ()
  ;; Jacoby Transfer to Hearts (5+ hearts over partner's 1NT)
  (let* ((h-5h (list (cons :spades 7) (cons :spades 4)
                     (cons :hearts 14) (cons :hearts 12) (cons :hearts 9) (cons :hearts 6) (cons :hearts 2)
                     (cons :diamonds 13) (cons :diamonds 8) (cons :diamonds 3)
                     (cons :clubs 11) (cons :clubs 5) (cons :clubs 2)))
         (calls-1nt '((:north . (:bid 1 :nt)) (:east . :pass)))
         (bid (call-br "BR-AI-CHOOSE-BID" h-5h :north calls-1nt :south)))
    (check "5 hearts over 1NT bids 2D Jacoby Transfer" (equal '(:bid 2 :diamonds) bid))
    (let ((m (call-br "BR-EXPLAIN-BID" (append calls-1nt (list (cons :south bid))) 2)))
      (check "2D over 1NT explained as Jacoby Transfer" (not (null (search "Jacoby Transfer" m))))))
  ;; Jacoby Transfer to Spades (5+ spades over partner's 1NT) & opener acceptance
  (let* ((h-5s (list (cons :spades 13) (cons :spades 11) (cons :spades 9) (cons :spades 5) (cons :spades 2)
                     (cons :hearts 8) (cons :hearts 4)
                     (cons :diamonds 12) (cons :diamonds 6) (cons :diamonds 3)
                     (cons :clubs 9) (cons :clubs 6) (cons :clubs 2)))
         (calls-1nt '((:north . (:bid 1 :nt)) (:east . :pass)))
         (bid (call-br "BR-AI-CHOOSE-BID" h-5s :north calls-1nt :south)))
    (check "5 spades over 1NT bids 2H Jacoby Transfer" (equal '(:bid 2 :hearts) bid))
    (let* ((calls-tr (append calls-1nt (list (cons :south '(:bid 2 :hearts)) (cons :west :pass))))
           (h-open (list (cons :spades 14) (cons :spades 10) (cons :spades 4)
                         (cons :hearts 14) (cons :hearts 13) (cons :hearts 5)
                         (cons :diamonds 14) (cons :diamonds 12) (cons :diamonds 7) (cons :diamonds 2)
                         (cons :clubs 13) (cons :clubs 8) (cons :clubs 3)))
           (acc (call-br "BR-AI-CHOOSE-BID" h-open :north calls-tr :north)))
      (check "1NT opener accepts 2H transfer with 2S" (equal '(:bid 2 :spades) acc))
      (let ((m (call-br "BR-EXPLAIN-BID" (append calls-tr (list (cons :north acc))) 4)))
        (check "2S acceptance explained as Transfer acceptance" (not (null (search "Transfer acceptance" m)))))))
  ;; Blackwood 4NT Ace replies (0, 1, 2, 3 Aces) & explanation
  (let* ((calls-bw '((:north . (:bid 1 :spades)) (:east . :pass) (:south . (:bid 3 :spades))
                     (:west . :pass) (:north . (:bid 4 :nt)) (:east . :pass)))
         (h-2a (list (cons :spades 14) (cons :spades 12) (cons :spades 8) (cons :spades 3)
                     (cons :hearts 14) (cons :hearts 7) (cons :hearts 4)
                     (cons :diamonds 13) (cons :diamonds 6) (cons :diamonds 2)
                     (cons :clubs 9) (cons :clubs 5) (cons :clubs 2)))
         (h-1a (list (cons :spades 13) (cons :spades 12) (cons :spades 8) (cons :spades 3)
                     (cons :hearts 14) (cons :hearts 7) (cons :hearts 4)
                     (cons :diamonds 13) (cons :diamonds 6) (cons :diamonds 2)
                     (cons :clubs 9) (cons :clubs 5) (cons :clubs 2)))
         (reply2 (call-br "BR-AI-CHOOSE-BID" h-2a :north calls-bw :south))
         (reply1 (call-br "BR-AI-CHOOSE-BID" h-1a :north calls-bw :south)))
    (check "Blackwood 2 Aces replies 5H" (equal '(:bid 5 :hearts) reply2))
    (check "Blackwood 1 Ace replies 5D" (equal '(:bid 5 :diamonds) reply1))
    (check "4NT explained as Blackwood" (not (null (search "Blackwood" (call-br "BR-EXPLAIN-BID" calls-bw 4)))))
    (check "5H reply explained as 2 Aces"
           (not (null (search "2 Aces" (call-br "BR-EXPLAIN-BID" (append calls-bw (list (cons :south reply2))) 6)))))))

(defun hand-of (&rest suits)
  "A hand from lists (SUIT RANK ...)."
  (loop for (suit . ranks) in suits append (mapcar (lambda (r) (cons suit r)) ranks)))

(defun test-no-nt-with-void ()
  ;; Where the bidding would reach 3NT without looking at shape, a hand with a void
  ;; and a major to play in bids game in the major, and the Hint's reason names the
  ;; void.  Every other No-Trump bid stays as it was: a hand whose long suit is a
  ;; minor, an invitational 2NT, a void in a suit partner has bid, a hand with no void.
  ;; Each deal is first bid with the void rule off, which shows the path it is on.
  (let ((rule (sym "*BR-NO-NT-WITH-VOID*"))
        (over-1nt '((:north . (:bid 1 :nt)) (:east . :pass)))
        ;; East's 2H is natural, over South's 1C, but West bids 2S as if it were a
        ;; transfer, so East's next bid takes spades for East's suit.
        (natural-2h '((:south . (:bid 1 :clubs)) (:west . (:bid 1 :nt)) (:north . :pass)
                      (:east . (:bid 2 :hearts)) (:south . :pass) (:west . (:bid 2 :spades))
                      (:north . :pass))))
    (flet ((plain (hand dealer calls seat)
             (progv (list rule) (list nil)
               (call-br "BR-AI-CHOOSE-BID" hand dealer calls seat))))
      ;; (what hand dealer calls seat no-trump-bid suit-bid void)
      (loop for (what hand dealer calls seat nt want void) in
            (list
             (list "after a Jacoby transfer, five hearts"
                   (hand-of '(:spades) '(:hearts 14 11 8 6 3) '(:diamonds 13 12 7 4) '(:clubs 12 9 5 3))
                   :north (append over-1nt '((:south . (:bid 2 :diamonds)) (:west . :pass)
                                             (:north . (:bid 2 :hearts)) (:east . :pass)))
                   :south '(:bid 3 :nt) '(:bid 4 :hearts) "spades")
             (list "opener accepting a 2NT invitation"
                   (hand-of '(:spades 14 13 9 6 4) '(:hearts) '(:diamonds 13 12 7) '(:clubs 14 11 8 5 2))
                   :north '((:north . (:bid 1 :spades)) (:east . :pass) (:south . (:bid 2 :nt)) (:west . :pass))
                   :north '(:bid 3 :nt) '(:bid 4 :spades) "hearts")
             (list "a natural 2H taken for a transfer, three spades and six hearts"
                   (hand-of '(:spades 13 8 3) '(:hearts 14 12 9 6 3 2) '(:diamonds 13 11 7 4) '(:clubs))
                   :south natural-2h :east '(:bid 3 :nt) '(:bid 4 :hearts) "clubs"))
            do (let ((bid (call-br "BR-AI-CHOOSE-BID" hand dealer calls seat))
                     (hint (call-br "BR-AI-HINT-BID" hand dealer calls seat)))
                 (check (format nil "void deal (~a) has 13 cards" what) (= 13 (length hand)))
                 (check (format nil "~a: without the void rule the bid is ~s" what nt)
                        (equal nt (plain hand dealer calls seat)))
                 (check (format nil "~a: with a void the bid is ~s" what want) (equal want bid))
                 (check (format nil "~a: the suit bid is legal" what)
                        (call-br "BR-LEGAL-BID?" dealer calls seat bid))
                 (check (format nil "~a: the Hint suggests the same bid" what) (equal bid (getf hint :bid)))
                 (check (format nil "~a: the Hint's reason names the void" what)
                        (search (format nil "void in ~a" void) (getf hint :reason)))))
      (loop for (what hand dealer calls seat nt) in
            (list
             (list "1NT response with 10+ HCP, void hearts, long minors"
                   (hand-of '(:spades 13 8 3) '(:hearts) '(:diamonds 14 12 7 5 4) '(:clubs 13 11 9 6 2))
                   :north over-1nt :south '(:bid 3 :nt))
             (list "1NT response with 8-9 HCP, void hearts, long minors"
                   (hand-of '(:spades 12 8 3) '(:hearts) '(:diamonds 13 11 7 5 4) '(:clubs 12 9 6 5 2))
                   :north over-1nt :south '(:bid 2 :nt))
             (list "2NT response, void diamonds, six clubs"
                   (hand-of '(:spades 11 7 4 2) '(:hearts 9 6 3) '(:diamonds) '(:clubs 13 12 8 7 5 3))
                   :north '((:north . (:bid 2 :nt)) (:east . :pass)) :south '(:bid 3 :nt))
             (list "Stayman finds no major, void hearts, six clubs"
                   (hand-of '(:spades 13 11 7 3) '(:hearts) '(:diamonds 12 8 4) '(:clubs 14 12 9 6 5 2))
                   :north (append over-1nt '((:south . (:bid 2 :clubs)) (:west . :pass)
                                             (:north . (:bid 2 :diamonds)) (:east . :pass)))
                   :south '(:bid 3 :nt))
             (list "after a Jacoby transfer with 8 HCP, the 2NT invitation"
                   (hand-of '(:spades) '(:hearts 14 11 8 6 3) '(:diamonds 12 9 7 4) '(:clubs 11 9 5 3))
                   :north (append over-1nt '((:south . (:bid 2 :diamonds)) (:west . :pass)
                                             (:north . (:bid 2 :hearts)) (:east . :pass)))
                   :south '(:bid 2 :nt))
             (list "a natural 2H taken for a transfer, three spades and six diamonds"
                   (hand-of '(:spades 13 8 3) '(:hearts 14 12 9 6) '(:diamonds 13 11 7 4 3 2) '(:clubs))
                   :south natural-2h :east '(:bid 3 :nt))
             (list "accepting a 2NT invitation, void in the suit partner opened"
                   (hand-of '(:spades 14 13 11 6 4 2) '(:hearts) '(:diamonds 13 12 7) '(:clubs 14 11 8 5))
                   :north '((:north . (:bid 1 :hearts)) (:east . :pass) (:south . (:bid 1 :spades))
                            (:west . :pass) (:north . (:bid 2 :nt)) (:east . :pass))
                   :south '(:bid 3 :nt))
             (list "no void"
                   (hand-of '(:spades 13 8 3) '(:hearts 12 7 2) '(:diamonds 14 9 5 4) '(:clubs 11 6 5))
                   :north over-1nt :south '(:bid 3 :nt)))
            do (let ((bid (call-br "BR-AI-CHOOSE-BID" hand dealer calls seat))
                     (hint (call-br "BR-AI-HINT-BID" hand dealer calls seat)))
                 (check (format nil "control deal (~a) has 13 cards" what) (= 13 (length hand)))
                 (check (format nil "~a: without the void rule the bid is ~s" what nt)
                        (equal nt (plain hand dealer calls seat)))
                 (check (format nil "~a: the bid stays ~s" what nt) (equal nt bid))
                 (check (format nil "~a: the Hint's reason does not speak of a void" what)
                        (not (search "void" (getf hint :reason)))))))))

(defun test-claim-and-four-hand-review ()
  ;; Sure-tricks analyzer
  (let* ((hands-sure (list (cons :south (list (cons :spades 14) (cons :spades 13) (cons :hearts 14)))
                           (cons :north (list (cons :spades 12) (cons :hearts 5) (cons :clubs 2)))
                           (cons :east  (list (cons :spades 5) (cons :hearts 9) (cons :diamonds 8)))
                           (cons :west  (list (cons :spades 4) (cons :hearts 7) (cons :diamonds 6)))))
         (chk (call-br "BR-COUNT-SURE-TRICKS" hands-sure :south :nt)))
    (check "all 3 remaining tricks verified sure" (getf chk :all-sure?))
    (check "sure tricks count = 3" (= 3 (getf chk :sure-tricks))))
  (let* ((hands-unsure (list (cons :south (list (cons :spades 12) (cons :hearts 5)))
                             (cons :north (list (cons :spades 4) (cons :hearts 3)))
                             (cons :east  (list (cons :spades 14) (cons :hearts 14)))
                             (cons :west  (list (cons :spades 13) (cons :hearts 13)))))
         (chk (call-br "BR-COUNT-SURE-TRICKS" hands-unsure :south :nt)))
    (check "non-sure hand reports all-sure? nil" (not (getf chk :all-sure?))))
  ;; Solo claim + undo + 4-hand reveal HTML
  (let* ((delay-sym (sym "*BR-BOT-DELAY*"))
         (old-delay (symbol-value delay-sym))
         (tbl (gdl:make-object (sym "BR-TABLE") :name "claim-unit-test"))
         (vkey "claimvisitor1234"))
    (unwind-protect
         (progn
           (setf (symbol-value delay-sym) 0)
           (dolist (s (gdl:list-elements (gdl:the-object tbl seats)))
             (if (eq (gdl:the-object s seat) :south)
                 (progn (gdl:the-object s (set-slot! :holder vkey))
                        (gdl:the-object s (set-slot! :computer? nil)))
                 (progn (gdl:the-object s (set-slot! :holder "computer"))
                        (gdl:the-object s (set-slot! :computer? t)))))
           (gdl:the-object tbl (deal-raw! 3))
           (gdl:the-object tbl (set-slot! :contract '(:level 3 :strain :nt :doubled nil :declarer :south :dummy :north)))
           (gdl:the-object tbl (set-slot! :phase :playing))
           (gdl:the-object tbl (set-slot! :turn :south))
           (check "declarer may claim" (gdl:the-object tbl (may-claim? vkey)))
           ;; Computer defenders refuse a claim of more than the sure tricks ...
           (gdl:the-object tbl (set-slot! :hands '((:south . ((:spades . 12) (:hearts . 5))) (:north . ((:spades . 4) (:hearts . 3)))
                                                   (:east . ((:spades . 14) (:hearts . 14))) (:west . ((:spades . 13) (:hearts . 13))))))
           (check "solo over-claim refused by computer defenders" (eq :refused (gdl:the-object tbl (claim! vkey 2))))
           (check "refused claim leaves the hand in play" (eq :playing (gdl:the-object tbl phase)))
           ;; ... and accept one the declarer's side is sure of.
           (gdl:the-object tbl (set-slot! :hands '((:south . ((:spades . 14) (:spades . 13) (:spades . 12) (:spades . 11) (:spades . 10) (:spades . 9) (:spades . 8) (:spades . 7) (:spades . 6) (:spades . 5) (:spades . 4) (:spades . 3) (:spades . 2)))
                                                     (:north . ((:hearts . 14) (:hearts . 13) (:hearts . 12) (:hearts . 11) (:hearts . 10) (:hearts . 9) (:hearts . 8) (:hearts . 7) (:hearts . 6) (:hearts . 5) (:hearts . 4) (:hearts . 3) (:hearts . 2)))
                                                     (:east . ((:diamonds . 14) (:diamonds . 13) (:diamonds . 12) (:diamonds . 11) (:diamonds . 10) (:diamonds . 9) (:diamonds . 8) (:diamonds . 7) (:diamonds . 6) (:diamonds . 5) (:diamonds . 4) (:diamonds . 3) (:diamonds . 2)))
                                                     (:west . ((:clubs . 14) (:clubs . 13) (:clubs . 12) (:clubs . 11) (:clubs . 10) (:clubs . 9) (:clubs . 8) (:clubs . 7) (:clubs . 6) (:clubs . 5) (:clubs . 4) (:clubs . 3) (:clubs . 2))))))
           (check "solo claim succeeds" (eq :ok (gdl:the-object tbl (claim! vkey 10))))
           (check "phase becomes scored after claim" (eq :scored (gdl:the-object tbl phase)))
           (check "claimed tricks awarded (NS=10, EW=3)"
                  (and (= 10 (gdl:the-object tbl ns-tricks)) (= 3 (gdl:the-object tbl ew-tricks))))
           (check "claim undoable in solo" (eq :ok (gdl:the-object tbl (undo! vkey))))
           (check "undo restores playing phase" (eq :playing (gdl:the-object tbl phase)))
           ;; Multiplayer claim proposal + defender Accept
           (gdl:the-object tbl (take-seat! "defenderhuman123" :west))
           (check "with another person seated, no reset mid-hand" (not (gdl:the-object tbl (between-hands-or-solo?))))
           (check "multiplayer claim proposes" (eq :proposed (gdl:the-object tbl (claim! vkey 9))))
           (check "declarer cannot self-accept" (eq :defender-only (gdl:the-object tbl (respond-claim! vkey t))))
           (check "defender accepts claim" (eq :accepted (gdl:the-object tbl (respond-claim! "defenderhuman123" t))))
           (check "accepted claim scores hand" (eq :scored (gdl:the-object tbl phase)))
           (let ((rev (call-br "BR-RENDER-FOUR-HANDS-REVIEW"
                               (gdl:the-object tbl initial-hands)
                               (gdl:the-object tbl dealer)
                               (gdl:the-object tbl contract))))
             (check "4-hand review includes all 4 seats"
                    (and (search "North" rev) (search "East" rev) (search "South" rev) (search "West" rev)
                         (search "HCP" rev)))))
      (setf (symbol-value delay-sym) old-delay))))

(defun test-rubber-bridge-scoring ()
  (let ((st (call-br "BR-NEW-RUBBER-STATE")))
    (check "fresh rubber vul is :none" (eq :none (call-br "BR-RUBBER-VUL" st)))
    ;; Hand 1: NS makes 2H (60 below, 0 above) -> part-score carryover
    (multiple-value-bind (st1 r1) (call-br "BR-APPLY-RUBBER-HAND" st :ns 2 :hearts nil 8)
      (check "2H adds 60 below" (= 60 (getf st1 :ns-below)))
      (check "no game won yet" (not (getf r1 :game-won?)))
      (check "vul still :none" (eq :none (call-br "BR-RUBBER-VUL" st1)))
      ;; Hand 2: NS makes 2S +1 (60 below -> 120 total = Game 1!, +30 overtrick above)
      (multiple-value-bind (st2 r2) (call-br "BR-APPLY-RUBBER-HAND" st1 :ns 2 :spades nil 9)
        (check "Game 1 won by NS" (and (getf r2 :game-won?) (= 1 (getf st2 :ns-games))))
        (check "below cleared to 0 after game" (and (= 0 (getf st2 :ns-below)) (= 0 (getf st2 :ew-below))))
        (check "above holds archived 120 + 30 overtrick = 150" (= 150 (getf st2 :ns-above)))
        (check "NS automatically becomes vulnerable" (eq :ns (call-br "BR-RUBBER-VUL" st2)))
        ;; Hand 3: NS makes 3NT -> Game 2 -> 2-0 Rubber (+700 bonus!)
        (multiple-value-bind (st3 r3) (call-br "BR-APPLY-RUBBER-HAND" st2 :ns 3 :nt nil 9)
          (check "2-0 Rubber won with +700 bonus" (and (getf r3 :rubber-won?) (= 700 (getf r3 :rubber-bonus))))
          (check "rubbers completed = 1" (= 1 (getf st3 :rubbers-completed)))
          (check "games reset after rubber" (and (= 0 (getf st3 :ns-games)) (= 0 (getf st3 :ew-games))))
          (check "vul resets to :none" (eq :none (call-br "BR-RUBBER-VUL" st3))))))
    ;; 2-1 Rubber (+500 bonus)
    (let* ((st-11 (list :ns-games 1 :ew-games 1 :ns-below 0 :ew-below 0 :ns-above 200 :ew-above 200 :rubbers-completed 0)))
      (check "1-1 games means :both vul" (eq :both (call-br "BR-RUBBER-VUL" st-11)))
      (multiple-value-bind (st-fin r-fin) (call-br "BR-APPLY-RUBBER-HAND" st-11 :ew 4 :spades nil 10)
        (check "2-1 Rubber awards +500 bonus" (and (getf r-fin :rubber-won?) (= 500 (getf r-fin :rubber-bonus))))
        (check "EW above = 200 + 120 + 500 = 820" (= 820 (getf st-fin :ew-above)))))))

(defun test-lookahead-speed-and-chat-xss ()
  ;; Lookahead AI latency across 20 simulated deals (average < 60ms/card)
  (let* ((t0 (get-internal-real-time))
         (cards-played 0))
    (loop for b from 1 to 20 do
          (let ((res (call-br "BR-SIMULATE-DEAL" :board-no b)))
            (when (eq (getf res :status) :scored)
              (incf cards-played 52))))
    (let* ((elapsed-ms (/ (* 1000.0 (- (get-internal-real-time) t0)) internal-time-units-per-second))
           (ms-per-card (if (plusp cards-played) (/ elapsed-ms cards-played) 0.0)))
      (check "lookahead AI played cards across 20 deals" (>= cards-played 520))
      (check "lookahead AI stays under 60ms/card" (< ms-per-card 60.0))))
  ;; Table Chat XSS & cap
  (let ((tbl (gdl:make-object (sym "BR-TABLE") :name "chat-xss-test"))
        (vkey "chatvisitor12345"))
    (gdl:the-object tbl (post-chat! vkey "<script>alert('xss')</script>"))
    (gdl:the-object tbl (post-chat! vkey (make-string 220 :initial-element #\x)))
    (let ((msgs (gdl:the-object tbl chat-messages)))
      (check "chat stores 2 messages" (= 2 (length msgs)))
      (check "chat truncates to 160 chars" (= 160 (length (getf (second msgs) :text))))
      (check "chat text HTML-escapes script tag"
             (null (search "<script>" (call-br "BR-ESC" (getf (first msgs) :text))))))
    ;; 30-message cap
    (loop for i from 1 to 35 do
          (gdl:the-object tbl (post-chat! vkey (format nil "msg ~d" i))))
    (check "chat capped at 30 messages" (= 30 (length (gdl:the-object tbl chat-messages))))))

(defun test-replay-and-scrubber ()
  (let* ((delay-sym (sym "*BR-BOT-DELAY*"))
         (old-delay (symbol-value delay-sym))
         (tbl (gdl:make-object (sym "BR-TABLE") :name "replay-unit-test"))
         (vkey "replayvisitor123"))
    (unwind-protect
         (progn
           (setf (symbol-value delay-sym) 0)
           (dolist (s (gdl:list-elements (gdl:the-object tbl seats)))
             (if (eq (gdl:the-object s seat) :south)
                 (progn (gdl:the-object s (set-slot! :holder vkey))
                        (gdl:the-object s (set-slot! :computer? nil)))
                 (progn (gdl:the-object s (set-slot! :holder "computer"))
                        (gdl:the-object s (set-slot! :computer? t)))))
           (gdl:the-object tbl (deal-raw! 3))
           (let ((orig-hands (copy-tree (gdl:the-object tbl initial-hands)))
                 (orig-board (gdl:the-object tbl board-no))
                 (orig-dealer (gdl:the-object tbl dealer)))
             (gdl:the-object tbl (bid! vkey '(:bid 1 :spades)))
             (sleep 0.1)
             (check "replay-hand! succeeds" (eq :ok (gdl:the-object tbl (replay-hand!))))
             (check "replay keeps exact 52-card deal" (equal orig-hands (gdl:the-object tbl hands)))
             (check "replay keeps board and dealer"
                    (and (= orig-board (gdl:the-object tbl board-no))
                         (eq orig-dealer (gdl:the-object tbl dealer))))
             (check "replay clears auction" (null (gdl:the-object tbl calls)))
             (check "replay returns to bidding" (eq :bidding (gdl:the-object tbl phase)))))
      (setf (symbol-value delay-sym) old-delay))))

(defun test-double-dummy-solver ()
  ;; Known 3-card exact ending: West leads 6D winning trick 1, South takes remaining 2 = exact 2
  (let* ((end-hands '((:south . ((:spades . 14) (:spades . 13) (:hearts . 14)))
                      (:north . ((:spades . 12) (:hearts . 5) (:clubs . 2)))
                      (:east  . ((:spades . 5) (:hearts . 9) (:diamonds . 8)))
                      (:west  . ((:spades . 4) (:hearts . 7) (:diamonds . 6)))))
         (res (call-br "BR-DD-SOLVE" end-hands :south :nt :budget-ms 80)))
    (check "3-card ending solved exactly" (getf res :exact?))
    (check "3-card ending exact tricks = 2" (= 2 (getf res :tricks)))
    (check "3-card ending fast (<50ms)" (< (getf res :elapsed-ms) 50)))
  ;; Known 3-card exact ending where South holds all top spades (3/3 exact)
  (let* ((end-all '((:south . ((:spades . 14) (:spades . 13) (:spades . 12)))
                    (:north . ((:spades . 11) (:hearts . 2) (:clubs . 2)))
                    (:east  . ((:spades . 5) (:spades . 4) (:spades . 3)))
                    (:west  . ((:spades . 8) (:spades . 7) (:spades . 6)))))
         (res (call-br "BR-DD-SOLVE" end-all :south :spades :budget-ms 80)))
    (check "all-top ending solved exactly = 3" (and (getf res :exact?) (= 3 (getf res :tricks)))))
  ;; Full 13-card analysis stays strictly bounded
  (let* ((full (call-br "BR-DD-ANALYZE-DEAL" (call-br "BR-DEAL-HANDS") :south :nt :budget-ms 100)))
    (check "full DD analysis returns tricks 0..13" (<= 0 (getf full :tricks) 13))
    (check "full DD analysis returns all 5 strains" (= 5 (length (getf full :by-strain))))
    (check "full DD analysis bounded <= 180ms" (<= (getf full :elapsed-ms) 180))))

(defun test-conventions ()
  ;; Weak Twos toggle
  (let ((h-w2 (list (cons :spades 7) (cons :spades 4)
                    (cons :hearts 13) (cons :hearts 12) (cons :hearts 10) (cons :hearts 8) (cons :hearts 5) (cons :hearts 2)
                    (cons :diamonds 11) (cons :diamonds 6) (cons :diamonds 3)
                    (cons :clubs 8) (cons :clubs 2))))
    (check "Weak Two opens 2H when enabled"
           (equal '(:bid 2 :hearts) (call-br "BR-AI-CHOOSE-BID" h-w2 :south nil :south '(:weak-twos t))))
    (check "Weak Two passes when disabled"
           (eq :pass (call-br "BR-AI-CHOOSE-BID" h-w2 :south nil :south '(:weak-twos nil)))))
  ;; Negative Double toggle & explanation
  (let* ((calls '((:north . (:bid 1 :clubs)) (:east . (:bid 1 :spades))))
         (h-neg (list (cons :spades 6) (cons :spades 3)
                      (cons :hearts 13) (cons :hearts 11) (cons :hearts 8) (cons :hearts 4)
                      (cons :diamonds 14) (cons :diamonds 7) (cons :diamonds 5) (cons :diamonds 2)
                      (cons :clubs 9) (cons :clubs 6) (cons :clubs 2))))
    (check "Negative Double bids X when enabled"
           (eq :double (call-br "BR-AI-CHOOSE-BID" h-neg :north calls :south '(:takeout-neg-doubles t))))
    (check "Negative Double explained"
           (not (null (search "Negative Double"
                              (call-br "BR-EXPLAIN-BID" (append calls (list (cons :south :double))) 2 '(:takeout-neg-doubles t))))))
    (check "Negative Double off does not double"
           (not (eq :double (call-br "BR-AI-CHOOSE-BID" h-neg :north calls :south '(:takeout-neg-doubles nil))))))
  ;; RKCB 1430 vs Blackwood
  (let* ((calls-bw '((:north . (:bid 1 :spades)) (:east . :pass) (:south . (:bid 3 :spades))
                     (:west . :pass) (:north . (:bid 4 :nt)) (:east . :pass)))
         ;; Holds 1 Ace + King of spades = 2 keycards without Q of spades -> RKCB 5H; Blackwood 1 Ace -> 5D
         (h-kc (list (cons :spades 13) (cons :spades 9) (cons :spades 6) (cons :spades 3)
                     (cons :hearts 14) (cons :hearts 7) (cons :hearts 4)
                     (cons :diamonds 12) (cons :diamonds 6) (cons :diamonds 2)
                     (cons :clubs 9) (cons :clubs 5) (cons :clubs 2))))
    (check "RKCB 1430 (2 keycards no Q) replies 5H"
           (equal '(:bid 5 :hearts) (call-br "BR-AI-CHOOSE-BID" h-kc :north calls-bw :south '(:rkcb-1430 t))))
    (check "Classic Blackwood (1 Ace) replies 5D"
           (equal '(:bid 5 :diamonds) (call-br "BR-AI-CHOOSE-BID" h-kc :north calls-bw :south '(:rkcb-1430 nil))))
    (check "RKCB 1430 explained"
           (not (null (search "RKCB 1430" (call-br "BR-EXPLAIN-BID" calls-bw 4 '(:rkcb-1430 t)))))))
  ;; Gerber 4C over 1NT
  (let* ((calls-1nt '((:north . (:bid 1 :nt)) (:east . :pass)))
         (h-17 (list (cons :spades 14) (cons :spades 13) (cons :spades 6)
                     (cons :hearts 14) (cons :hearts 12) (cons :hearts 5)
                     (cons :diamonds 13) (cons :diamonds 11) (cons :diamonds 4)
                     (cons :clubs 9) (cons :clubs 7) (cons :clubs 5) (cons :clubs 2))))
    (check "Gerber enabled bids 4C over 1NT with 17 HCP"
           (equal '(:bid 4 :clubs) (call-br "BR-AI-CHOOSE-BID" h-17 :north calls-1nt :south '(:gerber t))))
    (check "Gerber reply with 2 Aces is 4S"
           (equal '(:bid 4 :spades)
                  (call-br "BR-AI-CHOOSE-BID" h-17 :north
                           (append calls-1nt (list (cons :south '(:bid 4 :clubs)) (cons :west :pass)))
                           :north '(:gerber t))))
    (check "Gerber 4C explained"
           (not (null (search "Gerber"
                              (call-br "BR-EXPLAIN-BID" (append calls-1nt (list (cons :south '(:bid 4 :clubs)))) 2 '(:gerber t))))))))

(defun test-imp-match-and-pbn-lin ()
  ;; WBF/ACBL IMP scale
  (check "IMP 0 -> 0" (= 0 (call-br "BR-SCORE-DIFF-TO-IMPS" 0)))
  (check "IMP 20 -> 1" (= 1 (call-br "BR-SCORE-DIFF-TO-IMPS" 20)))
  (check "IMP 420 -> 9" (= 9 (call-br "BR-SCORE-DIFF-TO-IMPS" 420)))
  (check "IMP -600 -> -12" (= -12 (call-br "BR-SCORE-DIFF-TO-IMPS" -600)))
  (check "IMP 4500 -> 24" (= 24 (call-br "BR-SCORE-DIFF-TO-IMPS" 4500)))
  ;; 4-Board IMP match records Table 2 comparison
  (let* ((delay-sym (sym "*BR-BOT-DELAY*"))
         (old-delay (symbol-value delay-sym))
         (tbl (gdl:make-object (sym "BR-TABLE") :name "imp-unit-test"))
         (vkey "impvisitor123456"))
    (unwind-protect
         (progn
           (setf (symbol-value delay-sym) 0)
           (gdl:the-object tbl (start-imp-match! vkey))
           ;; stop the robots' thread (it acts only for the generation it started in)
           (gdl:the-object tbl (set-slot! :generation (1+ (gdl:the-object tbl generation))))
           (sleep 0.2)
           (check "IMP match mode set" (eq :imp-4 (gdl:the-object tbl match-mode)))
           (gdl:the-object tbl (set-slot! :contract '(:level 3 :strain :nt :doubled nil :declarer :south :dummy :north)))
           (gdl:the-object tbl (set-slot! :phase :playing))
           (gdl:the-object tbl (set-slot! :turn :south))
           (gdl:the-object tbl (set-slot! :hands '((:south . ((:spades . 14) (:spades . 13) (:spades . 12) (:spades . 11) (:spades . 10) (:spades . 9) (:spades . 8) (:spades . 7) (:spades . 6) (:spades . 5) (:spades . 4) (:spades . 3) (:spades . 2)))
                                                     (:north . ((:hearts . 14) (:hearts . 13) (:hearts . 12) (:hearts . 11) (:hearts . 10) (:hearts . 9) (:hearts . 8) (:hearts . 7) (:hearts . 6) (:hearts . 5) (:hearts . 4) (:hearts . 3) (:hearts . 2)))
                                                     (:east . ((:diamonds . 14) (:diamonds . 13) (:diamonds . 12) (:diamonds . 11) (:diamonds . 10) (:diamonds . 9) (:diamonds . 8) (:diamonds . 7) (:diamonds . 6) (:diamonds . 5) (:diamonds . 4) (:diamonds . 3) (:diamonds . 2)))
                                                     (:west . ((:clubs . 14) (:clubs . 13) (:clubs . 12) (:clubs . 11) (:clubs . 10) (:clubs . 9) (:clubs . 8) (:clubs . 7) (:clubs . 6) (:clubs . 5) (:clubs . 4) (:clubs . 3) (:clubs . 2))))))
           (gdl:the-object tbl (claim! vkey 10))
           (check "IMP comparison recorded for board 1" (= 1 (length (gdl:the-object tbl imp-results))))
           (check "IMP entry has integer :imps" (integerp (getf (first (gdl:the-object tbl imp-results)) :imps)))
           (gdl:the-object tbl (undo! vkey))
           (check "undo takes the board's IMP result back with it" (null (gdl:the-object tbl imp-results))))
      (setf (symbol-value delay-sym) old-delay)))
  ;; PBN & BBO LIN export/import round-trip + XSS/garbage rejection
  (let* ((hands (call-br "BR-DEAL-HANDS"))
         (pbn (call-br "BR-EXPORT-PBN" hands 2 :east :ns '((:east . :pass) (:south . (:bid 1 :nt))) nil 0 0))
         (lin (call-br "BR-EXPORT-LIN" hands 2 :east :ns '((:east . :pass) (:south . (:bid 1 :nt)))))
         (from-pbn (call-br "BR-IMPORT-DEAL-STRING" pbn))
         (from-lin (call-br "BR-IMPORT-DEAL-STRING" lin)))
    (check "PBN export non-empty" (and (stringp pbn) (not (null (search "[Deal " pbn)))))
    (check "PBN round-trip preserves exact 4 hands" (equal hands (getf from-pbn :hands)))
    (check "PBN round-trip preserves board/dealer/vul"
           (and (= 2 (getf from-pbn :board-no)) (eq :east (getf from-pbn :dealer)) (eq :ns (getf from-pbn :vul))))
    (check "LIN export non-empty" (and (stringp lin) (not (null (search "md|" lin)))))
    (check "LIN round-trip preserves exact 4 hands (including inferred East)" (equal hands (getf from-lin :hands)))
    (check "LIN round-trip preserves dealer/vul" (and (eq :east (getf from-lin :dealer)) (eq :ns (getf from-lin :vul))))
    (check "XSS payload rejected safely" (null (call-br "BR-IMPORT-DEAL-STRING" "<script>alert(1)</script>")))
    (check "Malformed/duplicate PBN rejected" (null (call-br "BR-IMPORT-DEAL-STRING" "[Deal \"N:AAA.BBB.CCC.DDD ...\"]")))))

(defun brute-dd (rem seat plays tricks-left dec-side strain)
  "Exhaustive minimax: tricks DEC-SIDE takes from here, every legal card tried."
  (if (zerop tricks-left)
      0
      (let ((vals nil))
        (dolist (card (call-br "BR-LEGAL-CARDS" (cdr (assoc seat rem)) plays))
          (let ((new-rem (mapcar (lambda (kv) (if (eq (car kv) seat)
                                                  (cons seat (remove card (cdr kv) :test #'equal :count 1))
                                                  kv))
                                 rem))
                (new-plays (append plays (list (cons seat card)))))
            (push (if (< (length new-plays) 4)
                      (brute-dd new-rem (call-br "BR-NEXT-SEAT" seat) new-plays tricks-left dec-side strain)
                      (let* ((w (call-br "BR-TRICK-WINNER" new-plays strain))
                             (pt (if (eq (call-br "BR-SIDE" w) dec-side) 1 0)))
                        (+ pt (brute-dd new-rem w nil (1- tricks-left) dec-side strain))))
                  vals)))
        (if (eq (call-br "BR-SIDE" seat) dec-side) (reduce #'max vals) (reduce #'min vals)))))

(defun test-dd-solver-exact ()
  ;; The ending that the old equivalence pruning got wrong: West declares diamonds,
  ;; North leads; ducking with the 6 over the 8 must be searched.
  (let* ((hands '((:north . ((:clubs . 11) (:clubs . 7) (:diamonds . 5)))
                  (:east . ((:clubs . 12) (:diamonds . 8) (:hearts . 3)))
                  (:south . ((:spades . 5) (:spades . 3) (:hearts . 13)))
                  (:west . ((:diamonds . 14) (:diamonds . 6) (:hearts . 12)))))
         (r (call-br "BR-DD-SOLVE" hands :west :diamonds :budget-ms 2000)))
    (check "DD ending: exact and equal to brute force"
           (and (getf r :exact?) (= (getf r :tricks) (brute-dd hands :north nil 3 :ew :diamonds)))))
  ;; Random endings, from the lead and from part-way through a trick.
  (let ((*random-state* (make-random-state t)) (bad 0) (n 0))
    (dotimes (i 150)
      (let* ((k (if (< i 140) 3 4))
             (deal (call-br "BR-DEAL-HANDS"))
             (hands (mapcar (lambda (kv) (cons (car kv) (subseq (cdr kv) 0 k))) deal))
             (strain (nth (random 5) '(:spades :hearts :diamonds :clubs :nt)))
             (dec (nth (random 4) '(:north :east :south :west)))
             (leader (nth (random 4) '(:north :east :south :west)))
             (plays nil))
        ;; for a third of them, put one or two cards on the table first
        (when (zerop (mod i 3))
          (let ((seat leader))
            (dotimes (j (1+ (random 2)))
              (let ((c (first (call-br "BR-LEGAL-CARDS" (cdr (assoc seat hands)) plays))))
                (setf hands (mapcar (lambda (kv) (if (eq (car kv) seat) (cons seat (remove c (cdr kv) :test #'equal)) kv)) hands))
                (setf plays (append plays (list (cons seat c))))
                (setf seat (call-br "BR-NEXT-SEAT" seat))))
            (setf leader seat)))
        (let ((r (call-br "BR-DD-SOLVE" hands dec strain :leader leader :current-trick plays :budget-ms 2000))
              (want (brute-dd hands leader plays k (call-br "BR-SIDE" dec) strain)))
          (incf n)
          (unless (and (getf r :exact?) (= want (getf r :tricks))) (incf bad)))))
    (check (format nil "DD solver equals brute force on ~d random endings" n) (zerop bad)))
  ;; A blocked suit: the sure-trick count says 2, best defense holds declarer to 1,
  ;; and the computer defenders refuse the claim of 2.
  (let* ((delay-sym (sym "*BR-BOT-DELAY*"))
         (old-delay (symbol-value delay-sym))
         (tbl (gdl:make-object (sym "BR-TABLE") :name "dd-claim-unit-test"))
         (vkey "ddclaimvisitor12"))
    (unwind-protect
         (progn
           (setf (symbol-value delay-sym) 0)
           ;; seated by hand, as setup-solo! would, but without starting the robots' thread
           (dolist (s (gdl:list-elements (gdl:the-object tbl seats)))
             (if (eq (gdl:the-object s seat) :south)
                 (progn (gdl:the-object s (set-slot! :holder vkey)) (gdl:the-object s (set-slot! :computer? nil)))
                 (progn (gdl:the-object s (set-slot! :holder "computer")) (gdl:the-object s (set-slot! :computer? t)))))
           (gdl:the-object tbl (deal-raw! 1))
           (gdl:the-object tbl (set-slot! :contract '(:level 1 :strain :nt :doubled nil :declarer :south :dummy :north)))
           (gdl:the-object tbl (set-slot! :phase :playing))
           (gdl:the-object tbl (set-slot! :turn :south))
           (gdl:the-object tbl (set-slot! :completed-tricks (make-list 11 :initial-element '(:plays nil :winner :south))))
           (gdl:the-object tbl (set-slot! :hands '((:south . ((:spades . 14) (:hearts . 2))) (:north . ((:spades . 13) (:spades . 12)))
                                                   (:east . ((:hearts . 14) (:hearts . 13))) (:west . ((:hearts . 12) (:hearts . 11))))))
           (check "blocked suit: sure count over-counts (2)"
                  (= 2 (getf (call-br "BR-COUNT-SURE-TRICKS" (gdl:the-object tbl hands) :south :nt) :sure-tricks)))
           (check "blocked suit: computer defenders refuse a claim of 2" (eq :refused (gdl:the-object tbl (claim! vkey 2))))
           (check "blocked suit: a claim of 1 is accepted" (eq :ok (gdl:the-object tbl (claim! vkey 1)))))
      (setf (symbol-value delay-sym) old-delay))))

(defun academy-views (lesson)
  "LESSON's parts as the engine sees them; a lesson with no :parts is its own one view."
  (loop for i below (call-br "BR-ACADEMY-PART-COUNT" lesson)
        collect (call-br "BR-ACADEMY-PART-VIEW" lesson i)))

(defun academy-play-legal? (st)
  "Every card in the finished tricks of play state ST was in its player's hand and legal."
  (let ((hands (mapcar (lambda (kv) (cons (car kv) (copy-list (cdr kv)))) (getf st :initial-hands)))
        (ok t))
    (dolist (trick (getf st :completed-tricks) ok)
      (let ((plays nil))
        (dolist (p (getf trick :plays))
          (let ((cell (assoc (car p) hands)))
            (unless (and cell (member (cdr p) (call-br "BR-LEGAL-CARDS" (cdr cell) plays) :test #'equal))
              (setf ok nil))
            (when cell
              (setf (cdr cell) (remove (cdr p) (cdr cell) :test #'equal :count 1)))
            (setf plays (append plays (list p)))))))))

(defun test-academy-lessons-and-glossary ()
  (let ((chapters (call-br "BR-ACADEMY-CHAPTERS"))
        (lessons (call-br "BR-ACADEMY-LESSONS"))
        (glossary (call-br "BR-ACADEMY-GLOSSARY")))
    (check "6 Academy chapters" (= 6 (length chapters)))
    (check "25 Academy lessons" (= 25 (length lessons)))
    (check "Academy lesson count matches the lesson list" (= (length lessons) (call-br "BR-ACADEMY-LESSON-COUNT")))
    (check "Glossary has 25+ terms" (>= (length glossary) 25))
    (dolist (req '("Trick" "Lead" "Follow Suit" "Discard" "Trump" "Ruff" "Dummy"
                   "Declarer" "Defender" "Book" "Bid" "Auction" "Pass" "Contract"
                   "No-Trump (NT)" "HCP" "Fit" "Finesse" "Promotion" "Part-Score"
                   "Game" "Slam" "Vulnerability" "Duplicate" "IMP" "Stayman" "Jacoby Transfer"
                   "Void" "Singleton" "Doubleton"))
      (check (format nil "Glossary includes ~a" req) (not (null (call-br "BR-ACADEMY-FIND-TERM" req)))))
    (check "Glossary search finds Stayman" (= 1 (length (call-br "BR-ACADEMY-SEARCH-GLOSSARY" "Stayman"))))
    (check "Glossary search handles empty miss" (null (call-br "BR-ACADEMY-SEARCH-GLOSSARY" "xyzzy999")))
    ;; Verify every lesson's schema, card uniqueness, wrong choice feedback, hint, undo, and full winning completion
    (dolist (lesson lessons)
      (let* ((lid (getf lesson :id)))
        (check (format nil "Lesson ~a has goal & takeaway" lid)
               (and (stringp (getf lesson :goal)) (plusp (length (getf lesson :goal)))
                    (stringp (getf lesson :takeaway)) (plusp (length (getf lesson :takeaway)))))
        (check (format nil "Lesson ~a terms exist in glossary" lid)
               (every (lambda (tn) (call-br "BR-ACADEMY-FIND-TERM" tn)) (getf lesson :terms)))
        (dolist (view (academy-views lesson))
          (when (member (getf view :kind) '(:play :hybrid))
            (let* ((hands (getf view :hands))
                   (all (loop for kv in hands append (cdr kv)))
                   (lens (mapcar (lambda (kv) (length (cdr kv))) hands)))
              (check (format nil "Lesson ~a has 4 equal hands with unique cards" lid)
                     (and (= 4 (length hands))
                          (= 1 (length (remove-duplicates lens)))
                          (= (length all) (length (remove-duplicates all :test #'equal))))))))
        (let ((st (call-br "BR-ACADEMY-INIT-LESSON" lid))
              (tested-wrong nil)
              (legal t))
          ;; One decision per pass: a choice, a card, or Continue between parts
          (loop for guard from 0 below 80
                until (getf st :complete?)
                do (cond
                     ((getf st :part-done?)
                      (when (and (eq (getf st :stage) :play) (not (academy-play-legal? st)))
                        (setf legal nil))
                      (setf st (call-br "BR-ACADEMY-NEXT-PART" st)))
                     ((eq (getf st :stage) :choice)
                      (let* ((step (call-br "BR-ACADEMY-CURRENT-CHOICE-STEP" st))
                             (opts (getf step :options))
                             (bad (find-if-not (lambda (o) (getf o :correct?)) opts))
                             (good (find-if (lambda (o) (getf o :correct?)) opts)))
                        (when (and bad (not tested-wrong))
                          (let ((wst (call-br "BR-ACADEMY-STEP-CHOICE" st (getf bad :code))))
                            (check (format nil "Lesson ~a wrong choice gives Coach feedback" lid)
                                   (and (not (getf wst :complete?))
                                        (eq :warn (getf (getf wst :feedback) :kind))
                                        (plusp (length (getf (getf wst :feedback) :msg)))))
                            (let ((ust (call-br "BR-ACADEMY-UNDO" wst)))
                              (check (format nil "Lesson ~a undo clears warning" lid) (null (getf ust :feedback))))
                            (setf tested-wrong t)))
                        (let ((hst (call-br "BR-ACADEMY-HINT" st)))
                          (check (format nil "Lesson ~a choice hint non-empty" lid)
                                 (plusp (length (getf (getf hst :hint) :msg)))))
                        (setf st (call-br "BR-ACADEMY-STEP-CHOICE" st (getf good :code)))))
                     ((eq (getf st :stage) :play)
                      (let* ((view (call-br "BR-ACADEMY-STATE-LESSON" st))
                             (turn (getf st :turn))
                             (hand (cdr (assoc turn (getf st :hands))))
                             (done-cnt (length (getf st :completed-tricks)))
                             (rule (call-br "BR-ACADEMY-FIND-PLAY-RULE" view done-cnt turn (getf st :current-trick)))
                             (accept (getf rule :accept))
                             (legal-cards (call-br "BR-LEGAL-CARDS" hand (getf st :current-trick)))
                             (wrong-card
                              (or (and (getf view :allow-illegal-feedback?)
                                       (find-if (lambda (c) (not (member c legal-cards :test #'equal))) hand))
                                  (when (listp accept)
                                    (find-if (lambda (c) (not (member (call-br "BR-CARD-CODE" c) accept :test #'string-equal)))
                                             legal-cards))))
                             (good-code
                              (cond ((and (listp accept)
                                          (find-if (lambda (c) (member (call-br "BR-PARSE-CARD" c) legal-cards :test #'equal)) accept)))
                                    (t (call-br "BR-CARD-CODE" (first legal-cards))))))
                        (when (and wrong-card (not tested-wrong))
                          (let ((wst (call-br "BR-ACADEMY-STEP-PLAY" st (call-br "BR-CARD-CODE" wrong-card))))
                            (check (format nil "Lesson ~a wrong play gives Coach feedback" lid)
                                   (and (not (getf wst :complete?))
                                        (eq :warn (getf (getf wst :feedback) :kind))
                                        (plusp (length (getf (getf wst :feedback) :msg)))))
                            (setf tested-wrong t)))
                        (let ((hst (call-br "BR-ACADEMY-HINT" st)))
                          (check (format nil "Lesson ~a play hint non-empty" lid)
                                 (or (null rule) (plusp (length (getf (getf hst :hint) :msg))))))
                        (setf st (call-br "BR-ACADEMY-STEP-PLAY" st good-code))))
                     (t (loop-finish))))
          (when (and (eq (getf st :stage) :play) (not (academy-play-legal? st)))
            (setf legal nil))
          (check (format nil "Lesson ~a reaches :complete" lid) (not (null (getf st :complete?))))
          (check (format nil "Lesson ~a tested wrong-choice path" lid) tested-wrong)
          (check (format nil "Lesson ~a plays only legal cards" lid) legal))))))

(defun academy-drive (st)
  "Follow the Hint at every decision in ST's current part until the part, or the lesson,
is done.  Returns the last state."
  (loop for guard from 0 below 40
        until (or (getf st :complete?) (getf st :part-done?))
        do (let ((code (getf (getf (call-br "BR-ACADEMY-HINT" st) :hint) :code)))
             (setf st (if (eq (getf st :stage) :choice)
                          (call-br "BR-ACADEMY-STEP-CHOICE" st code)
                          (call-br "BR-ACADEMY-STEP-PLAY" st code)))))
  st)

(defun academy-script-followed? (view st)
  "Every computer play VIEW's :bot-script names was made, in its trick, in play state ST."
  (let ((tricks (getf st :completed-tricks)))
    (every (lambda (e)
             (let ((trick (nth (first e) tricks)))
               (and trick
                    (equal (call-br "BR-PARSE-CARD" (cddr e))
                           (cdr (assoc (second e) (getf trick :plays)))))))
           (getf view :bot-script))))

(defun academy-every-line (st)
  "Every way North and South can play out the play part ST is in, trying each legal
card at each of their turns.  Returns (LINES REFUSED UNHINTED): the finished states,
the (trick seat code) cards the part refused, and the (trick seat) turns where the
Hint named no legal card."
  (let ((lines nil) (refused nil) (unhinted nil))
    (labels ((walk (st)
               (if (or (getf st :part-done?) (getf st :complete?))
                   (push st lines)
                   (let* ((turn (getf st :turn))
                          (legal (call-br "BR-LEGAL-CARDS" (cdr (assoc turn (getf st :hands)))
                                          (getf st :current-trick)))
                          (trick (length (getf st :completed-tricks)))
                          (hint (getf (call-br "BR-ACADEMY-HINT" st) :hint)))
                     (unless (and (plusp (length (getf hint :msg)))
                                  (member (call-br "BR-PARSE-CARD" (getf hint :code)) legal :test #'equal))
                       (pushnew (list trick turn) unhinted :test #'equal))
                     (dolist (c legal)
                       (let* ((code (call-br "BR-CARD-CODE" c))
                              (next (call-br "BR-ACADEMY-STEP-PLAY" st code)))
                         (if (or (eq next st) (eq :warn (getf (getf next :feedback) :kind)))
                             (pushnew (list trick turn code) refused :test #'equal)
                             (walk next))))))))
      (walk st))
    (list lines refused unhinted)))

(defun dummy-points (hand trump)
  "Short-suit points for HAND once a fit in TRUMP is found, as SAYC counts them for the
hand that will be dummy: void 5, singleton 3, doubleton 1 with four or more trumps;
3, 2 and 1 with three."
  (let ((four? (>= (count trump hand :key #'car) 4)))
    (loop for s in '(:spades :hearts :diamonds :clubs)
          unless (eq s trump)
            sum (case (count s hand :key #'car)
                  (0 (if four? 5 3))
                  (1 (if four? 3 2))
                  (2 1)
                  (t 0)))))

(defun test-academy-voids-lesson ()
  (let* ((lesson (call-br "BR-ACADEMY-LESSON" "4.3"))
         (parts (getf lesson :parts))
         (spot-part (first parts))
         (trump-part (second parts))
         (nt-part (third parts))
         (points-part (fourth parts))
         (deal (getf trump-part :hands))
         (suit-of '(("S" . :spades) ("H" . :hearts) ("D" . :diamonds) ("C" . :clubs))))
    (check "Lesson 4.3 is Voids, Singletons & Doubletons, in chapter 4"
           (and (string= "Voids, Singletons & Doubletons" (getf lesson :title)) (= 4 (getf lesson :chapter))))
    (check "Lesson 4.3 comes right after 4.2" (equal "4.3" (call-br "BR-ACADEMY-NEXT-LESSON-ID" "4.2")))
    (check "MiniBridge is now lesson 4.4, right after 4.3"
           (and (equal "4.4" (call-br "BR-ACADEMY-NEXT-LESSON-ID" "4.3"))
                (equal "Your First MiniBridge Hand" (getf (call-br "BR-ACADEMY-LESSON" "4.4") :title))))
    (check "Lesson 4.3 is four parts: choice, play, play, choice"
           (equal '(:choice :play :play :choice) (mapcar (lambda (p) (getf p :kind)) parts)))
    (check "Lesson 4.3 lists Void, Singleton and Doubleton among its terms"
           (subsetp '("Void" "Singleton" "Doubleton") (getf lesson :terms) :test #'string=))
    (check "Lesson 4.3 plays one deal with Hearts trump, then the same deal in No-Trump"
           (and (equal deal (getf nt-part :hands))
                (eq :hearts (getf trump-part :trump)) (eq :nt (getf nt-part :trump))))
    (check "The deal: South holds the trumps and no Clubs, West the long Clubs, East-West no trumps"
           (let ((s (cdr (assoc :south deal))) (w (cdr (assoc :west deal))) (e (cdr (assoc :east deal))))
             (and (zerop (count :clubs s :key #'car)) (= 3 (count :hearts s :key #'car))
                  (= 4 (count :clubs w :key #'car))
                  (zerop (count :hearts (append w e) :key #'car)))))
    ;; Part 1: the right answer is the suit the definition picks out.
    (check "Part 1: the void answer is the suit with no cards, the singleton answer the one with one"
           (every (lambda (step want)
                    (let* ((hand (cdr (assoc :south (getf step :hands))))
                           (right (find-if (lambda (o) (getf o :correct?)) (getf step :options)))
                           (suit (cdr (assoc (getf right :code) suit-of :test #'string=))))
                      (= want (count suit hand :key #'car))))
                  (getf spot-part :steps) '(0 1)))
    ;; Part 4: the right answer is the one the dummy-point rule gives.
    (check "Part 4: each right answer is HCP plus dummy points, or nothing in No-Trump"
           (every (lambda (step)
                    (let* ((hand (cdr (assoc :south (getf step :hands))))
                           (opening (cdr (first (second (getf step :auction)))))
                           (strain (third opening))
                           (want (if (eq strain :nt)
                                     0
                                     (+ (call-br "BR-HAND-HCP" hand) (dummy-points hand strain))))
                           (right (find-if (lambda (o) (getf o :correct?)) (getf step :options))))
                      (= want (parse-integer (getf right :code)))))
                  (getf points-part :steps)))
    (check "Part 4 asks with four trumps (15), three trumps (13) and in No-Trump (0)"
           (equal '("15" "13" "0")
                  (mapcar (lambda (step) (getf (find-if (lambda (o) (getf o :correct?)) (getf step :options)) :code))
                          (getf points-part :steps))))
    ;; Play the lesson through by its own hints.
    (let* ((st1 (academy-drive (call-br "BR-ACADEMY-INIT-LESSON" "4.3")))
           (st2-start (call-br "BR-ACADEMY-NEXT-PART" st1))
           (st2 (academy-drive st2-start))
           (st3 (academy-drive (call-br "BR-ACADEMY-NEXT-PART" st2)))
           (st4 (academy-drive (call-br "BR-ACADEMY-NEXT-PART" st3))))
      (check "A finished part waits for Continue and does not finish the lesson"
             (and (getf st1 :part-done?) (not (getf st1 :complete?)) (eql 0 (getf st1 :part))
                  (eq st1 (call-br "BR-ACADEMY-STEP-CHOICE" st1 "C"))))
      (check "Continue starts the next part with its introduction"
             (and (eql 1 (getf st2-start :part)) (eq :play (getf st2-start :stage))
                  (equal (getf trump-part :intro) (getf (getf st2-start :feedback) :msg))))
      (check "Undo at the start of a part goes back to the finished part before it"
             (let ((back (call-br "BR-ACADEMY-UNDO" st2-start)))
               (and (eql 0 (getf back :part)) (getf back :part-done?) (eq :choice (getf back :stage)))))
      (let ((tricks (getf st2 :completed-tricks)))
        (check "With Hearts trump North-South win 3 of the 4 tricks"
               (and (getf st2 :part-done?) (= 4 (length tricks)) (= 3 (getf st2 :ns-tricks))))
        (check "With Hearts trump South ruffs each of the two Clubs the opponents lead"
               (let ((club-leads (remove-if-not (lambda (tr) (eq :clubs (car (cdr (first (getf tr :plays)))))) tricks)))
                 (and (= 2 (length club-leads))
                      (every (lambda (tr)
                               (and (member (car (first (getf tr :plays))) '(:east :west))
                                    (eq :south (getf tr :winner))
                                    (eq :hearts (car (cdr (assoc :south (getf tr :plays)))))))
                             club-leads))))
        (check "Hearts deal: every card played is legal" (academy-play-legal? st2))
        (check "Hearts deal: the computer seats play exactly their script" (academy-script-followed? trump-part st2)))
      (let ((tricks (getf st3 :completed-tricks)))
        (check "In No-Trump North-South win no tricks"
               (and (getf st3 :part-done?) (= 4 (length tricks)) (zerop (getf st3 :ns-tricks))))
        (check "In No-Trump West leads a Club to every trick and wins it"
               (every (lambda (tr)
                        (and (eq :west (car (first (getf tr :plays))))
                             (eq :clubs (car (cdr (first (getf tr :plays)))))
                             (eq :west (getf tr :winner))))
                      tricks))
        (check "No-Trump deal: every card played is legal" (academy-play-legal? st3))
        (check "No-Trump deal: the computer seats play exactly their script" (academy-script-followed? nt-part st3)))
      ;; Every line, not only the Hint's: with Hearts trump, losing 2♦ first and leading
      ;; trumps first both take 3 tricks; in No-Trump every line takes none.
      (destructuring-bind (lines refused unhinted) (academy-every-line st2-start)
        (check "Hearts deal: every line North-South can play takes 3 tricks"
               (and lines (every (lambda (s) (= 3 (getf s :ns-tricks))) lines)))
        (check "Hearts deal: South may lead a Heart to trick 2 as well as 2♦"
               (every (lambda (suit)
                        (some (lambda (s)
                                (let ((lead (first (getf (second (getf s :completed-tricks)) :plays))))
                                  (and (eq :south (car lead)) (eq suit (car (cdr lead))))))
                              lines))
                      '(:diamonds :hearts)))
        (check "Hearts deal: the only card refused is 2♦ in place of ruffing A♣"
               (equal '((0 :south "D2")) refused))
        (check "Hearts deal: at every turn of every line the Hint names a legal card" (null unhinted)))
      (destructuring-bind (lines refused unhinted) (academy-every-line (call-br "BR-ACADEMY-NEXT-PART" st2))
        (check "No-Trump deal: every line North-South can play takes no tricks"
               (and lines (every (lambda (s) (zerop (getf s :ns-tricks))) lines)))
        (check "No-Trump deal: no card is refused, and the Hint always names a legal card"
               (and (null refused) (null unhinted))))
      (check "Lesson 4.3 completes after the points questions"
             (and (getf st4 :complete?) (eql 3 (getf st4 :part)))))
    ;; Saved progress: a browser's v1 list carries over by the renames table.
    (let* ((renames (symbol-value (sym "*BR-ACADEMY-V1-RENAMES*")))
           (v1-ids '("1.1" "1.2" "1.3" "1.4" "2.1" "2.2" "2.3" "2.4" "3.1" "3.2" "3.3" "3.4" "3.5"
                     "4.1" "4.2" "4.3" "5.1" "5.2" "5.3" "5.4" "5.5" "6.1" "6.2" "6.3"))
           (carried (mapcar (lambda (id) (or (cdr (assoc id renames :test #'string=)) id)) v1-ids))
           (now (mapcar (lambda (l) (getf l :id)) (call-br "BR-ACADEMY-LESSONS"))))
      (check "Saved v1 progress maps every old lesson to a lesson that exists"
             (and (= 24 (length (remove-duplicates carried :test #'string=)))
                  (subsetp carried now :test #'string=)))
      (check "Saved v1 progress gives no credit for the new lesson 4.3"
             (equal '("4.3") (set-difference now carried :test #'string=)))
      (check "The page script gets the lesson count and the renames"
             (string= "{total:25,renames:{\"4.3\":\"4.4\"}}" (call-br "BR-ACADEMY-PROGRESS-JS"))))
    ;; Glossary and quick guide
    (let ((void (getf (call-br "BR-ACADEMY-FIND-TERM" "Void") :short)))
      (check "Glossary Void covers ruffing, the No-Trump danger and its points"
             (and (search "ruff" void) (search "No-Trump" void) (search "5 points" void))))
    (check "Quick guide gives the short-suit points"
           (search "void 5" (call-br "BR-RENDER-QUICK-GUIDE-BODY")))))

(defun test-minibridge-and-coach ()
  ;; N-S stronger with 5+3 Heart fit and 25+ HCP -> Game 4H; tie in N/S HCP prefers South as Declarer
  (let* ((h-n '((:spades . 13) (:spades . 7) (:spades . 2)
                (:hearts . 13) (:hearts . 8) (:hearts . 4)
                (:diamonds . 14) (:diamonds . 9) (:diamonds . 5) (:diamonds . 2)
                (:clubs . 12) (:clubs . 6) (:clubs . 3))) ; 12 HCP
         (h-s '((:spades . 14) (:spades . 6) (:spades . 3)
                (:hearts . 14) (:hearts . 12) (:hearts . 9) (:hearts . 5) (:hearts . 2)
                (:diamonds . 13) (:diamonds . 4)
                (:clubs . 11) (:clubs . 8) (:clubs . 4))) ; 14 HCP -> combined 26
         (h-e '((:spades . 12) (:spades . 9) (:spades . 4)
                (:hearts . 11) (:hearts . 7) (:hearts . 3)
                (:diamonds . 12) (:diamonds . 8) (:diamonds . 6)
                (:clubs . 14) (:clubs . 9) (:clubs . 5) (:clubs . 2))) ; 9 HCP
         (h-w '((:spades . 11) (:spades . 10) (:spades . 8) (:spades . 5)
                (:hearts . 10) (:hearts . 6)
                (:diamonds . 11) (:diamonds . 10) (:diamonds . 7) (:diamonds . 3)
                (:clubs . 13) (:clubs . 10) (:clubs . 7))) ; 5 HCP
         (ns-deal (list (cons :north h-n) (cons :east h-e) (cons :south h-s) (cons :west h-w)))
         (info (call-br "BR-MINIBRIDGE-ANALYZE" ns-deal)))
    (check "MiniBridge N-S stronger detected" (eq :ns (getf info :stronger-side)))
    (check "MiniBridge South declarer when South > North" (eq :south (getf info :declarer)))
    (check "MiniBridge recommends :hearts for 5+3 fit" (eq :hearts (getf info :rec-strain)))
    (check "MiniBridge recommends :game at 26 HCP" (eq :game (getf info :rec-level-kind)))
    (check "MiniBridge level for 4H is 4" (= 4 (getf info :rec-level)))
    ;; Tie-break on N-S when N and S have equal HCP
    (let ((tie-info (call-br "BR-MINIBRIDGE-ANALYZE"
                             (list (cons :north h-n) (cons :east h-w) (cons :south h-n) (cons :west h-w)))))
      (check "MiniBridge tie-break prefers South" (eq :south (getf tie-info :declarer))))
    ;; Live table MiniBridge workflow (N-S choose -> playing -> undo -> replay; E-W stronger auto-play)
    (let* ((delay-sym (sym "*BR-BOT-DELAY*"))
           (old-delay (symbol-value delay-sym))
           (tbl (gdl:make-object (sym "BR-TABLE") :name "mb-unit-test"))
           (vkey "mbvisitor1234567"))
      (unwind-protect
           (progn
             (setf (symbol-value delay-sym) 0)
             (gdl:the-object tbl (setup-minibridge! vkey))
             (gdl:the-object tbl (set-slot! :generation (1+ (gdl:the-object tbl generation))))
             (sleep 0.1)
             (gdl:the-object tbl (apply-minibridge-deal-raw! 1 ns-deal))
             (check "MiniBridge phase is :minibridge-choose" (eq :minibridge-choose (gdl:the-object tbl phase)))
             (check "North visible during :minibridge-choose" (gdl:the-object tbl (hand-visible-to? :north vkey)))
             (check "East hidden during :minibridge-choose" (not (gdl:the-object tbl (hand-visible-to? :east vkey))))
             (check "select-minibridge-strain! updates strain"
                    (and (eq :ok (gdl:the-object tbl (select-minibridge-strain! vkey :nt)))
                         (eq :nt (gdl:the-object tbl minibridge-strain))))
             ;; Stop bot thread by bumping generation right after choose if needed; here West leads so West is bot
             (check "choose-minibridge-contract! enters :playing"
                    (eq :ok (gdl:the-object tbl (choose-minibridge-contract! vkey :hearts :game))))
             (gdl:the-object tbl (set-slot! :generation (1+ (gdl:the-object tbl generation))))
             (sleep 0.1)
             (check "MiniBridge contract set to 4H by South"
                    (and (= 4 (getf (gdl:the-object tbl contract) :level))
                         (eq :hearts (getf (gdl:the-object tbl contract) :strain))
                         (eq :south (getf (gdl:the-object tbl contract) :declarer))))
             (check "MiniBridge replay returns to :minibridge-choose"
                    (and (eq :ok (gdl:the-object tbl (replay-hand!)))
                         (eq :minibridge-choose (gdl:the-object tbl phase))))
             ;; E-W stronger deal enters :playing automatically with E-W contract
             (let ((ew-deal (list (cons :north h-e) (cons :east h-s) (cons :south h-w) (cons :west h-n))))
               (gdl:the-object tbl (apply-minibridge-deal-raw! 2 ew-deal))
               (gdl:the-object tbl (set-slot! :generation (1+ (gdl:the-object tbl generation))))
               (sleep 0.1)
               (check "MiniBridge E-W stronger skips picker straight to :playing"
                      (eq :playing (gdl:the-object tbl phase)))
               (check "MiniBridge E-W contract assigned to East"
                      (and (eq :east (getf (gdl:the-object tbl contract) :declarer))
                           (= 4 (getf (gdl:the-object tbl contract) :level))))))
        (setf (symbol-value delay-sym) old-delay))))
  ;; Beginner Coach plain-English helpers
  (let ((cs (call-br "BR-COACH-CONTRACT-SUMMARY" '(:level 4 :strain :spades :declarer :south :dummy :north) 6 2))
        (bm1 (call-br "BR-COACH-BID-MEANING" :south nil :south '(:bid 1 :nt)))
        (bm2 (call-br "BR-COACH-BID-MEANING" :south nil :south :pass)))
    (check "Coach contract summary decodes 4S = 10 tricks"
           (and (not (null (search "Win 10 of 13 tricks" (getf cs :label))))
                (not (null (search "Need 4 more of 10" (getf cs :progress))))))
    (check "Coach bid meaning explains 1NT + trick target"
           (and (not (null (search "15" bm1))) (not (null (search "7 of 13" bm1)))))
    (check "Coach bid meaning explains Pass" (not (null (search "Pass" bm2))))))

(defun run-all ()
  (ensure-biritch-loaded)
  (setf *pass-count* 0 *fail-count* 0 *failures* nil)
  (test-deal-integrity)
  (test-bidding-legality)
  (test-scoring-matrix)
  (test-trick-and-follow-suit)
  (test-simulated-deals)
  (test-security-and-escaping)
  (test-beginner-hints)
  (test-undo-takeback)
  (test-jacoby-blackwood-and-explanations)
  (test-no-nt-with-void)
  (test-claim-and-four-hand-review)
  (test-rubber-bridge-scoring)
  (test-lookahead-speed-and-chat-xss)
  (test-replay-and-scrubber)
  (test-double-dummy-solver)
  (test-dd-solver-exact)
  (test-conventions)
  (test-imp-match-and-pbn-lin)
  (test-academy-lessons-and-glossary)
  (test-academy-voids-lesson)
  (test-minibridge-and-coach)
  (list :passed *pass-count*
        :failed *fail-count*
        :ok (zerop *fail-count*)
        :failures (nreverse *failures*)))
