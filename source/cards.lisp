;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/cards.lisp -- utilities, deck, sorting, HCP, and graphical SVG playing card rendering.
;;; Biritch, Contract Bridge in Gendl.  The deployable single file is built from
;;; source/ in file-ordering.sexp order by build/handover.lisp.

(in-package :biritch)

;;; ---------------- Concurrency, Escaping & Sanitization ----------------

(defvar *br-lock* (bt:make-recursive-lock "biritch-registry"))
(defvar *br-bot-delay* 0.18)
(defvar *br-trick-pause* 1.05)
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

(defun br-jumbo-face-art (rank suit)
  "High-visibility Jumbo-Index card face (zero-collision oversized corner index + bold emblem)."
  (let* ((sym (br-suit-sym-id suit))
         (rlabel (br-rank-label rank))
         (jfsize (if (= rank 10) 27 32)))
    (with-output-to-string (out)
      (write-string
       "<rect x='5.5' y='5.5' width='89' height='129' rx='6' fill='none' stroke='#d4c9b2' stroke-width='1'/>"
       out)
      ;; Oversized top-left rank + suit pip sitting cleanly inside exposed fan edge (x=7..37)
      (format out "<text x='22' y='35' text-anchor='middle' font-family='system-ui,-apple-system,Segoe UI,sans-serif' font-weight='900' font-size='~d' fill='currentColor'~:[~; letter-spacing='-2'~]>~a</text>~a"
              jfsize (= rank 10) rlabel (br-use-pip sym 22 55 24))
      ;; Bold lower-center emblem (zero collision with top-left index or bottom-right rank)
      (cond
        ((and (= rank 14) (eq suit :spades))
         (write-string
          "<circle cx='57' cy='91' r='26' fill='none' stroke='url(#br-court-gold)' stroke-width='1.8' stroke-dasharray='3 2'/>
<use href='#br-sym-s' x='35' y='69' width='44' height='44'/>" out))
        ((= rank 13)
         (format out "<path d='M 41,72 L 44,58 L 51,66 L 57,55 L 63,66 L 70,58 L 73,72 Z' fill='url(#br-court-gold)' stroke='#7a5308' stroke-width='1'/>
<rect x='41' y='72' width='32' height='4' rx='1.2' fill='currentColor' fill-opacity='0.85'/>
<use href='~a' x='38' y='79' width='38' height='38'/>" sym))
        ((= rank 12)
         (format out "<path d='M 42,72 Q 49,59 57,55 Q 65,59 72,72 Z' fill='url(#br-court-gold)' stroke='#7a5308' stroke-width='1'/>
<circle cx='57' cy='54' r='2.4' fill='#fffefb' stroke='#9f700c' stroke-width='1'/>
<use href='~a' x='38' y='79' width='38' height='38'/>" sym))
        ((= rank 11)
         (format out "<path d='M 44,72 Q 46,59 57,57 Q 68,59 70,72 Z' fill='currentColor' fill-opacity='0.82'/>
<path d='M 57,57 Q 69,50 75,58 Q 68,61 62,64' fill='url(#br-court-gold)' stroke='#7a5308' stroke-width='0.9'/>
<rect x='42' y='71' width='30' height='3.5' rx='1.5' fill='url(#br-court-gold)'/>
<use href='~a' x='38' y='79' width='38' height='38'/>" sym))
        (t
         (format out "<use href='~a' x='33' y='67' width='48' height='48'/>" sym)))
      ;; Subtle bottom-right rank echo
      (format out "<text x='83' y='128' text-anchor='middle' font-family='system-ui,-apple-system,Segoe UI,sans-serif' font-weight='800' font-size='17' fill='currentColor' fill-opacity='0.78'~:[~; letter-spacing='-1'~]>~a</text>"
              (= rank 10) rlabel))))

(defun br-card-svg (card &key mini?)
  "Render a crisp 2.5:3.5 graphical SVG playing card for CARD (classic + Jumbo-Index layers)."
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
      ;; Classic face layer
      (write-string "<g class='br-face-std'>" out)
      (format out "<text x='11.5' y='21' text-anchor='middle' font-family='Georgia,serif' font-weight='700' font-size='~d' fill='currentColor'~:[~; letter-spacing='-1'~]>~a</text>~a"
              fsize (= rank 10) rlabel (br-use-pip sym 11.5 31 11))
      (format out "<g transform='rotate(180 50 70)'><text x='11.5' y='21' text-anchor='middle' font-family='Georgia,serif' font-weight='700' font-size='~d' fill='currentColor'~:[~; letter-spacing='-1'~]>~a</text>~a</g>"
              fsize (= rank 10) rlabel (br-use-pip sym 11.5 31 11))
      (cond
        ((= rank 14) (write-string (br-ace-art suit) out))
        ((>= rank 11) (write-string (br-court-art rank suit) out))
        (t
         (dolist (pt (br-pip-coords rank))
           (write-string (br-use-pip sym (first pt) (second pt) (if (>= rank 9) 16 18) (third pt)) out))))
      (write-string "</g>" out)
      ;; Jumbo-Index accessibility layer (shown when .br-large-cards is active)
      (write-string "<g class='br-face-jumbo'>" out)
      (write-string (br-jumbo-face-art rank suit) out)
      (write-string "</g></svg>" out))))

(defun br-card-back-svg (&key mini?)
  (format nil "<svg class='br-card-svg br-card-back~:[~; br-card-mini~]' viewBox='0 0 100 140' xmlns='http://www.w3.org/2000/svg' aria-hidden='true'>
<rect x='1.5' y='1.5' width='97' height='137' rx='8' fill='#fffdf8' stroke='#c5bca8' stroke-width='1.6'/>
<rect x='7' y='7' width='86' height='126' rx='5' fill='url(#br-back-grad)'/>
<rect x='11' y='11' width='78' height='118' rx='3.5' fill='url(#br-back-pat)' stroke='#d4af37' stroke-width='1.1'/>
<circle cx='50' cy='70' r='15' fill='#162d4d' stroke='#d4af37' stroke-width='1.3'/>
<path d='M 50,58 L 53.5,66.5 L 62,70 L 53.5,73.5 L 50,82 L 46.5,73.5 L 38,70 L 46.5,66.5 Z' fill='#d4af37'/>
</svg>" mini?))
