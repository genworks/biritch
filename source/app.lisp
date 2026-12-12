;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/app.lisp -- Prompt Lab web-app object (datastar-mixin prompt-lab:web-app) and action handlers.
;;; Biritch, Contract Bridge in Gendl.  The deployable single file is built from
;;; source/ in file-ordering.sexp order by build/handover.lisp.

(in-package :biritch)

;;; ---------------- Main Prompt Lab Web App ----------------

(define-object app (datastar-mixin prompt-lab:web-app)
  :input-slots
  ((title "Biritch — Contract Bridge")
   (favicon-type "image/svg+xml")
   (favicon-path *br-favicon-data-uri*)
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
   (review-trick nil :settable)
   (hint nil :settable)
   (show-guide nil :settable)
   (show-conv nil :settable)
   (show-coach t :settable)
   (academy-open? nil :settable)
   (academy-tab :curriculum :settable)
   (academy-lesson-id "1.1" :settable)
   (academy-state nil :settable)
   (academy-completed nil :settable)
   (academy-term-id nil :settable)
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
          (:div :class "br-cards-grid br-cards-grid-3"
            (:div :class "br-panel-card br-panel-card-featured"
              (:span :class "br-ac-pill" "Zero Jargon · " (:span :class "br-hero-ac-progress" (fmt "0 / ~d lessons" (br-academy-lesson-count))))
              (:h2 "Learn Bridge (Start from Zero)")
              (:p :class "br-note" :style "margin-top:0;margin-bottom:14px"
                  (fmt "New to bridge? Learn tricks, trumps, the Dummy, and bidding in ~d bite-sized interactive lessons — or jump straight into MiniBridge with zero bidding."
                       (br-academy-lesson-count)))
              (:button :type "button" :id "br-learn-bridge-btn" :class "br-btn br-btn-primary br-btn-lg"
                       :onclick (the (gdl-ajax-call
                                      :function-key :open-academy
                                      :form-controls (list (the key-control) (the act-key-control) (the academy-sync-control))))
                       "Learn Bridge (Start from Zero)")
              (:button :type "button" :id "br-play-minibridge-btn" :class "br-btn br-btn-lg" :style "margin-top:8px"
                       :onclick (the (gdl-ajax-call
                                      :function-key :play-minibridge
                                      :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                       "Play MiniBridge (No Bidding!)"))
            (:div :class "br-panel-card"
              (:h2 "Play the computer")
              (:p :class "br-note" :style "margin-top:0;margin-bottom:14px"
                  "Sit South with a computer partner against East-West computer opponents. Full SAYC-inspired bidding, exact Duplicate scoring, and you play both N-S hands whenever your side declares.")
              (:button :type "button" :id "br-play-computer-btn" :class "br-btn br-btn-primary br-btn-lg"
                       :onclick (the (gdl-ajax-call
                                      :function-key :play-computer
                                      :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                       "Play the computer")
              (:button :type "button" :id "br-imp-match-btn" :class "br-btn br-btn-lg" :style "margin-top:8px"
                       :onclick (the (gdl-ajax-call
                                      :function-key :start-imp-match
                                      :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                       "4-Board IMP Match"))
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
          (:div :style "margin-top:8px;display:flex;flex-wrap:wrap;justify-content:center;gap:8px"
            (:button :type "button" :class "br-btn"
                     :onclick (the (gdl-ajax-call :function-key :show-games!))
                     "Games being played")
            (:button :type "button" :id "br-landing-glossary-btn" :class "br-btn"
                     :onclick (the (gdl-ajax-call
                                    :function-key :open-glossary
                                    :form-controls (list (the key-control) (the act-key-control) (the academy-sync-control))))
                     "Plain-English Glossary")
            (:button :type "button" :id "br-landing-guide-btn" :class "br-btn"
                     :onclick (the (gdl-ajax-call :function-key :toggle-guide))
                     "Bridge Quick Guide"))
          (:p :class "br-free" "No ads. No account. Nothing to install. Built with Gendl."))
        ;; Collapsible Bridge Quick Guide
        (str (the guide-section div))
        ;; Live Games Lobby
        (str (the games-section div))
        ;; Biritch Academy
        (str (the academy-section div))
        ;; Active Bridge Table
        (str (the table-section div))
        ;; Hidden visitor & action key inputs
        (:div :style "display:none"
          (str (the key-control html-string))
          (str (the act-key-control html-string))
          (str (the academy-sync-control html-string)))
        (str (the beat-section div))
        (:script
         (str (let ((all (list (the key-control) (the act-key-control) (the name-control) (the table-control) (the academy-sync-control))))
                (br-page-js
                 (the (gdl-ajax-call :function-key :poll :quiet? t :form-controls (list (the key-control))))
                 (the (gdl-ajax-call :function-key :arrive :quiet? t :form-controls all))
                 (the (gdl-ajax-call :function-key :arrive-by-link :quiet? t :form-controls all))
                 (symbol-name (the key-control id))
                 (symbol-name (the act-key-control id))
                 (symbol-name (the name-control id))
                 (symbol-name (the table-control id))
                 (symbol-name (the academy-sync-control id)))))))))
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
                                            (:minibridge-choose "MiniBridge")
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
   (guide-html
    (if (not (the show-guide))
        ""
        (with-lhtml-string ()
          (:div :id "br-quick-guide" :class "br-guide-panel"
            (:div :class "br-guide-head"
              (:h2 "Bridge Quick Guide")
              (:button :type "button" :class "br-btn br-btn-sm"
                       :onclick (the (gdl-ajax-call :function-key :toggle-guide))
                       "Close"))
            (str (br-render-quick-guide-body))))))
   (academy-html
    (progn
      (the academy-tab)
      (the academy-lesson-id)
      (the academy-state)
      (the academy-completed)
      (the academy-term-id)
      (if (not (the academy-open?))
          ""
          (the (render-academy-html)))))
   (table-html
    (progn
      (the seen)
      (the notice)
      (the hint)
      (the show-last-trick)
      (the review-trick)
      (the show-guide)
      (the show-conv)
      (the show-coach)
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
         (the (set-slot! :hint nil))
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
            (mb? (eq (the-object tbl table-mode) :minibridge))
            (show-hcp? (and hand (or mb? (the-object tbl (hand-visible-to? seat (the visitor-id)))))))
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
            (legal (when playable-seat? (br-legal-cards hand (the-object tbl current-trick))))
            (hint-code (and playable-seat?
                            (eq (getf (the hint) :kind) :card)
                            (eq (getf (the hint) :seat) seat)
                            (getf (the hint) :code))))
       (with-lhtml-string ()
         (:div :class (format nil "br-hand-fan ~a~:[~; br-my-turn~]" css-class playable-seat?)
               :role "group" :aria-label (br-esc (format nil "~a hand" (br-seat-label seat)))
           (if (null hand)
               (htm (:span :style "font-size:12px;color:#bbf7d0;opacity:.7" "No cards left"))
               (if visible?
                   (dolist (card hand)
                     (let* ((code (br-card-code card))
                            (ok? (and playable-seat? (member card legal :test #'equal)))
                            (hinted? (and ok? hint-code (string= code hint-code)))
                            (cls (cond (hinted? "br-card-btn br-legal br-hinted")
                                       (ok? "br-card-btn br-legal")
                                       (playable-seat? "br-card-btn br-illegal")
                                       (t "br-card-btn br-static")))
                            (aria (format nil "~a of ~a~a" (br-rank-label (br-card-rank card))
                                          (string-capitalize (symbol-name (br-card-suit card)))
                                          (cond (hinted? ", playable, suggested")
                                                (ok? ", playable")
                                                (playable-seat? ", unplayable")
                                                (t "")))))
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
            (rdbl-ok? (and my-turn? (br-legal-bid? dealer calls turn :redouble)))
            (h (and my-turn? (eq (getf (the hint) :kind) :bid) (the hint)))
            (hcode (getf h :code))
            (conv (the-object tbl conventions))
            (coach? (the show-coach)))
       (with-lhtml-string ()
         (:div :class (format nil "br-bid-area~:[~; br-my-turn~]" my-turn?)
               :role "region" :aria-label "Bidding box"
           (str (br-render-auction-table dealer calls conv coach?))
           (when h
             (htm
              (:div :id "br-hint-box" :class "br-hint-box" :role "status" :aria-live "polite"
                (:div :class "br-hint-head"
                  (:span "Hint: " (:span :class "br-hint-pick" (str (br-esc (getf h :label)))))
                  (:button :type "button" :class "br-btn br-btn-sm"
                           :onclick (the (gdl-ajax-call :function-key :clear-hint)) "Hide"))
                (:div (str (br-esc (getf h :reason)))))))
           (if my-turn?
               (htm
                (:div :class "br-bid-grid"
                  (loop for lvl from 1 to 7 do
                        (dolist (st *br-strains*)
                          (let* ((b (list :bid lvl st))
                                 (ok? (br-legal-bid? dealer calls turn b))
                                 (code (br-bid-code b))
                                 (cmean (when (and ok? coach?) (br-esc (or (br-coach-bid-meaning dealer calls turn b conv) "")))))
                            (if ok?
                                (htm
                                 (:button :type "button"
                                          :class (format nil "br-bid-btn ~a~:[~; br-hinted~]"
                                                         (br-suit-css-class st) (and hcode (string= code hcode)))
                                          :data-bid (br-esc code)
                                          :data-coach-meaning cmean
                                          :onmouseenter (when coach? "window.brPreviewBidCoach(this)")
                                          :onfocus (when coach? "window.brPreviewBidCoach(this)")
                                          :aria-label (br-esc (format nil "Bid ~d ~a" lvl (br-suit-word st)))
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
                  (:button :type "button"
                           :class (format nil "br-bid-btn br-act-pass~:[~; br-hinted~]" (and hcode (string= "P" hcode)))
                           :data-bid "P"
                           :data-coach-meaning (when coach? (br-esc (or (br-coach-bid-meaning dealer calls turn :pass conv) "")))
                           :onmouseenter (when coach? "window.brPreviewBidCoach(this)")
                           :onfocus (when coach? "window.brPreviewBidCoach(this)")
                           :onclick (the (gdl-ajax-call
                                          :function-key :make-bid
                                          :arguments (list "P")
                                          :form-controls (list (the act-key-control))))
                           "Pass")
                  (if dbl-ok?
                      (htm (:button :type "button"
                                    :class (format nil "br-bid-btn br-act-dbl~:[~; br-hinted~]" (and hcode (string= "X" hcode)))
                                    :data-bid "X"
                                    :data-coach-meaning (when coach? (br-esc (or (br-coach-bid-meaning dealer calls turn :double conv) "")))
                                    :onmouseenter (when coach? "window.brPreviewBidCoach(this)")
                                    :onfocus (when coach? "window.brPreviewBidCoach(this)")
                                    :onclick (the (gdl-ajax-call
                                                   :function-key :make-bid
                                                   :arguments (list "X")
                                                   :form-controls (list (the act-key-control))))
                                    "Double"))
                      (htm (:button :type "button" :class "br-bid-btn br-act-dbl" :data-bid "X" :disabled "disabled" "Double")))
                  (if rdbl-ok?
                      (htm (:button :type "button" :class "br-bid-btn br-act-rdbl" :data-bid "XX"
                                    :data-coach-meaning (when coach? (br-esc (or (br-coach-bid-meaning dealer calls turn :redouble conv) "")))
                                    :onmouseenter (when coach? "window.brPreviewBidCoach(this)")
                                    :onfocus (when coach? "window.brPreviewBidCoach(this)")
                                    :onclick (the (gdl-ajax-call
                                                   :function-key :make-bid
                                                   :arguments (list "XX")
                                                   :form-controls (list (the act-key-control))))
                                    "Redouble"))
                      (htm (:button :type "button" :class "br-bid-btn br-act-rdbl" :data-bid "XX" :disabled "disabled" "Redouble"))))
                (when coach?
                  (htm (:div :class "br-bid-coach-preview"
                             "Coach: Hover or focus any bid button to see its plain-English meaning."))))
               (htm
                (:div :class "br-wait-msg" :role "status" :aria-live "polite"
                  (fmt "Waiting for ~a to bid..." (br-esc (br-seat-label turn))))))))))
   (render-trick-scrubber (done)
     (let* ((n (length done))
            (rev (let ((r (the review-trick))) (and (integerp r) (<= 1 r n) r))))
       (when (plusp n)
         (with-lhtml-string ()
           (:div :id "br-trick-scrubber" :class "br-scrubber" :aria-label "Trick history scrubber"
             (:button :type "button" :class "br-scrub-btn" :title "First trick"
                      :onclick (the (gdl-ajax-call :function-key :scrub-step :arguments (list "first")))
                      "|<")
             (:button :type "button" :class "br-scrub-btn" :title "Previous trick"
                      :onclick (the (gdl-ajax-call :function-key :scrub-step :arguments (list "prev")))
                      "<")
             (loop for i from 1 to n do
                   (htm
                    (:button :type "button"
                             :class (format nil "br-scrub-btn~:[~; br-active~]" (eql rev i))
                             :data-scrub (format nil "~d" i)
                             :onclick (the (gdl-ajax-call :function-key :scrub-trick
                                                          :arguments (list (format nil "~d" i))))
                             (fmt "~d" i))))
             (:button :type "button" :class "br-scrub-btn" :title "Next trick"
                      :onclick (the (gdl-ajax-call :function-key :scrub-step :arguments (list "next")))
                      ">")
             (:button :type "button" :class "br-scrub-btn" :title "Latest trick"
                      :onclick (the (gdl-ajax-call :function-key :scrub-step :arguments (list "last")))
                      ">|")
             (when rev
               (htm
                (:button :type "button" :id "br-back-live-btn" :class "br-scrub-btn br-active"
                         :onclick (the (gdl-ajax-call :function-key :scrub-step :arguments (list "live")))
                         "Back to live"))))))))
   (render-trick-mat (tbl bottom-seat left-seat top-seat right-seat)
     (let* ((cur (the-object tbl current-trick))
            (done (the-object tbl completed-tricks))
            (n-done (length done))
            (rev-idx (let ((r (the review-trick))) (and (integerp r) (<= 1 r n-done) r)))
            (rev-tr (when rev-idx (nth (1- rev-idx) done)))
            (last-done (car (last done)))
            (show-faded? (and (null rev-tr) (null cur) (not (null last-done))))
            (plays (cond (rev-tr (getf rev-tr :plays))
                         (cur cur)
                         (t (getf last-done :plays))))
            (win-seat (cond (rev-tr (getf rev-tr :winner))
                            (show-faded? (getf last-done :winner))
                            (t nil)))
            (turn (the-object tbl turn))
            (c (the-object tbl contract))
            (dec (getf c :declarer))
            (dum (getf c :dummy))
            (my-seat (the (my-seat)))
            (banner
             (cond
               (rev-tr
                (format nil "Reviewing Trick ~d of ~d — won by ~a"
                        rev-idx n-done (br-seat-label (getf rev-tr :winner))))
               (show-faded?
                (format nil "Trick ~d won by ~a — ~a to lead"
                        n-done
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
       (flet ((slot-card (seat) (cdr (assoc seat plays)))
              (card-cls (seat) (if (eq seat win-seat) "br-trick-card br-trick-winner-card" "br-trick-card")))
         (with-lhtml-string ()
           (:div :class (format nil "br-trick-mat~:[~; br-trick-faded~]" show-faded?)
                 :role "region" :aria-label "Current trick"
             (:div :class "br-trick-slot-n"
               (let ((card (slot-card top-seat)))
                 (when card (htm (:div :class (card-cls top-seat) (str (br-card-svg card)))))))
             (:div :class "br-trick-slot-w"
               (let ((card (slot-card left-seat)))
                 (when card (htm (:div :class (card-cls left-seat) (str (br-card-svg card)))))))
             (:div :class "br-trick-compass" (str (if rev-tr (format nil "#~d" rev-idx) (br-seat-short turn))))
             (:div :class "br-trick-slot-e"
               (let ((card (slot-card right-seat)))
                 (when card (htm (:div :class (card-cls right-seat) (str (br-card-svg card)))))))
             (:div :class "br-trick-slot-s"
               (let ((card (slot-card bottom-seat)))
                 (when card (htm (:div :class (card-cls bottom-seat) (str (br-card-svg card))))))))
           (if rev-tr
               (htm
                (:div :class "br-review-banner" :role "status" :aria-live "polite"
                  (:span (str (br-esc banner)))
                  (:button :type "button" :class "br-btn br-btn-sm"
                           :onclick (the (gdl-ajax-call :function-key :scrub-step :arguments (list "live")))
                           "Back to live")))
               (htm
                (:div :class "br-trick-banner" :role "status" :aria-live "polite"
                  (str (br-esc banner))
                  (when (and my-seat (eq my-seat dum) (eq my-seat (the-object tbl (effective-controller dec))))
                    (htm (:span :style "display:block;font-size:11px;color:#bbf7d0;margin-top:2px"
                                "Partner declared — you play the partnership cards"))))))
           (when (plusp n-done)
             (str (the (render-trick-scrubber done))))
           (let ((pc (the-object tbl pending-claim)))
             (when pc
               (let ((is-def? (and my-seat (not (eq (br-side my-seat) (br-side dec))))))
                 (htm
                  (:div :id "br-claim-proposal" :class "br-claim-box"
                    (:div :style "font-weight:700;margin-bottom:6px"
                          (fmt "~a claims ~d of ~d remaining trick~:p (~d verified sure)."
                               (br-esc (br-seat-label (getf pc :by)))
                               (getf pc :tricks) (getf pc :remaining) (getf pc :sure)))
                    (if is-def?
                        (htm
                         (:div :style "display:flex;justify-content:center;gap:8px"
                           (:button :type "button" :class "br-btn br-btn-primary br-btn-sm"
                                    :onclick (the (gdl-ajax-call :function-key :accept-claim
                                                                 :form-controls (list (the act-key-control))))
                                    "Accept Claim")
                           (:button :type "button" :class "br-btn br-btn-sm"
                                    :onclick (the (gdl-ajax-call :function-key :decline-claim
                                                                 :form-controls (list (the act-key-control))))
                                    "Decline")))
                        (htm (:div :style "font-size:12px;color:#475569" "Waiting for opponents to accept or decline..."))))))))
           (let ((h (and (eq (getf (the hint) :kind) :card) (the hint))))
             (when h
               (htm
                (:div :id "br-hint-box" :class "br-hint-box" :role "status" :aria-live "polite"
                  (:div :class "br-hint-head"
                    (:span "Hint: " (:span :class "br-hint-pick" (str (br-esc (getf h :label)))))
                    (:button :type "button" :class "br-btn br-btn-sm"
                             :onclick (the (gdl-ajax-call :function-key :clear-hint)) "Hide"))
                  (:div (str (br-esc (getf h :reason))))))))))))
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
                    (when (plusp (or (getf res :rubber-bonus) 0))
                      (htm (:div :class "br-score-row"
                             (:span "Rubber bonus")
                             (:strong (fmt "+~d" (getf res :rubber-bonus))))))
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
           (when (eq (the-object tbl match-mode) :imp-4)
             (str (br-render-imp-board (the-object tbl imp-results) (the-object tbl board-no))))
           (when (the-object tbl initial-hands)
             (str (br-render-four-hands-review (the-object tbl initial-hands)
                                               (the-object tbl dealer) c
                                               (the-object tbl dd-analysis))))
           (let* ((done (the-object tbl completed-tricks))
                  (n-done (length done))
                  (rev-idx (let ((r (the review-trick))) (and (integerp r) (<= 1 r n-done) r)))
                  (rev-tr (when rev-idx (nth (1- rev-idx) done))))
             (when (plusp n-done)
               (htm
                (when rev-tr
                  (htm
                   (:div :class "br-last-trick-box" :style "margin-bottom:8px"
                     (:span :style "font-size:12px;font-weight:700;color:#fef08a"
                            (fmt "Trick #~d (won by ~a):" rev-idx (br-seat-label (getf rev-tr :winner))))
                     (dolist (p (getf rev-tr :plays))
                       (htm
                        (:div :class (format nil "br-lt-item~:[~; br-trick-winner-card~]" (eq (car p) (getf rev-tr :winner)))
                          (:span (str (br-seat-short (car p))))
                          (str (br-card-svg (cdr p) :mini? t))))))))
                (str (the (render-trick-scrubber done))))))
           (:div :style "display:flex;gap:8px;margin-top:10px"
             (:button :type "button" :id "br-replay-btn" :class "br-btn br-btn-lg"
                      :onclick (the (gdl-ajax-call :function-key :replay-hand
                                                   :form-controls (list (the act-key-control))))
                      "Replay hand")
             (:button :type "button" :class "br-btn br-btn-primary br-btn-lg"
                      :onclick (the (gdl-ajax-call :function-key :next-deal
                                                   :form-controls (list (the act-key-control))))
                      "Next deal"))))))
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
   (render-minibridge-picker (tbl)
     (let* ((info (the-object tbl minibridge-info))
            (hcp-alist (getf info :hcp))
            (ns-hcp (or (getf info :ns-hcp) 0))
            (suits (getf info :suits))
            (rec-strain (or (getf info :rec-strain) :nt))
            (rec-kind (or (getf info :rec-level-kind) :part-score))
            (sel-strain (or (the-object tbl minibridge-strain) rec-strain))
            (sel-fit (fourth (assoc sel-strain suits)))
            (ps-lvl (br-minibridge-level-for-kind sel-strain :part-score))
            (gm-lvl (br-minibridge-level-for-kind sel-strain :game))
            (sl-lvl (br-minibridge-level-for-kind sel-strain :slam))
            (strain-code (ecase sel-strain (:clubs "C") (:diamonds "D") (:hearts "H") (:spades "S") (:nt "NT"))))
       (with-lhtml-string ()
         (:div :id "br-minibridge-picker" :class "br-mb-box"
           (:h3 "MiniBridge — Pick Your Contract")
           (:p :style "font-size:12.5px;color:#4b5563;margin:0 0 8px"
               "No bidding needed! Compare all four hands' High-Card Points and pick your side's best trump suit (or No-Trump).")
           (:div :class "br-mb-hcp-row"
             (dolist (s *br-seats*)
               (let ((pts (or (cdr (assoc s hcp-alist)) 0))
                     (ns? (eq (br-side s) :ns)))
                 (htm (:span :class (format nil "br-mb-hcp-pill~:[~; br-mb-strong~]" ns?)
                             (fmt "~a: ~d HCP" (br-seat-label s) pts))))))
           (:div :style "background:#f0fdf4;border:1px solid #86efac;border-radius:9px;padding:7px 10px;margin-bottom:8px;font-size:13px;color:#14532d;font-weight:700"
                 (fmt "Combined N+S: ~d HCP — ~a"
                      ns-hcp
                      (case rec-kind
                        (:slam "Slam range (33+ HCP)!")
                        (:game "Game range (25+ HCP)!")
                        (t "Part-Score range (under 25 HCP)."))))
           (:div :style "font-size:12px;font-weight:700;color:#374151;text-align:left" "1. Choose Trump Suit or No-Trump (NT):")
           (:div :class "br-mb-strains"
             (dolist (st '(:spades :hearts :diamonds :clubs :nt))
               (let* ((sc (ecase st (:clubs "C") (:diamonds "D") (:hearts "H") (:spades "S") (:nt "NT")))
                      (row (assoc st suits))
                      (n1 (or (second row) 0))
                      (n2 (or (third row) 0))
                      (tot (or (fourth row) 0))
                      (fit? (and (not (eq st :nt)) (>= tot 8)))
                      (sel? (eq st sel-strain)))
                 (htm
                  (:button :type "button"
                           :class (format nil "br-mb-strain-btn ~a~:[~; br-mb-sel~]" (br-suit-css-class st) sel?)
                           :data-mb-strain sc
                           :onclick (the (gdl-ajax-call :function-key :select-mb-strain
                                                        :arguments (list sc)
                                                        :form-controls (list (the act-key-control))))
                           (:span (fmt "~a ~a" (br-suit-symbol st) (if (eq st :nt) "NT" (string-capitalize (br-suit-word st)))))
                           (:span :style "font-size:11px;color:#4b5563"
                                  (if (eq st :nt) "No trumps" (fmt "~d+~d = ~d" n1 n2 tot)))
                           (when fit?
                             (htm (:span :class "br-mb-fit-tag" "8+ FIT!"))))))))
           (:div :style "font-size:12.5px;font-weight:600;color:#1f2937;margin-top:4px"
                 (if (eq sel-strain :nt)
                     (fmt "Selected: No-Trump (NT) · Combined ~d HCP" ns-hcp)
                     (fmt "Selected: ~a (~a) · ~d cards combined~:[~; — 8+ Fit!~]"
                          (string-capitalize (br-suit-word sel-strain))
                          (br-suit-symbol sel-strain)
                          (or sel-fit 0)
                          (and sel-fit (>= sel-fit 8)))))
           (:div :style "font-size:12px;font-weight:700;color:#374151;text-align:left;margin-top:10px" "2. Pick Level & Start Play:")
           (:div :class "br-mb-levels"
             (dolist (spec (list (list :part-score "Part-Score" ps-lvl "PS")
                                 (list :game "Game (Bonus!)" gm-lvl "GAME")
                                 (list :slam "Small Slam" sl-lvl "SLAM")))
               (let* ((k (first spec))
                      (title (second spec))
                      (lvl (third spec))
                      (code (fourth spec))
                      (rec? (eq k rec-kind)))
                 (htm
                  (:button :type "button"
                           :class (format nil "br-mb-lvl-btn~:[~; br-mb-rec~]" rec?)
                           :data-mb-level code
                           :onclick (the (gdl-ajax-call :function-key :choose-mb-contract
                                                        :arguments (list strain-code code)
                                                        :form-controls (list (the act-key-control))))
                           (:div (fmt "~d~a · ~a" lvl (br-suit-symbol sel-strain) title))
                           (:div :style "font-size:11px;opacity:.88;margin-top:2px"
                                 (fmt "Need ~d of 13 tricks" (+ 6 lvl))))))))))))
   (render-coach-bar (tbl)
     (let* ((ph (the-object tbl phase))
            (c (the-object tbl contract))
            (mb? (eq (the-object tbl table-mode) :minibridge))
            (my-seat (or (the (my-seat)) :south))
            (my-hand (cdr (assoc my-seat (the-object tbl hands))))
            (my-init (cdr (assoc my-seat (the-object tbl initial-hands))))
            (my-hcp (br-hand-hcp (or my-hand my-init)))
            (summary (br-coach-contract-summary c (the-object tbl ns-tricks) (the-object tbl ew-tricks))))
       (with-lhtml-string ()
         (:div :id "br-coach-bar" :class "br-coach-bar"
           (:div :class "br-coach-pills"
             (:span :class "br-coach-badge"
                    (:strong "Coach")
                    (if (and mb? (eq ph :minibridge-choose))
                        (htm "MiniBridge: check combined HCP & 8+ fits, then pick your contract.")
                        (if summary
                            (htm (str (br-esc (getf summary :label)))
                                 " · "
                                 (:strong (str (br-esc (getf summary :progress)))))
                            (if (eq ph :bidding)
                                (htm "Auction: name a trump suit (or NT) and extra tricks past 6 (+6 Book).")
                                (htm "Hand complete — review the 4 hands or deal again.")))))
             (when (and mb? c (eq (br-side (getf c :declarer)) :ew) (eq ph :playing))
               (let ((ew-hcp (or (getf (the-object tbl minibridge-info) :ew-hcp) 0)))
                 (htm (:span :class "br-coach-badge"
                             (fmt "E-W hold ~d HCP and chose ~a — you are defending!"
                                  ew-hcp (br-esc (br-contract-label c))))))))
           (:div :class "br-coach-pills"
             (:span :class "br-coach-badge"
                    (fmt "Your Hand: ~d HCP" my-hcp)))))))
   (render-academy-hand (st seat hand css h complete? allow-all? humans)
     (let* ((cur (getf st :current-trick))
            (turn (getf st :turn))
            (turn? (and (not complete?) (eq turn seat) (member seat humans)))
            (legal (when turn? (br-legal-cards hand cur)))
            (hcode (and h (getf h :code))))
       (with-lhtml-string ()
         (:div :class (format nil "br-hand-fan ~a~:[~; br-my-turn~]" css turn?)
           (if (null hand)
               (htm (:span :style "font-size:12px;color:#bbf7d0;opacity:.75" "No cards left"))
               (dolist (card hand)
                 (let* ((code (br-card-code card))
                        (legal? (and turn? (member card legal :test #'equal)))
                        (clickable? (and turn? (or legal? allow-all?)))
                        (hinted? (and clickable? hcode (string= code hcode)))
                        (cls (cond (hinted? "br-card-btn br-legal br-hinted")
                                   (legal? "br-card-btn br-legal")
                                   (clickable? "br-card-btn br-legal")
                                   (turn? "br-card-btn br-illegal")
                                   (t "br-card-btn br-static"))))
                   (if clickable?
                       (htm (:button :type "button" :class cls :data-ac-card (br-esc code)
                                     :aria-label (br-esc (format nil "Play ~a" (br-card-pretty card)))
                                     :onclick (the (gdl-ajax-call :function-key :academy-play-card :arguments (list code)))
                                     (str (br-card-svg card))))
                       (htm (:button :type "button" :class cls :data-ac-card (br-esc code)
                                     :disabled "disabled"
                                     (str (br-card-svg card))))))))))))
   (render-academy-html ()
     (let* ((tab (the academy-tab))
            (done-list (the academy-completed))
            (done-csv (format nil "~{~a~^,~}" done-list))
            (done-cnt (length done-list))
            (total (br-academy-lesson-count))
            (pct (round (* 100 (/ done-cnt (float total))))))
       (with-lhtml-string ()
         (:div :id "br-academy" :class "br-ac-shell" :data-br-academy "1" :data-br-academy-completed (br-esc done-csv)
           (:div :class "br-topbar"
             (:div :class "br-top-group"
               (:span :style "font-family:Georgia,serif;font-weight:700;font-size:18px;color:#fef3c7" "Biritch Academy")
               (:span :class "br-badge br-ac-progress-count" (fmt "~d / ~d Completed" done-cnt total))
               (:div :class "br-ac-progress-wrap"
                 (:div :class "br-ac-progress-fill" :style (format nil "width:~d%" pct))))
             (:div :class "br-top-group"
               (:button :type "button" :id "br-ac-tab-curriculum"
                        :class (format nil "br-btn br-btn-sm br-btn-dark~:[~; br-active~]" (eq tab :curriculum))
                        :onclick (the (gdl-ajax-call :function-key :academy-tab! :arguments (list "curriculum")))
                        "Curriculum")
               (:button :type "button" :id "br-ac-tab-glossary"
                        :class (format nil "br-btn br-btn-sm br-btn-dark~:[~; br-active~]" (eq tab :glossary))
                        :onclick (the (gdl-ajax-call :function-key :academy-tab! :arguments (list "glossary")))
                        "Glossary")
               (:button :type "button" :id "br-ac-minibridge-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :onclick (the (gdl-ajax-call
                                       :function-key :play-minibridge
                                       :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                        "Play MiniBridge")
               (:button :type "button" :id "br-4c-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :aria-pressed "false" :onclick "window.brToggle4color()" "4-Color Deck")
               (:button :type "button" :id "br-large-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :aria-pressed "false" :onclick "window.brToggleLargeCards()" "Large Cards")
               (:button :type "button" :id "br-ac-lobby-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :onclick (the (gdl-ajax-call :function-key :academy-close))
                        "Lobby")))
           (:div :class "br-ac-body"
             (ecase tab
               (:curriculum
                (htm
                 (:div :style "display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:8px;margin-bottom:12px"
                   (:div
                    (:h2 :style "margin:0;font-family:Georgia,serif;font-size:21px;color:#111827" "Learn Bridge from Zero")
                    (:p :style "margin:3px 0 0;font-size:13.5px;color:#4b5563"
                        (fmt "~d short interactive lessons across ~d chapters — start at Lesson 1.1 or jump into any topic."
                             total (length (br-academy-chapters)))))
                   (:button :type "button" :class "br-btn br-btn-primary"
                            :onclick (the (gdl-ajax-call :function-key :academy-start-lesson :arguments (list "1.1")))
                            "Start Lesson 1.1 →"))
                 (:div :class "br-ac-chapters"
                   (dolist (ch (br-academy-chapters))
                     (let* ((cnum (getf ch :num))
                            (lessons (br-academy-chapter-lessons cnum))
                            (ids-csv (format nil "~{~a~^,~}" (mapcar (lambda (l) (getf l :id)) lessons)))
                            (c-done (count-if (lambda (l) (member (getf l :id) done-list :test #'string=)) lessons)))
                       (htm
                        (:div :class "br-ac-chap-card"
                          (:div :class "br-ac-chap-head"
                            (:h3 :class "br-ac-chap-title" (fmt "Ch ~d: ~a" cnum (br-esc (getf ch :title))))
                            (:span :class "br-ac-done-badge br-ac-chap-count" :data-chap-lessons (br-esc ids-csv)
                                   (fmt "~d / ~d" c-done (length lessons))))
                          (:p :style "margin:0;font-size:13px;color:#4b5563;line-height:1.4"
                              (str (br-esc (getf ch :tagline))))
                          (:div :class "br-ac-lesson-list"
                            (dolist (l lessons)
                              (let* ((lid (getf l :id))
                                     (is-done? (member lid done-list :test #'string=)))
                                (htm
                                 (:button :type "button" :class "br-ac-lesson-btn" :data-lesson-btn (br-esc lid)
                                          :onclick (the (gdl-ajax-call :function-key :academy-start-lesson :arguments (list lid)))
                                          (:span (fmt "~a · ~a" (br-esc lid) (br-esc (getf l :title))))
                                          (:span :class (format nil "br-ac-done-badge~:[~; br-is-done~]" is-done?)
                                                 :data-lesson-id (br-esc lid)
                                                 (str (if is-done? "Done ✓" "Start →")))))))))))))))
               (:glossary
                (let ((terms (br-academy-glossary)))
                  (htm
                   (:div :style "display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:10px;margin-bottom:8px"
                     (:div
                      (:h2 :style "margin:0;font-family:Georgia,serif;font-size:21px;color:#111827" "Plain-English Bridge Glossary")
                      (:p :id "br-glossary-count" :style "margin:3px 0 0;font-size:13px;color:#4b5563"
                          (fmt "Showing ~d of ~d terms" (length terms) (length terms))))
                     (:input :type "search" :id "br-glossary-search" :class "br-ac-search"
                             :placeholder "Search terms (e.g. trick, trump, dummy, book, Stayman)..."
                             :aria-label "Search bridge glossary"
                             :oninput "window.brFilterGlossary(this.value)"))
                   (:div :class "br-ac-glossary-grid"
                     (dolist (g terms)
                       (let ((hay (string-downcase (format nil "~a ~a ~a ~a"
                                                           (getf g :term) (getf g :category)
                                                           (getf g :short) (getf g :example)))))
                         (htm
                          (:div :class "br-ac-glossary-item" :data-term (br-esc (getf g :id)) :data-search (br-esc hay)
                            (:div :style "display:flex;justify-content:space-between;align-items:center;gap:6px;margin-bottom:4px"
                              (:strong :style "font-size:15px;color:#14532d" (str (br-esc (getf g :term))))
                              (:span :class "br-ac-done-badge" (str (br-esc (getf g :category)))))
                            (:p :style "margin:0 0 5px;font-size:13px;color:#1f2937;line-height:1.45"
                                (str (br-esc (getf g :short))))
                            (:p :style "margin:0;font-size:12px;color:#4b5563;line-height:1.4"
                                (:strong "Example: ") (str (br-esc (getf g :example))))))))))))
               (:lesson
                (let* ((st (or (the academy-state) (br-academy-init-lesson (the academy-lesson-id))))
                       (lid (getf st :id))
                       (lesson (br-academy-state-lesson st))
                       (parts (br-academy-part-count (br-academy-lesson lid)))
                       (part (1+ (or (getf st :part) 0)))
                       (part-done? (getf st :part-done?))
                       (stage (getf st :stage))
                       (fb (getf st :feedback))
                       (h (getf st :hint))
                       (complete? (getf st :complete?))
                       ;; nothing more to play or pick until the student moves on
                       (locked? (or complete? part-done?))
                       (next-id (br-academy-next-lesson-id lid))
                       (active-term (and (the academy-term-id) (br-academy-find-term (the academy-term-id)))))
                  (htm
                   (:div :class "br-ac-goal-box"
                     (:div :style "display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:8px"
                       (:div
                        (:div :style "font-size:12px;font-weight:700;color:#166534;text-transform:uppercase;letter-spacing:.03em"
                              (fmt "Chapter ~d · Lesson ~a~@[ · Part ~a~]" (getf lesson :chapter) (br-esc lid)
                                   (and (> parts 1) (format nil "~d of ~d" part parts))))
                        (:h2 :style "margin:2px 0 0;font-family:Georgia,serif;font-size:20px;color:#111827"
                             (str (br-esc (getf lesson :title)))))
                       (:div :style "display:flex;flex-wrap:wrap;gap:6px"
                         (:button :type "button" :id "br-ac-undo-btn" :class "br-btn br-btn-sm"
                                  :onclick (the (gdl-ajax-call :function-key :academy-undo!))
                                  "Undo / Try Again")
                         (:button :type "button" :id "br-ac-hint-btn" :class "br-btn br-btn-sm"
                                  :onclick (the (gdl-ajax-call :function-key :academy-hint!))
                                  "Show Me (Hint)")
                         (:button :type "button" :id "br-ac-reset-btn" :class "br-btn br-btn-sm"
                                  :onclick (the (gdl-ajax-call :function-key :academy-reset!))
                                  "Reset")
                         (:button :type "button" :class "br-btn br-btn-sm"
                                  :onclick (the (gdl-ajax-call :function-key :academy-tab! :arguments (list "curriculum")))
                                  "← Curriculum")))
                     (:p :style "margin:8px 0 0;font-size:14.5px;color:#1f2937;font-weight:600"
                         "Goal: " (str (br-esc (getf lesson :goal))))
                     (when (getf lesson :terms)
                       (htm
                        (:div :class "br-ac-terms"
                          (:span :style "font-size:12px;color:#4b5563;font-weight:600" "Tap any term:")
                          (dolist (tn (getf lesson :terms))
                            (htm (:button :type "button" :class "br-ac-term-pill"
                                          :onclick (the (gdl-ajax-call :function-key :academy-toggle-term :arguments (list tn)))
                                          (str (br-esc tn))))))))
                     (when active-term
                       (htm
                        (:div :class "br-ac-term-pop"
                          (:strong (str (br-esc (getf active-term :term))) ": ")
                          (str (br-esc (getf active-term :short)))))))
                   (:div :class "br-felt" :style "border-radius:14px"
                     (if (eq stage :play)
                         (let* ((hands (getf st :hands))
                                (turn (getf st :turn))
                                (cur (getf st :current-trick))
                                (done (getf st :completed-tricks))
                                (last-done (car (last done)))
                                (plays (or cur (getf last-done :plays)))
                                (show-faded? (and (null cur) (not (null last-done))))
                                (win-seat (when show-faded? (getf last-done :winner)))
                                (trump (or (getf lesson :trump) :nt))
                                (humans (or (getf lesson :human-controls) '(:south)))
                                (north-hand (cdr (assoc :north hands)))
                                (south-hand (cdr (assoc :south hands)))
                                (allow-all? (getf lesson :allow-illegal-feedback?))
                                (trump-badge (if (eq trump :nt) "No-Trump (NT)"
                                                 (format nil "Trump: ~a (~a)" (string-capitalize (br-suit-word trump)) (br-suit-symbol trump)))))
                             (htm
                              (:div :style "display:flex;flex-wrap:wrap;justify-content:center;gap:8px;margin-bottom:8px"
                                (:span :class "br-badge br-badge-contract" (str (br-esc trump-badge)))
                                (:span :class "br-badge" (fmt "Your Tricks: ~d~:[~; / Target ~d~]"
                                                               (getf st :ns-tricks)
                                                               (plusp (or (getf lesson :target-tricks) 0))
                                                               (or (getf lesson :target-tricks) 0))))
                              (:div :class "br-table-grid"
                                (:div :class "br-seat-n"
                                  (:div :class (format nil "br-plaque~:[~; br-turn~]" (and (not locked?) (eq turn :north)))
                                        "N · Partner" (when (member :north humans) (htm (:span :class "br-tag br-tag-dum" "Dummy"))))
                                  (if (member :north humans)
                                      (str (the (render-academy-hand st :north north-hand "br-hand-north" h locked? allow-all? humans)))
                                      (htm (:div :class "br-hand-fan br-hand-north"
                                             (loop repeat (min 5 (length north-hand)) do
                                                   (htm (:div :class "br-card-btn br-static" (str (br-card-back-svg)))))))))
                                (:div :class "br-seat-w"
                                  (:div :class "br-plaque" "W · West")
                                  (:div :class "br-side-count" (fmt "~d card~:p" (length (cdr (assoc :west hands))))))
                                (:div :class "br-center"
                                  (:div :class (format nil "br-trick-mat~:[~; br-trick-faded~]" show-faded?)
                                    (:div :class "br-trick-slot-n"
                                      (let ((c (cdr (assoc :north plays))))
                                        (when c (htm (:div :class (if (eq win-seat :north) "br-trick-card br-trick-winner-card" "br-trick-card")
                                                           (str (br-card-svg c)))))))
                                    (:div :class "br-trick-slot-w"
                                      (let ((c (cdr (assoc :west plays))))
                                        (when c (htm (:div :class (if (eq win-seat :west) "br-trick-card br-trick-winner-card" "br-trick-card")
                                                           (str (br-card-svg c)))))))
                                    (:div :class "br-trick-compass" (str (if locked? "✓" (if turn (br-seat-short turn) "•"))))
                                    (:div :class "br-trick-slot-e"
                                      (let ((c (cdr (assoc :east plays))))
                                        (when c (htm (:div :class (if (eq win-seat :east) "br-trick-card br-trick-winner-card" "br-trick-card")
                                                           (str (br-card-svg c)))))))
                                    (:div :class "br-trick-slot-s"
                                      (let ((c (cdr (assoc :south plays))))
                                        (when c (htm (:div :class (if (eq win-seat :south) "br-trick-card br-trick-winner-card" "br-trick-card")
                                                           (str (br-card-svg c))))))))
                                  (unless locked?
                                    (htm (:div :class "br-trick-banner"
                                               (if (eq turn :north)
                                                   "Your turn: click a card in North (Dummy)!"
                                                   "Your turn: click a card in your South hand!")))))
                                (:div :class "br-seat-e"
                                  (:div :class "br-plaque" "E · East")
                                  (:div :class "br-side-count" (fmt "~d card~:p" (length (cdr (assoc :east hands))))))
                                (:div :class "br-seat-s"
                                  (:div :class (format nil "br-plaque~:[~; br-turn~]" (and (not locked?) (eq turn :south)))
                                        "S · You")
                                  (str (the (render-academy-hand st :south south-hand "br-hand-south" h locked? allow-all? humans))))))))
                         (let* ((step (br-academy-current-choice-step st))
                                (shands (and step (getf step :hands)))
                                (snorth (cdr (assoc :north shands)))
                                (ssouth (cdr (assoc :south shands)))
                                (sauc (and step (getf step :auction)))
                                (sbadge (and step (getf step :badge)))
                                (hcode (and h (getf h :code)))
                                (tried (getf st :last-tried)))
                           (htm
                            (when snorth
                              (htm
                               (:div :class "br-seat-n" :style "margin-bottom:8px"
                                 (:div :class "br-plaque" "N · Partner" (:span :class "br-tag br-tag-hcp" (fmt "~d HCP" (br-hand-hcp snorth))))
                                 (:div :class "br-hand-fan br-hand-north"
                                   (dolist (c snorth)
                                     (htm (:div :class "br-card-btn br-static" (str (br-card-svg c)))))))))
                            (:div :style "display:flex;justify-content:center;margin:6px 0"
                              (:div :class "br-ac-choice-box"
                                (when sbadge
                                  (htm (:div :style "display:inline-block;padding:3px 10px;border-radius:999px;background:#fef3c7;color:#92400e;font-size:12.5px;font-weight:700;margin-bottom:8px"
                                             (str (br-esc sbadge)))))
                                (when sauc
                                  (htm (:div :style "margin-bottom:8px"
                                             (str (br-render-auction-table (first sauc) (second sauc) nil t)))))
                                (when step
                                  (htm
                                   (:div :style "font-size:15px;font-weight:700;color:#111827;line-height:1.4"
                                         (str (br-esc (getf step :prompt))))
                                   (unless locked?
                                     (htm
                                      (:div :class "br-ac-choice-grid"
                                        (dolist (opt (getf step :options))
                                          (let* ((oc (getf opt :code))
                                                 (hinted? (and hcode (string-equal oc hcode)))
                                                 (tried? (and tried (string-equal oc tried))))
                                            (htm
                                             (:button :type "button"
                                                      :class (format nil "br-ac-choice-btn ~a~:[~; br-hinted~]~:[~; br-tried~]"
                                                                     (or (getf opt :css) "") hinted? tried?)
                                                      :data-ac-choice (br-esc oc)
                                                      :onclick (the (gdl-ajax-call :function-key :academy-pick-choice :arguments (list oc)))
                                                      (str (br-esc (getf opt :label))))))))))))))
                            (when ssouth
                              (htm
                               (:div :class "br-seat-s" :style "margin-top:8px"
                                 (:div :class "br-plaque" "S · Your Hand" (:span :class "br-tag br-tag-hcp" (fmt "~d HCP" (br-hand-hcp ssouth))))
                                 (:div :class "br-hand-fan br-hand-south"
                                   (dolist (c ssouth)
                                     (htm (:div :class "br-card-btn br-static" (str (br-card-svg c))))))))))))
                     (when fb
                       (let ((good? (eq (getf fb :kind) :good)))
                         (htm
                          (:div :id "br-ac-feedback"
                                :class (format nil "br-ac-feedback ~a" (if good? "br-ac-feedback-good" "br-ac-feedback-warn"))
                                :role "status" :aria-live "polite"
                                (str (if good? "Coach: " "Coach Tip: "))
                                (str (br-esc (getf fb :msg)))))))
                     (when part-done?
                       (htm
                        (:div :id "br-ac-part-done" :class "br-ac-complete"
                          (:div :style "font-family:Georgia,serif;font-size:16px;font-weight:700;margin-bottom:8px"
                                (fmt "Part ~d of ~d done ✓" part parts))
                          (:button :type "button" :id "br-ac-continue-btn" :class "br-btn br-btn-primary"
                                   :onclick (the (gdl-ajax-call :function-key :academy-next-part!))
                                   (fmt "Continue to Part ~d →" (1+ part))))))
                     (when (and h (not complete?))
                       (htm
                        (:div :id "br-ac-hint" :class "br-hint-box" :style "margin:6px auto"
                          (:strong "Hint: ") (str (br-esc (getf h :msg))))))
                     (when complete?
                       (htm
                        (:div :id "br-ac-complete-banner" :class "br-ac-complete"
                          (:div :style "font-family:Georgia,serif;font-size:18px;font-weight:700;margin-bottom:4px"
                                "Lesson Complete! ★")
                          (:p :style "margin:0 0 10px;font-size:13.5px;line-height:1.45"
                              (:strong "Key Takeaway: ") (str (br-esc (getf lesson :takeaway))))
                          (:div :style "display:flex;flex-wrap:wrap;gap:8px"
                            (if next-id
                                (htm (:button :type "button" :id "br-ac-next-btn" :class "br-btn br-btn-primary"
                                              :onclick (the (gdl-ajax-call :function-key :academy-start-lesson :arguments (list next-id)))
                                              (fmt "Next Lesson (~a) →" (br-esc next-id))))
                                (htm (:button :type "button" :id "br-ac-next-btn" :class "br-btn br-btn-primary"
                                              :onclick (the (gdl-ajax-call :function-key :play-minibridge
                                                                           :form-controls (list (the key-control) (the act-key-control) (the name-control))))
                                              "Graduate to MiniBridge →")))
                            (:button :type "button" :class "br-btn"
                                     :onclick (the (gdl-ajax-call :function-key :academy-tab! :arguments (list "curriculum")))
                                     "Curriculum"))))))))))))))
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
            (right-seat (br-next-seat top-seat))
            (cue (cond ((eq ph :scored) (format nil "trick:s~d" (the-object tbl board-no)))
                       ((and (eq ph :playing) (null (the-object tbl current-trick)) (plusp (length done)))
                        (format nil "trick:~d-~d" (the-object tbl board-no) (length done)))
                       ((and (eq ph :playing) (the-object tbl current-trick))
                        (format nil "card:~d-~d-~d" (the-object tbl board-no) (length done) (length (the-object tbl current-trick))))
                       ((and (eq ph :bidding) (plusp (length (the-object tbl calls))))
                        (format nil "bid:~d-~d" (the-object tbl board-no) (length (the-object tbl calls))))
                       (t ""))))
       (with-lhtml-string ()
         (:div :data-br-table (br-esc tname) :data-br-phase (br-esc (string-downcase (symbol-name ph)))
               :data-br-cue (br-esc cue)
           (when (plusp (length (the notice)))
             (htm (:div :class "br-notice" :role "status" :aria-live "polite" (str (br-esc (the notice))))))
           ;; Top Status Header Bar
           (:div :class "br-topbar"
             (:div :class "br-top-group"
               (:span :style "font-family:Georgia,serif;font-weight:700;font-size:17px;color:#fef3c7" "Biritch")
               (when (eq (the-object tbl table-mode) :minibridge)
                 (htm (:span :class "br-badge" :style "background:#fef3c7;color:#14532d" "MiniBridge")))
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
               (when (and (the (my-seat)) (the-object tbl (visitor-may-act? (the visitor-id))))
                 (htm
                  (:button :type "button" :id "br-hint-btn"
                           :class (format nil "br-btn br-btn-sm br-btn-dark~:[~; br-active~]" (not (null (the hint))))
                           :onclick (the (gdl-ajax-call :function-key :show-hint
                                                        :form-controls (list (the act-key-control))))
                           "Hint")))
               (when (and (the (my-seat)) (the-object tbl (may-claim? (the visitor-id))))
                 (let* ((dec (getf c :declarer))
                        (chk (br-count-sure-tricks (the-object tbl hands) dec (getf c :strain)))
                        (lbl (if (getf chk :all-sure?)
                                 (format nil "Claim (~d sure)" (getf chk :remaining-tricks))
                                 "Claim")))
                   (htm
                    (:button :type "button" :id "br-claim-btn" :class "br-btn br-btn-sm br-btn-dark"
                             :onclick (the (gdl-ajax-call :function-key :claim-tricks
                                                          :form-controls (list (the act-key-control))))
                             (str (br-esc lbl))))))
               (when (and (the (my-seat)) (the-object tbl (solo-mode-p)))
                 (if (the-object tbl (can-undo?))
                     (htm
                      (:button :type "button" :id "br-undo-btn" :class "br-btn br-btn-sm br-btn-dark"
                               :onclick (the (gdl-ajax-call :function-key :undo-action
                                                            :form-controls (list (the act-key-control))))
                               "Undo"))
                     (htm
                      (:button :type "button" :id "br-undo-btn" :class "br-btn br-btn-sm br-btn-dark"
                               :disabled "disabled" "Undo"))))
               (:button :type "button" :id "br-coach-btn"
                        :class (format nil "br-btn br-btn-sm br-btn-dark~:[~; br-active~]" (the show-coach))
                        :aria-pressed (if (the show-coach) "true" "false")
                        :onclick (the (gdl-ajax-call :function-key :toggle-coach))
                        (str (if (the show-coach) "Coach: On" "Coach: Off")))
               (:button :type "button" :id "br-conv-btn"
                        :class (format nil "br-btn br-btn-sm br-btn-dark~:[~; br-active~]" (the show-conv))
                        :onclick (the (gdl-ajax-call :function-key :toggle-conv-panel))
                        "Conventions")
               (:button :type "button" :id "br-guide-btn"
                        :class (format nil "br-btn br-btn-sm br-btn-dark~:[~; br-active~]" (the show-guide))
                        :onclick (the (gdl-ajax-call :function-key :toggle-guide))
                        "Quick Guide")
               (:button :type "button" :id "br-4c-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :aria-pressed "false"
                        :onclick "window.brToggle4color()"
                        "4-Color Deck")
               (:button :type "button" :id "br-large-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :aria-pressed "false"
                        :onclick "window.brToggleLargeCards()"
                        "Large Cards")
               (:button :type "button" :id "br-sound-btn" :class "br-btn br-btn-sm br-btn-dark"
                        :aria-pressed "true"
                        :onclick "window.brToggleSound()"
                        "Sound: On")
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
           ;; Collapsible Compact Convention Card
           (when (the show-conv)
             (let ((cv (the-object tbl conventions)))
               (htm
                (:div :id "br-conv-card" :class "br-guide-panel" :style "margin:8px 0;padding:10px 14px"
                  (:div :class "br-guide-head" :style "margin-bottom:8px;padding-bottom:6px"
                    (:h2 :style "font-size:15px" "SAYC Convention Card")
                    (:button :type "button" :class "br-btn br-btn-sm"
                             :onclick (the (gdl-ajax-call :function-key :toggle-conv-panel)) "Close"))
                  (:p :style "font-size:12.5px;color:#374151;margin:0 0 8px"
                      "Base system: Standard American Yellow Card (15–17 1NT, 5-card majors, better minor, Stayman 2♣, Jacoby Transfers 2♦/2♥, Strong 2♣). Toggle optional conventions:")
                  (:div :style "display:flex;flex-wrap:wrap;gap:6px"
                    (dolist (spec '(("weak-twos" :weak-twos "Weak Twos (2♦/2♥/2♠)")
                                    ("takeout-neg-doubles" :takeout-neg-doubles "Takeout & Negative Doubles")
                                    ("rkcb-1430" :rkcb-1430 "RKCB 1430 (4NT)")
                                    ("gerber" :gerber "Gerber (4♣ over NT)")))
                      (let* ((code (first spec))
                             (kw (second spec))
                             (lbl (third spec))
                             (on? (br-conv-on? cv kw)))
                        (htm
                         (:button :type "button"
                                  :class (format nil "br-btn br-btn-sm~:[~; br-btn-primary~]" on?)
                                  :data-conv (br-esc code)
                                  :aria-pressed (if on? "true" "false")
                                  :onclick (the (gdl-ajax-call :function-key :toggle-convention
                                                               :arguments (list code)
                                                               :form-controls (list (the act-key-control))))
                                  (fmt "~a: ~a" lbl (if on? "On" "Off")))))))))))
           ;; Beginner Coach Plain-English Bar
           (when (the show-coach)
             (str (the (render-coach-bar tbl))))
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
                   (:minibridge-choose (str (the (render-minibridge-picker tbl))))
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
                     (:div :class (format nil "br-lt-item~:[~; br-trick-winner-card~]" (eq (car p) (getf last-done :winner)))
                       (:span (fmt "~a~:[~; ★~]" (br-seat-short (car p)) (eq (car p) (getf last-done :winner))))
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
                   (:button :type "button" :id "br-drawer-replay-btn" :class "br-btn br-btn-sm"
                            :onclick (the (gdl-ajax-call :function-key :replay-hand
                                                         :form-controls (list (the act-key-control))))
                            "Replay hand")
                   (:button :type "button" :class "br-btn br-btn-sm"
                            :onclick (the (gdl-ajax-call :function-key :next-deal
                                                         :form-controls (list (the act-key-control))))
                            "Next deal")
                   (:button :type "button" :class "br-btn br-btn-sm"
                            :onclick (the (gdl-ajax-call :function-key :new-match
                                                         :form-controls (list (the act-key-control))))
                            "New match")
                   (:button :type "button" :id "br-scoring-btn" :class "br-btn br-btn-sm"
                            :onclick (the (gdl-ajax-call :function-key :toggle-scoring-mode
                                                         :form-controls (list (the act-key-control))))
                            (str (if (eq (the-object tbl scoring-mode) :rubber)
                                     "Scoring: Rubber"
                                     "Scoring: Duplicate"))))
                 (when (eq (the-object tbl scoring-mode) :rubber)
                   (str (br-render-rubber-pad (the-object tbl rubber-state))))
                 (when (eq (the-object tbl match-mode) :imp-4)
                   (str (br-render-imp-board (the-object tbl imp-results) (the-object tbl board-no))))
                 (:details :id "br-pbn-panel" :style "margin-top:10px;text-align:left"
                   (:summary :style "cursor:pointer;font-size:12.5px;font-weight:700;color:#374151" "Export / Import Deal (.pbn / .lin)")
                   (:div :style "margin-top:6px;display:flex;flex-direction:column;gap:6px"
                     ;; The export names all four hands, so it is written into the page
                     ;; only once the hand is over; before that it would show every seat
                     ;; the other players' cards.
                     (unless (member (the-object tbl phase) '(:scored :passed-out))
                       (htm (:div :class "br-note" :style "font-size:11.5px"
                                  "The deal can be exported once the hand is over.")))
                     (when (and (the-object tbl initial-hands)
                                (member (the-object tbl phase) '(:scored :passed-out)))
                       (let ((pbn (br-export-pbn (the-object tbl initial-hands) (the-object tbl board-no)
                                                 (the-object tbl dealer) (the-object tbl vul)
                                                 (the-object tbl calls) c
                                                 (the-object tbl ns-tricks) (the-object tbl ew-tricks)))
                             (lin (br-export-lin (the-object tbl initial-hands) (the-object tbl board-no)
                                                 (the-object tbl dealer) (the-object tbl vul)
                                                 (the-object tbl calls))))
                         (htm
                          (:div :style "display:flex;justify-content:space-between;align-items:center;font-size:11.5px;font-weight:700;color:#4b5563"
                            (:span "PBN")
                            (:button :type "button" :class "br-btn br-btn-sm" :onclick "window.brCopyEl('br-pbn-out')" "Copy PBN"))
                          (:textarea :id "br-pbn-out" :readonly "readonly" :rows "4"
                                     :style "width:100%;font-family:monospace;font-size:11px;border:1px solid #d1d5db;border-radius:6px;padding:4px"
                                     (str (br-esc pbn)))
                          (:div :style "display:flex;justify-content:space-between;align-items:center;font-size:11.5px;font-weight:700;color:#4b5563"
                            (:span "BBO LIN")
                            (:button :type "button" :class "br-btn br-btn-sm" :onclick "window.brCopyEl('br-lin-out')" "Copy LIN"))
                          (:input :id "br-lin-out" :type "text" :readonly "readonly" :class "br-link-box"
                                  :value (br-esc lin)))))
                     (:div :style "font-size:11.5px;font-weight:700;color:#4b5563;margin-top:2px" "Paste .pbn or .lin deal to load:")
                     (:div :class "br-chat-form"
                       (str (the import-control form-control))
                       (:button :type "button" :id "br-import-btn" :class "br-btn br-btn-primary br-btn-sm"
                                :onclick (the (gdl-ajax-call :function-key :import-deal
                                                             :form-controls (list (the act-key-control) (the import-control))))
                                "Import")))))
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
                   (str (br-render-auction-table (the-object tbl dealer) (the-object tbl calls) (the-object tbl conventions))))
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
                                 (:td (fmt "~d" (getf h :ew-delta)))))))))))
               ;; Table Chat
               (:div
                 (:h3 "Table Chat")
                 (:div :id "br-chat-log" :class "br-chat-log"
                   (let ((msgs (the-object tbl chat-messages)))
                     (if (null msgs)
                         (htm (:span :style "color:#9ca3af" "No messages yet. Say hello to the table!"))
                         (dolist (m msgs)
                           (htm (:div :class "br-chat-msg"
                                  (:span :class "br-chat-who" (str (br-esc (getf m :sender))) ":")
                                  (:span (str (br-esc (getf m :text))))))))))
                 (:div :class "br-chat-form"
                   (str (the chat-control form-control))
                   (:button :type "button" :id "br-chat-send-btn" :class "br-btn br-btn-primary br-btn-sm"
                            :onclick (the (gdl-ajax-call :function-key :send-chat
                                                         :form-controls (list (the act-key-control) (the chat-control))))
                            "Send")))))))))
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
   (start-imp-match ()
     (when (the (key-ok?))
       (the (register-name!))
       (the (set-slot! :academy-open? nil))
       (the (set-slot! :watch-only nil))
       (the (set-slot! :show-games nil))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :review-trick nil))
       (the (set-slot! :notice ""))
       (let ((me (the visitor-id))
             (name (br-fresh-table-name)))
         (when me
           (when (the shared) (the-object (the shared) (leave-seat! me)))
           (the (switch-table! name))
           (the-object (the table-control) (set-slot! :value name))
           (let ((tbl (the shared)))
             (the-object tbl (watch! self))
             (the-object tbl (start-imp-match! me))
             (the (sync!))))))
     nil)
   (import-deal ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)) (not (the (hold-for-hand?))))
       (let* ((raw (or (the import-control value) ""))
              (parsed (br-import-deal-string raw)))
         (the-object (the import-control) (set-slot! :value ""))
         (if parsed
             (progn
               (the (set-slot! :hint nil))
               (the (set-slot! :review-trick nil))
               (the (set-slot! :show-last-trick nil))
               (the-object (the shared) (load-imported-deal! parsed))
               (the (set-slot! :notice "Deal imported!"))
               (the (sync!)))
             (the (set-slot! :notice "Invalid PBN or LIN deal string — check that all 52 cards are valid.")))))
     nil)
   (play-computer ()
     (when (the (key-ok?))
       (the (register-name!))
       (the (set-slot! :academy-open? nil))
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
       (the (set-slot! :academy-open? nil))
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
           (the (set-slot! :hint nil))
           (let ((r (the-object (the shared) (bid! (the visitor-id) bid))))
             (the (set-slot! :notice (if (eq r :ok) "" "That bid is not legal right now."))))
           (the (sync!)))))
     nil)
   (play-card (card-code)
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (let ((card (br-parse-card card-code)))
         (when card
           (the (set-slot! :hint nil))
           (let ((r (the-object (the shared) (play! (the visitor-id) card))))
             (the (set-slot! :notice (if (eq r :ok) "" "You must follow suit if able."))))
           (the (sync!)))))
     nil)
   (replay-hand ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)) (not (the (hold-for-hand?))))
       (the (set-slot! :hint nil))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :review-trick nil))
       (the (set-slot! :notice ""))
       (the-object (the shared) (replay-hand!))
       (the (sync!)))
     nil)
   (scrub-trick (idx-str)
     (when (the shared)
       (let* ((n (length (the-object (the shared) completed-tricks)))
              (k (ignore-errors (parse-integer (or idx-str "") :junk-allowed t))))
         (the (set-slot! :review-trick (if (and k (<= 1 k n)) k nil)))))
     nil)
   (scrub-step (dir)
     (when (the shared)
       (let* ((n (length (the-object (the shared) completed-tricks)))
              (cur (the review-trick)))
         (cond ((or (zerop n) (string= dir "live"))
                (the (set-slot! :review-trick nil)))
               ((string= dir "first")
                (the (set-slot! :review-trick 1)))
               ((string= dir "last")
                (the (set-slot! :review-trick n)))
               ((string= dir "prev")
                (the (set-slot! :review-trick (max 1 (if cur (1- cur) n)))))
               ((string= dir "next")
                (if (or (null cur) (>= cur n))
                    (the (set-slot! :review-trick nil))
                    (the (set-slot! :review-trick (1+ cur))))))))
     nil)
   (next-deal ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)) (not (the (hold-for-hand?))))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :review-trick nil))
       (the (set-slot! :notice ""))
       (the-object (the shared) (next-deal!))
       (the (sync!)))
     nil)
   (new-match ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)) (not (the (hold-for-hand?))))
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
   (toggle-guide ()
     (the (set-slot! :show-guide (not (the show-guide))))
     nil)
   (toggle-conv-panel ()
     (the (set-slot! :show-conv (not (the show-conv))))
     nil)
   (toggle-coach ()
     (the (set-slot! :show-coach (not (the show-coach))))
     nil)
   (play-minibridge ()
     (when (the (key-ok?))
       (the (register-name!))
       (the (set-slot! :academy-open? nil))
       (the (set-slot! :watch-only nil))
       (the (set-slot! :show-games nil))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :review-trick nil))
       (the (set-slot! :hint nil))
       (the (set-slot! :notice ""))
       (let ((me (the visitor-id))
             (name (br-fresh-table-name)))
         (when me
           (when (the shared) (the-object (the shared) (leave-seat! me)))
           (the (switch-table! name))
           (the-object (the table-control) (set-slot! :value name))
           (let ((tbl (the shared)))
             (the-object tbl (watch! self))
             (the-object tbl (setup-minibridge! me))
             (the (sync!))))))
     nil)
   (select-mb-strain (code)
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (let ((st (cond ((string-equal code "S") :spades)
                       ((string-equal code "H") :hearts)
                       ((string-equal code "D") :diamonds)
                       ((string-equal code "C") :clubs)
                       ((string-equal code "NT") :nt))))
         (when st
           (the-object (the shared) (select-minibridge-strain! (the visitor-id) st))
           (the (sync!)))))
     nil)
   (choose-mb-contract (strain-code level-code)
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (let ((st (cond ((string-equal strain-code "S") :spades)
                       ((string-equal strain-code "H") :hearts)
                       ((string-equal strain-code "D") :diamonds)
                       ((string-equal strain-code "C") :clubs)
                       ((string-equal strain-code "NT") :nt)))
             (lvl (cond ((string-equal level-code "PS") :part-score)
                        ((string-equal level-code "GAME") :game)
                        ((string-equal level-code "SLAM") :slam))))
         (when (and st lvl)
           (the-object (the shared) (choose-minibridge-contract! (the visitor-id) st lvl))
           (the (sync!)))))
     nil)
   (merge-academy-sync! ()
     (let ((raw (or (the academy-sync-control value) "")))
       (when (plusp (length raw))
         (let ((cur (copy-list (the academy-completed))))
           (dolist (tok (br-split-char raw #\,))
             (let ((clean (string-trim " " tok)))
               (when (and (br-academy-lesson clean) (not (member clean cur :test #'string=)))
                 (push clean cur))))
           (the (set-slot! :academy-completed (nreverse cur)))))))
   (record-academy-completion! (st)
     (when (and st (getf st :complete?))
       (let ((lid (getf st :id)))
         (unless (member lid (the academy-completed) :test #'string=)
           (the (set-slot! :academy-completed (append (the academy-completed) (list lid))))))))
   (open-academy ()
     (the (key-ok?))
     (the (merge-academy-sync!))
     (the (set-slot! :show-games nil))
     (the (set-slot! :show-guide nil))
     (the (set-slot! :academy-term-id nil))
     (the (set-slot! :academy-tab :curriculum))
     (the (set-slot! :academy-open? t))
     nil)
   (open-glossary ()
     (the (key-ok?))
     (the (merge-academy-sync!))
     (the (set-slot! :show-games nil))
     (the (set-slot! :show-guide nil))
     (the (set-slot! :academy-term-id nil))
     (the (set-slot! :academy-tab :glossary))
     (the (set-slot! :academy-open? t))
     nil)
   (academy-tab! (tab-code)
     (let ((tab (cond ((string-equal tab-code "glossary") :glossary)
                      ((string-equal tab-code "lesson") :lesson)
                      (t :curriculum))))
       (the (set-slot! :academy-term-id nil))
       (the (set-slot! :academy-tab tab))
       (the (set-slot! :academy-open? t)))
     nil)
   (academy-start-lesson (id)
     (when (br-academy-lesson id)
       (the (set-slot! :academy-lesson-id id))
       (the (set-slot! :academy-state (br-academy-init-lesson id)))
       (the (set-slot! :academy-term-id nil))
       (the (set-slot! :academy-tab :lesson))
       (the (set-slot! :academy-open? t)))
     nil)
   (academy-play-card (code)
     (let ((st (the academy-state)))
       (when st
         (let ((next (br-academy-step-play st code)))
           (the (set-slot! :academy-state next))
           (the (record-academy-completion! next)))))
     nil)
   (academy-pick-choice (code)
     (let ((st (the academy-state)))
       (when st
         (let ((next (br-academy-step-choice st code)))
           (the (set-slot! :academy-state next))
           (the (record-academy-completion! next)))))
     nil)
   (academy-hint! ()
     (let ((st (the academy-state)))
       (when st
         (the (set-slot! :academy-state (br-academy-hint st)))))
     nil)
   (academy-next-part! ()
     (let ((st (the academy-state)))
       (when st
         (the (set-slot! :academy-state (br-academy-next-part st)))
         (the (set-slot! :academy-term-id nil))))
     nil)
   (academy-undo! ()
     (let ((st (the academy-state)))
       (when st
         (the (set-slot! :academy-state (br-academy-undo st)))))
     nil)
   (academy-reset! ()
     (let ((lid (the academy-lesson-id)))
       (when (br-academy-lesson lid)
         (the (set-slot! :academy-state (br-academy-init-lesson lid)))
         (the (set-slot! :academy-term-id nil))))
     nil)
   (academy-toggle-term (term-name)
     (the (set-slot! :academy-term-id
                     (if (string-equal (or (the academy-term-id) "") term-name)
                         nil
                         term-name)))
     nil)
   (academy-close ()
     (the (set-slot! :academy-open? nil))
     nil)
   (toggle-convention (code)
     (when (and (the shared) (the (act-ok?)) (the (my-seat)) (not (the (hold-for-hand?))))
       (let ((kw (cond ((string= code "weak-twos") :weak-twos)
                       ((string= code "takeout-neg-doubles") :takeout-neg-doubles)
                       ((string= code "rkcb-1430") :rkcb-1430)
                       ((string= code "gerber") :gerber))))
         (when kw
           (the (set-slot! :hint nil))
           (the-object (the shared) (toggle-convention! kw))
           (the (sync!)))))
     nil)
   (hold-for-hand? ()
     ;; True, with a notice, when other people are at the table and the hand is in progress.
     (unless (the-object (the shared) (between-hands-or-solo?))
       (the (set-slot! :notice "With other players at the table, that waits until the hand is over."))
       t))
   (clear-hint ()
     (the (set-slot! :hint nil))
     nil)
   (show-hint ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (let ((tbl (the shared))
             (me (the visitor-id)))
         (when (the-object tbl (visitor-may-act? me))
           (let ((ph (the-object tbl phase))
                 (seat (the-object tbl turn)))
             (cond
               ((eq ph :bidding)
                (let* ((hand (cdr (assoc seat (the-object tbl hands))))
                       (h (br-ai-hint-bid hand (the-object tbl dealer) (the-object tbl calls) seat (the-object tbl conventions))))
                  (the (set-slot! :hint (append (list :kind :bid :seat seat) h)))))
               ((eq ph :playing)
                (let* ((c (the-object tbl contract))
                       (dec (getf c :declarer))
                       (dum (getf c :dummy))
                       (hand (cdr (assoc seat (the-object tbl hands))))
                       (dum-hand (when (the-object tbl dummy-exposed?)
                                   (cdr (assoc dum (the-object tbl hands)))))
                       (strain (getf c :strain))
                       (h (br-ai-hint-card hand strain (the-object tbl current-trick) seat
                                           :dummy-hand dum-hand
                                           :completed-tricks (the-object tbl completed-tricks)
                                           :declarer dec)))
                  (the (set-slot! :hint (append (list :kind :card :seat seat) h))))))))))
     nil)
   (claim-tricks ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (the (set-slot! :hint nil))
       (let ((r (the-object (the shared) (claim! (the visitor-id)))))
         (the (set-slot! :notice (case r
                                   (:ok "")
                                   (:proposed "Claim proposed to opponents.")
                                   (:refused "The defenders decline your claim: they can still take more of the tricks left. Play on.")
                                   (t "Cannot claim right now.")))))
       (the (sync!)))
     nil)
   (accept-claim ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (the-object (the shared) (respond-claim! (the visitor-id) t))
       (the (sync!)))
     nil)
   (decline-claim ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (the-object (the shared) (respond-claim! (the visitor-id) nil))
       (the (sync!)))
     nil)
   (toggle-scoring-mode ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)) (not (the (hold-for-hand?))))
       (the (set-slot! :hint nil))
       (the (set-slot! :show-last-trick nil))
       (the (set-slot! :notice ""))
       (the-object (the shared) (toggle-scoring-mode!))
       (the (sync!)))
     nil)
   (send-chat ()
     (when (and (the shared) (the (act-ok?)))
       (let ((txt (or (the chat-control value) "")))
         (the-object (the chat-control) (set-slot! :value ""))
         (the-object (the shared) (post-chat! (the visitor-id) txt))
         (the (sync!))))
     nil)
   (undo-action ()
     (when (and (the shared) (the (act-ok?)) (the (my-seat)))
       (the (set-slot! :hint nil))
       (the (set-slot! :notice ""))
       (the-object (the shared) (undo! (the visitor-id)))
       (the (sync!)))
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
   (chat-control :type 'text-form-control :default "" :domain :string)
   (import-control :type 'text-form-control :default "" :domain :string)
   (academy-sync-control :type 'text-form-control :default "" :domain :string)
   (guide-section :type 'base-html-div :inner-html (the guide-html))
   (academy-section :type 'base-html-div :inner-html (the academy-html))
   (table-section :type 'base-html-div :inner-html (the table-html))
   (games-section :type 'base-html-div :inner-html (the games-html))
   (beat-section :type 'base-html-div :inner-html (the beat-html))))
