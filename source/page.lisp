;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/page.lisp -- CSS stylesheet, Parenscript client script, and HTML rendering helpers.
;;; Biritch, Contract Bridge in Gendl.  The deployable single file is built from
;;; source/ in file-ordering.sexp order by build/handover.lisp.

(in-package :biritch)

(defparameter *br-favicon-data-uri*
  "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 64 64'%3E%3Crect width='64' height='64' rx='14' fill='%2312472b'/%3E%3Crect x='3' y='3' width='58' height='58' rx='11' fill='none' stroke='%23217346' stroke-width='2'/%3E%3Cg transform='rotate(-12 24 34)'%3E%3Crect x='9' y='10' width='32' height='44' rx='5' fill='%23f3ece0' stroke='%232b190d' stroke-width='2'/%3E%3Cpath fill='%23c81e1e' transform='translate(17.5 23) scale(0.75)' d='M0 9C-2.5 5.5-8.8 2-8.8-2.8C-8.8-6.2-6-8.6-3.2-8.6C-1.4-8.6-0.2-7.3 0-5.8C0.2-7.3 1.4-8.6 3.2-8.6C6-8.6 8.8-6.2 8.8-2.8C8.8 2 2.5 5.5 0 9Z'/%3E%3C/g%3E%3Cg transform='rotate(7 39 34)'%3E%3Crect x='23' y='10' width='32' height='44' rx='5' fill='%23fbf8f1' stroke='%232b190d' stroke-width='2'/%3E%3Cpath fill='%2318181b' transform='translate(39 32) scale(1.35)' d='M0-9C-3-4-8.5-1-8.5 3C-8.5 6-6 7.5-3.5 7.5C-1.8 7.5-0.8 6.5-0.5 5.5C-0.7 7.5-2 8.8-3.8 9.3L3.8 9.3C2 8.8 0.7 7.5 0.5 5.5C0.8 6.5 1.8 7.5 3.5 7.5C6 7.5 8.5 6 8.5 3C8.5-1 3-4 0-9Z'/%3E%3C/g%3E%3C/svg%3E"
  "Inline SVG favicon data URI for Biritch.")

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
.br-btn:focus-visible,.br-bid-btn:focus-visible,.br-scrub-btn:focus-visible,.br-bid-cell:focus-visible{outline:2.5px solid #fbbf24;outline-offset:2px}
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
@keyframes br-slide-n{from{opacity:0;transform:translateY(-16px) scale(.94)}to{opacity:1;transform:none}}
@keyframes br-slide-s{from{opacity:0;transform:translateY(16px) scale(.94)}to{opacity:1;transform:none}}
@keyframes br-slide-w{from{opacity:0;transform:translateX(-16px) scale(.94)}to{opacity:1;transform:none}}
@keyframes br-slide-e{from{opacity:0;transform:translateX(16px) scale(.94)}to{opacity:1;transform:none}}
.br-trick-card{width:clamp(54px,7vw,70px);filter:drop-shadow(0 4px 8px rgba(0,0,0,.45));transition:transform .16s ease,opacity .16s ease}
.br-trick-slot-n .br-trick-card{animation:br-slide-n .18s ease-out}
.br-trick-slot-s .br-trick-card{animation:br-slide-s .18s ease-out}
.br-trick-slot-w .br-trick-card{animation:br-slide-w .18s ease-out}
.br-trick-slot-e .br-trick-card{animation:br-slide-e .18s ease-out}
.br-trick-faded .br-trick-card{opacity:.8;animation:none}
.br-trick-winner-card .br-card-svg{box-shadow:0 0 0 2.5px #fbbf24;border-radius:7px}
.br-scrubber{display:flex;flex-wrap:wrap;align-items:center;justify-content:center;gap:4px;margin-top:8px;padding:6px 8px;background:rgba(7,26,15,.68);border:1px solid rgba(255,255,255,.16);border-radius:10px;max-width:100%}
.br-scrub-btn{appearance:none;border:1px solid rgba(255,255,255,.25);background:rgba(255,255,255,.1);color:#f8fafc;border-radius:6px;padding:3px 7px;font-size:12px;font-weight:700;cursor:pointer;min-height:26px}
.br-scrub-btn:hover:not(:disabled){background:rgba(255,255,255,.24)}
.br-scrub-btn:disabled{opacity:.38;cursor:not-allowed}
.br-scrub-btn.br-active{background:#fbbf24;border-color:#f59e0b;color:#111827}
.br-review-banner{display:flex;flex-wrap:wrap;align-items:center;justify-content:center;gap:8px;margin-top:6px;padding:5px 12px;border-radius:999px;background:#fef3c7;color:#78350f;border:1px solid #f59e0b;font-size:12.5px;font-weight:700}
@media (prefers-reduced-motion: reduce){.br-trick-card,.br-card-btn{animation:none !important;transition:none !important}}
.br-trick-banner{margin-top:6px;padding:4px 12px;border-radius:999px;background:rgba(7,26,15,.72);color:#fef3c7;font-size:12.5px;font-weight:600;text-align:center}

/* Bidding Area & Bidding Box */
.br-bid-area{width:min(460px,100%);background:rgba(255,253,248,.96);color:#1f2937;border-radius:14px;padding:12px;box-shadow:0 8px 24px rgba(0,0,0,.32);border:1px solid #d6d3c9}
.br-auction-tbl{width:100%;border-collapse:collapse;font-size:13px;margin-bottom:10px;text-align:center}
.br-auction-tbl th{background:#f3f4f6;color:#374151;padding:4px 6px;border-bottom:1px solid #d1d5db;font-weight:700}
.br-auction-tbl td{padding:4px 6px;border-bottom:1px solid #f3f4f6;font-weight:700}
.br-bid-cell{appearance:none;border:none;background:transparent;font:inherit;font-weight:700;cursor:pointer;padding:2px 6px;border-radius:5px;width:100%;transition:background .12s}
.br-bid-cell:hover,.br-bid-cell.br-bid-sel{background:#fef3c7}
.br-bid-meaning{font-size:12px;color:#374151;background:#f8fafc;border:1px solid #e2e8f0;border-radius:7px;padding:5px 8px;margin:-4px 0 8px;text-align:left;min-height:26px}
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

/* Score Overlay Card & 4-Hand Review */
.br-score-card{width:min(540px,100%);background:#fffdf8;color:#1f2937;border-radius:14px;padding:14px 16px;box-shadow:0 10px 28px rgba(0,0,0,.38);border:2px solid #d4a017;text-align:center}
.br-claim-box{background:#eff6ff;color:#1e3a8a;border:1.5px solid #3b82f6;border-radius:10px;padding:8px 12px;margin:6px 0;font-size:13px;text-align:center;width:min(440px,100%)}
.br-review-wrap{margin:10px 0 12px;text-align:left;border-top:1px solid #e5e7eb;padding-top:10px}
.br-review-title{font-size:12px;font-weight:700;text-transform:uppercase;letter-spacing:.04em;color:#4b5563;margin:0 0 6px;text-align:center}
.br-review-grid{display:grid;grid-template-columns:1fr 1fr;gap:6px}
.br-review-hand{background:#faf8f2;border:1px solid #e5e0d0;border-radius:8px;padding:6px 8px;font-size:12px;line-height:1.35}
.br-review-head{display:flex;justify-content:space-between;align-items:center;font-weight:700;color:#111827;margin-bottom:3px;border-bottom:1px solid #ece7d9;padding-bottom:2px}
.br-review-suit{font-weight:700;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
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

/* Hint banner & highlighted suggestion */
.br-hint-box{background:#fffbeb;color:#78350f;border:1.5px solid #f59e0b;border-radius:10px;padding:8px 12px;margin:6px 0 8px;font-size:13px;line-height:1.4;text-align:left;box-shadow:0 4px 12px rgba(0,0,0,.16);width:min(460px,100%)}
.br-hint-head{display:flex;justify-content:space-between;align-items:center;gap:8px;margin-bottom:2px}
.br-hint-pick{display:inline-block;background:#fef3c7;border:1px solid #d97706;color:#92400e;font-weight:800;padding:1px 7px;border-radius:6px;font-size:12.5px}
.br-bid-btn.br-hinted{outline:2.5px solid #f59e0b;outline-offset:1px;box-shadow:0 0 0 4px rgba(251,191,36,.38)}
.br-card-btn.br-hinted{transform:translateY(-14px);z-index:18;filter:drop-shadow(0 10px 16px rgba(251,191,36,.72))}
.br-card-btn.br-hinted .br-card-svg{box-shadow:0 0 0 2.5px #fbbf24;border-radius:7px}

/* Collapsible Bridge Quick Guide */
.br-guide-panel{background:#fffdf8;color:#1f2937;border:1.5px solid #d4a017;border-radius:14px;padding:14px 16px;margin:0 auto 12px;max-width:1140px;box-shadow:0 6px 18px rgba(0,0,0,.08);text-align:left}
.br-guide-head{display:flex;justify-content:space-between;align-items:center;gap:10px;border-bottom:1px solid #e5e7eb;padding-bottom:8px;margin-bottom:10px}
.br-guide-head h2{margin:0;font-family:Georgia,serif;font-size:18px;color:#111827}
.br-guide-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(220px,1fr));gap:12px}
.br-guide-card{background:#faf8f2;border:1px solid #e7e2d3;border-radius:10px;padding:10px 12px;font-size:13px;line-height:1.45}
.br-guide-card h3{margin:0 0 5px;font-size:13.5px;font-weight:700;color:#14532d}
.br-guide-card p{margin:0 0 4px}
.br-guide-card p:last-child{margin-bottom:0}

/* Rubber Bridge We/They Score Pad & Table Chat */
.br-rubber-pad{background:#faf8f2;border:1px solid #d6d0be;border-radius:9px;padding:8px 10px;margin:8px 0;font-size:12.5px}
.br-rubber-grid{display:grid;grid-template-columns:1fr 1fr;text-align:center}
.br-rubber-col{padding:2px 6px}
.br-rubber-col:first-child{border-right:1.5px solid #9ca3af}
.br-rubber-head{font-weight:800;color:#14532d;padding-bottom:3px;border-bottom:1px solid #e5e7eb}
.br-rubber-above{padding:4px 0;color:#374151;min-height:22px}
.br-rubber-line{border-top:2px solid #1f2937;padding:4px 0;font-weight:800;color:#111827}
.br-chat-log{max-height:135px;overflow-y:auto;background:#f9fafb;border:1px solid #e5e7eb;border-radius:8px;padding:6px 8px;margin-bottom:6px;font-size:12.5px;line-height:1.4;text-align:left}
.br-chat-msg{margin-bottom:3px;word-break:break-word}
.br-chat-msg:last-child{margin-bottom:0}
.br-chat-who{font-weight:700;color:#14532d;margin-right:4px}
.br-chat-form{display:flex;gap:6px;align-items:center}
.br-chat-form input{flex:1;min-width:0;padding:6px 8px;border:1px solid #d1d5db;border-radius:7px;font-size:13px}

/* Jumbo-Index Large Cards accessibility mode */
.br-face-jumbo{display:none}
.br-wrap.br-large-cards{max-width:1320px;padding-top:4px}
.br-wrap.br-large-cards .br-face-std{display:none}
.br-wrap.br-large-cards .br-face-jumbo{display:block}
.br-wrap.br-large-cards .br-felt{padding:8px 10px 10px}
.br-wrap.br-large-cards .br-table-grid{gap:6px;grid-template-rows:auto auto auto}
.br-wrap.br-large-cards .br-seat-n,.br-wrap.br-large-cards .br-seat-s{gap:4px;margin-top:0}
.br-wrap.br-large-cards .br-hand-fan{flex-wrap:wrap;row-gap:8px;padding:6px 6px 2px 46px}
.br-wrap.br-large-cards .br-hand-south .br-card-btn{width:clamp(92px,7.6vw,108px);margin-left:-42px}
.br-wrap.br-large-cards .br-hand-south .br-card-btn:first-child{margin-left:-42px}
.br-wrap.br-large-cards .br-hand-north{padding:4px 6px 2px 36px}
.br-wrap.br-large-cards .br-hand-north .br-card-btn{width:clamp(72px,6.2vw,88px);margin-left:-32px}
.br-wrap.br-large-cards .br-hand-north .br-card-btn:first-child{margin-left:-32px}
.br-wrap.br-large-cards .br-trick-mat{width:min(390px,100%);min-height:210px;grid-template-rows:auto 34px auto;padding:6px}
.br-wrap.br-large-cards .br-trick-slot-n{margin-bottom:-10px}
.br-wrap.br-large-cards .br-trick-slot-s{margin-top:-10px}
.br-wrap.br-large-cards .br-trick-card{width:clamp(72px,6.2vw,84px)}
.br-wrap.br-large-cards .br-badge{font-size:14px;padding:4px 11px}
.br-wrap.br-large-cards .br-badge-contract{font-size:15.5px}
.br-wrap.br-large-cards .br-plaque{font-size:14px;padding:4px 11px}
.br-wrap.br-large-cards .br-bid-area{width:min(520px,100%)}
.br-wrap.br-large-cards .br-bid-btn{font-size:16px;min-height:42px}
.br-wrap.br-large-cards .br-hint-box{font-size:15px;padding:8px 12px;width:min(520px,100%)}
.br-wrap.br-large-cards .br-trick-banner{font-size:14.5px;padding:5px 12px}
.br-wrap.br-large-cards .br-lt-item .br-card-svg{width:64px}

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
  /* Mobile Large Cards: clean 2-row wrapped jumbo fan with zero horizontal overflow */
  .br-wrap.br-large-cards .br-hand-fan{padding:8px 4px 4px 22px;row-gap:8px}
  .br-wrap.br-large-cards .br-hand-south .br-card-btn{width:62px;margin-left:-18px}
  .br-wrap.br-large-cards .br-hand-south .br-card-btn:first-child{margin-left:-18px}
  .br-wrap.br-large-cards .br-hand-north{padding-left:20px}
  .br-wrap.br-large-cards .br-hand-north .br-card-btn{width:54px;margin-left:-16px}
  .br-wrap.br-large-cards .br-hand-north .br-card-btn:first-child{margin-left:-16px}
  .br-wrap.br-large-cards .br-trick-mat{min-height:200px}
  .br-wrap.br-large-cards .br-trick-card{width:58px}
  .br-wrap.br-large-cards .br-badge{font-size:12.5px;padding:4px 8px}
  .br-wrap.br-large-cards .br-plaque{font-size:12px;padding:3px 7px}
  .br-wrap.br-large-cards .br-bid-btn{font-size:13.5px;min-height:36px}
  .br-wrap.br-large-cards .br-hint-box{font-size:13.5px;padding:8px 10px}
  .br-wrap.br-large-cards .br-trick-banner{font-size:13px;padding:5px 10px}
}

/* Landing featured Learn Bridge card */
.br-cards-grid-3{grid-template-columns:repeat(auto-fit,minmax(255px,1fr));max-width:980px;margin:0 auto 16px}
.br-panel-card-featured{border:2px solid #166534;background:linear-gradient(180deg,#f0fdf4 0%,#ffffff 38%)}
.br-ac-pill{display:inline-block;padding:2px 9px;border-radius:999px;background:#dcfce7;color:#14532d;font-size:11.5px;font-weight:700;margin-bottom:6px}

/* Beginner Coach strip & bidding preview */
.br-coach-bar{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px;background:linear-gradient(90deg,#143d27 0%,#194c31 100%);color:#fef3c7;border-left:6px solid #4a2c1a;border-right:6px solid #4a2c1a;padding:7px 14px;font-size:12.5px;border-bottom:1px solid rgba(251,191,36,.28)}
.br-coach-pills{display:flex;flex-wrap:wrap;align-items:center;gap:6px}
.br-coach-badge{display:inline-flex;align-items:center;gap:5px;padding:3px 9px;border-radius:999px;background:rgba(255,255,255,.13);color:#f8fafc;font-weight:600}
.br-coach-badge strong{color:#fde68a}
.br-bid-coach-preview{font-size:12px;color:#14532d;background:#f0fdf4;border:1px solid #bbf7d0;border-radius:7px;padding:5px 8px;margin-top:8px;text-align:left;min-height:28px}

/* MiniBridge Contract Picker */
.br-mb-box{width:min(490px,100%);background:rgba(255,253,248,.98);color:#1f2937;border-radius:14px;padding:14px;box-shadow:0 10px 28px rgba(0,0,0,.36);border:2px solid #d4a017;text-align:center}
.br-mb-box h3{margin:0 0 6px;font-family:Georgia,serif;font-size:19px;color:#14532d}
.br-mb-hcp-row{display:flex;flex-wrap:wrap;justify-content:center;gap:6px;margin-bottom:10px}
.br-mb-hcp-pill{padding:3px 9px;border-radius:999px;background:#f3f4f6;border:1px solid #d1d5db;font-size:12px;font-weight:700;color:#1f2937}
.br-mb-hcp-pill.br-mb-strong{background:#dcfce7;border-color:#16a34a;color:#14532d}
.br-mb-strains{display:grid;grid-template-columns:repeat(5,1fr);gap:5px;margin:8px 0}
.br-mb-strain-btn{appearance:none;border:1.5px solid #d1d5db;background:#fff;border-radius:8px;padding:7px 4px;font-size:12.5px;font-weight:700;cursor:pointer;display:flex;flex-direction:column;align-items:center;gap:2px}
.br-mb-strain-btn:hover{border-color:#166534;background:#f0fdf4}
.br-mb-strain-btn.br-mb-sel{border-color:#166534;background:#dcfce7;box-shadow:0 0 0 2px rgba(22,101,52,.25)}
.br-mb-fit-tag{font-size:10px;padding:1px 5px;border-radius:999px;background:#166534;color:#fff;font-weight:800}
.br-mb-levels{display:grid;grid-template-columns:repeat(3,1fr);gap:6px;margin-top:10px}
.br-mb-lvl-btn{appearance:none;border:1.5px solid #d1d5db;background:#fff;color:#1f2937;border-radius:9px;padding:8px 6px;font-size:12.5px;font-weight:700;cursor:pointer}
.br-mb-lvl-btn:hover{border-color:#166534;background:#f0fdf4}
.br-mb-lvl-btn.br-mb-rec{background:#166534;border-color:#14532d;color:#fff}
.br-mb-lvl-btn.br-mb-rec:hover{background:#15803d}

/* Biritch Academy */
.br-ac-shell{max-width:1080px;margin:6px auto 20px}
.br-ac-progress-wrap{background:rgba(255,255,255,.12);border-radius:999px;height:10px;width:150px;overflow:hidden;border:1px solid rgba(255,255,255,.22)}
.br-ac-progress-fill{height:100%;background:#fbbf24;transition:width .25s ease}
.br-ac-body{background:#fffdf8;border:1px solid #d6d3c9;border-top:none;border-radius:0 0 16px 16px;padding:16px;box-shadow:0 10px 26px rgba(0,0,0,.12)}
.br-ac-chapters{display:grid;grid-template-columns:repeat(auto-fit,minmax(300px,1fr));gap:14px}
.br-ac-chap-card{background:#fff;border:1px solid #e5e7eb;border-radius:12px;padding:14px;box-shadow:0 2px 6px rgba(0,0,0,.04)}
.br-ac-chap-head{display:flex;justify-content:space-between;align-items:center;gap:8px;margin-bottom:6px}
.br-ac-chap-title{font-family:Georgia,serif;font-size:16.5px;font-weight:700;color:#111827;margin:0}
.br-ac-lesson-list{display:flex;flex-direction:column;gap:6px;margin-top:10px}
.br-ac-lesson-btn{appearance:none;width:100%;text-align:left;border:1px solid #e5e7eb;background:#f9fafb;border-radius:9px;padding:8px 10px;cursor:pointer;display:flex;align-items:center;justify-content:space-between;gap:8px;font-size:13.5px;font-weight:600;color:#1f2937;transition:background .12s,border-color .12s}
.br-ac-lesson-btn:hover{background:#f0fdf4;border-color:#16a34a}
.br-ac-done-badge{font-size:11px;font-weight:700;padding:2px 8px;border-radius:999px;background:#e5e7eb;color:#4b5563;white-space:nowrap}
.br-ac-done-badge.br-is-done{background:#dcfce7;color:#166534}
.br-ac-goal-box{background:#fff;border:1.5px solid #d4a017;border-radius:12px;padding:12px 14px;margin-bottom:12px;text-align:left}
.br-ac-terms{display:flex;flex-wrap:wrap;align-items:center;gap:6px;margin-top:8px}
.br-ac-term-pill{appearance:none;border:1px solid #bbf7d0;background:#f0fdf4;color:#166534;border-radius:999px;padding:2px 10px;font-size:12px;font-weight:700;cursor:pointer}
.br-ac-term-pill:hover{background:#dcfce7}
.br-ac-term-pop{margin-top:8px;padding:8px 11px;background:#f8fafc;border:1px solid #cbd5e1;border-radius:9px;font-size:13px;color:#1e293b;line-height:1.45}
.br-ac-feedback{border-radius:10px;padding:9px 12px;margin:8px auto;font-size:13.5px;font-weight:600;line-height:1.45;text-align:left;width:min(540px,100%)}
.br-ac-feedback-good{background:#dcfce7;color:#14532d;border:1.5px solid #22c55e}
.br-ac-feedback-warn{background:#fef3c7;color:#78350f;border:1.5px solid #f59e0b}
.br-ac-complete{background:linear-gradient(135deg,#fefce8 0%,#ecfdf5 100%);color:#14532d;border:2px solid #d4a017;border-radius:12px;padding:12px 14px;margin:10px auto 4px;width:min(540px,100%);text-align:left;box-shadow:0 6px 18px rgba(0,0,0,.22)}
.br-ac-choice-box{width:min(520px,100%);background:rgba(255,253,248,.97);color:#1f2937;border-radius:14px;padding:14px;box-shadow:0 8px 24px rgba(0,0,0,.3);border:1px solid #d6d3c9;text-align:center}
.br-ac-choice-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(130px,1fr));gap:8px;margin-top:10px}
.br-ac-choice-btn{appearance:none;border:1.5px solid #d1d5db;background:#fff;border-radius:9px;padding:10px 8px;font-size:14px;font-weight:700;cursor:pointer;min-height:42px;transition:background .12s,border-color .12s,transform .08s}
.br-ac-choice-btn:hover{background:#fef3c7;border-color:#d97706;transform:translateY(-1px)}
.br-ac-choice-btn.br-hinted{outline:2.5px solid #f59e0b;outline-offset:1px;box-shadow:0 0 0 4px rgba(251,191,36,.38)}
.br-ac-choice-btn.br-tried{background:#fef3c7;border-color:#f59e0b}
.br-ac-search{width:100%;max-width:440px;padding:9px 12px;border:1.5px solid #d1d5db;border-radius:9px;font-size:14px;color:#111827}
.br-ac-glossary-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(280px,1fr));gap:10px;margin-top:12px;text-align:left}
.br-ac-glossary-item{background:#fff;border:1px solid #e5e7eb;border-radius:10px;padding:11px 13px;box-shadow:0 1px 4px rgba(0,0,0,.03)}
@media (max-width: 680px) {
  .br-mb-strains{grid-template-columns:repeat(3,1fr)}
  .br-mb-levels{grid-template-columns:1fr}
  .br-ac-body{padding:10px}
  .br-ac-chapters{grid-template-columns:1fr}
}
")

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
     (ps:var audio-ctx nil)
     (ps:var last-cue nil)
     (defun sound-on? ()
       (not (eql (safe-get local-storage "biritch-sound") "0")))
     (defun play-cue (kind)
       (when (sound-on?)
         (ps:try
          (let ((ctor (or (ps:@ window -audio-context) (ps:@ window webkit-audio-context))))
            (when ctor
              (unless audio-ctx (setf audio-ctx (ps:new (ctor))))
              (when (eql (ps:@ audio-ctx state) "suspended")
                (ps:chain audio-ctx (resume)))
              (let ((now (ps:@ audio-ctx current-time)))
                (cond
                  ((eql kind "card")
                   (let* ((sr (ps:@ audio-ctx sample-rate))
                          (len (ps:chain -math (floor (* sr 0.032))))
                          (buf (ps:chain audio-ctx (create-buffer 1 len sr)))
                          (data (ps:chain buf (get-channel-data 0))))
                     (dotimes (i len)
                       (setf (aref data i) (* (- (* (ps:chain -math (random)) 2) 1) (ps:chain -math (exp (/ (* -1 i) (/ len 3)))))))
                     (let ((src (ps:chain audio-ctx (create-buffer-source)))
                           (flt (ps:chain audio-ctx (create-biquad-filter)))
                           (g (ps:chain audio-ctx (create-gain))))
                       (setf (ps:@ src buffer) buf
                             (ps:@ flt type) "bandpass"
                             (ps:@ flt frequency value) 1100
                             (ps:@ g gain value) 0.14)
                       (ps:chain src (connect flt))
                       (ps:chain flt (connect g))
                       (ps:chain g (connect (ps:@ audio-ctx destination)))
                       (ps:chain src (start now)))))
                  ((eql kind "trick")
                   (let ((osc (ps:chain audio-ctx (create-oscillator)))
                         (g (ps:chain audio-ctx (create-gain))))
                     (setf (ps:@ osc type) "sine")
                     (ps:chain osc frequency (set-value-at-time 420 now))
                     (ps:chain osc frequency (exponential-ramp-to-value-at-time 560 (+ now 0.11)))
                     (ps:chain g gain (set-value-at-time 0.06 now))
                     (ps:chain g gain (exponential-ramp-to-value-at-time 0.001 (+ now 0.14)))
                     (ps:chain osc (connect g))
                     (ps:chain g (connect (ps:@ audio-ctx destination)))
                     (ps:chain osc (start now))
                     (ps:chain osc (stop (+ now 0.15)))))
                  (t
                   (let ((osc (ps:chain audio-ctx (create-oscillator)))
                         (g (ps:chain audio-ctx (create-gain))))
                     (setf (ps:@ osc type) "triangle")
                     (ps:chain osc frequency (set-value-at-time 520 now))
                     (ps:chain g gain (set-value-at-time 0.045 now))
                     (ps:chain g gain (exponential-ramp-to-value-at-time 0.001 (+ now 0.04)))
                     (ps:chain osc (connect g))
                     (ps:chain g (connect (ps:@ audio-ctx destination)))
                     (ps:chain osc (start now))
                     (ps:chain osc (stop (+ now 0.045)))))))))
          (:catch (x) nil))))
     (defun parse-ac-done (raw)
       (if (and raw (> (ps:@ raw length) 0))
           (ps:try
            (let ((arr (ps:chain -j-s-o-n (parse raw))))
              (if (ps:chain -array (is-array arr)) arr (ps:array)))
            (:catch (x) (ps:array)))
           (ps:array)))
     (defun write-ac-done (arr)
       (safe-set local-storage "biritch-academy-v2" (ps:chain -j-s-o-n (stringify arr))))
     ;; The finished lessons' ids live under the v2 key.  A browser that has only the
     ;; v1 key (kept before lesson 4.3 was added) has its list carried over once, each
     ;; id renamed by ac-conf.renames; the v1 key itself is left as it was.
     (defun read-ac-done ()
       (let ((raw (safe-get local-storage "biritch-academy-v2")))
         (if (and raw (> (ps:@ raw length) 0))
             (parse-ac-done raw)
             (let* ((renames (or (ps:@ ac-conf renames) (ps:create)))
                    (arr (ps:chain (parse-ac-done (safe-get local-storage "biritch-academy-v1"))
                                   (map (lambda (id)
                                          (if (ps:chain renames (has-own-property id)) (aref renames id) id))))))
               (when (> (ps:@ arr length) 0) (write-ac-done arr))
               arr))))
     (defun sync-academy-progress ()
       (let* ((arr (read-ac-done))
              (ac-el (ps:chain document (query-selector "[data-br-academy-completed]")))
              (srv (and ac-el (ps:chain ac-el (get-attribute "data-br-academy-completed"))))
              (changed nil))
         (when (and srv (> (ps:@ srv length) 0))
           (ps:chain (ps:chain srv (split ","))
                     (for-each (lambda (id)
                                 (when (and id (> (ps:@ id length) 0) (< (ps:chain arr (index-of id)) 0))
                                   (ps:chain arr (push id))
                                   (setf changed t))))))
         (when changed (write-ac-done arr))
         (let ((sync-inp (ps:chain document (get-element-by-id (ps:@ ids acsync)))))
           (when sync-inp
             (setf (ps:@ sync-inp value) (ps:chain arr (join ",")))))
         (let* ((done-count (ps:@ arr length))
                (total (or (ps:@ ac-conf total) 1))
                (pct (ps:chain -math (round (* 100 (/ done-count total)))))
                (lbl (+ done-count " / " total " Completed"))
                (hlbl (+ done-count " / " total " lessons")))
           (ps:chain document (query-selector-all ".br-ac-progress-count")
                     (for-each (lambda (el) (unless (eql (ps:@ el text-content) lbl) (setf (ps:@ el text-content) lbl)))))
           (ps:chain document (query-selector-all ".br-hero-ac-progress")
                     (for-each (lambda (el) (unless (eql (ps:@ el text-content) hlbl) (setf (ps:@ el text-content) hlbl)))))
           (ps:chain document (query-selector-all ".br-ac-progress-fill")
                     (for-each (lambda (el) (setf (ps:@ el style width) (+ pct "%")))))
           (ps:chain document (query-selector-all ".br-ac-done-badge[data-lesson-id]")
                     (for-each (lambda (el)
                                 (let* ((lid (ps:chain el (get-attribute "data-lesson-id")))
                                        (has (>= (ps:chain arr (index-of lid)) 0)))
                                   (if has
                                       (progn (ps:chain el class-list (add "br-is-done"))
                                              (unless (eql (ps:@ el text-content) "Done ✓") (setf (ps:@ el text-content) "Done ✓")))
                                       (ps:chain el class-list (remove "br-is-done")))))))
           (ps:chain document (query-selector-all ".br-ac-chap-count[data-chap-lessons]")
                     (for-each (lambda (el)
                                 (let* ((list-str (ps:chain el (get-attribute "data-chap-lessons")))
                                        (parts (if list-str (ps:chain list-str (split ",")) (ps:array)))
                                        (hits 0))
                                   (ps:chain parts (for-each (lambda (lid) (when (>= (ps:chain arr (index-of lid)) 0) (incf hits)))))
                                   (let ((txt (+ hits " / " (ps:@ parts length))))
                                     (unless (eql (ps:@ el text-content) txt) (setf (ps:@ el text-content) txt))))))))))
     (defun apply-glossary-filter (q)
       (let* ((needle (ps:chain (or q "") (to-lower-case) (trim)))
              (shown 0)
              (items (ps:chain document (query-selector-all ".br-ac-glossary-item"))))
         (ps:chain items (for-each (lambda (el)
                                     (let* ((hay (or (ps:chain el (get-attribute "data-search")) ""))
                                            (ok (or (eql (ps:@ needle length) 0) (>= (ps:chain hay (index-of needle)) 0))))
                                       (setf (ps:@ el style display) (if ok "" "none"))
                                       (when ok (incf shown))))))
         (let ((cnt (ps:chain document (get-element-by-id "br-glossary-count"))))
           (when cnt
             (let ((txt (+ "Showing " shown " of " (ps:@ items length) " terms")))
               (unless (eql (ps:@ cnt text-content) txt) (setf (ps:@ cnt text-content) txt)))))))
     (defun sync-ui ()
       (let* ((active (ps:chain document (query-selector "[data-br-table]")))
              (active-ac (ps:chain document (query-selector "[data-br-academy]")))
              (hero (ps:chain document (get-element-by-id "br-hero")))
              (root (ps:chain document (get-element-by-id "br-root")))
              (tt (and active (ps:chain active (get-attribute "data-br-table")))))
         (when hero
           (setf (ps:@ hero style display) (if (or active-ac (and active tt (> (ps:@ tt length) 0))) "none" "")))
         (sync-academy-progress)
         (let ((gs (ps:chain document (get-element-by-id "br-glossary-search"))))
           (when gs (apply-glossary-filter (ps:@ gs value))))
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
                 (lc (eql (safe-get local-storage "biritch-large-cards") "1"))
                 (btn4 (ps:chain document (get-element-by-id "br-4c-btn")))
                 (btnl (ps:chain document (get-element-by-id "br-large-btn")))
                 (btns (ps:chain document (get-element-by-id "br-sound-btn")))
                 (son (sound-on?))
                 (cue (and active (ps:chain active (get-attribute "data-br-cue")))))
             (if fc
                 (ps:chain root class-list (add "br-four-color"))
                 (ps:chain root class-list (remove "br-four-color")))
             (when btn4
               (if fc
                   (ps:chain btn4 class-list (add "br-active"))
                   (ps:chain btn4 class-list (remove "br-active")))
               (ps:chain btn4 (set-attribute "aria-pressed" (if fc "true" "false"))))
             (if lc
                 (ps:chain root class-list (add "br-large-cards"))
                 (ps:chain root class-list (remove "br-large-cards")))
             (when btnl
               (if lc
                   (ps:chain btnl class-list (add "br-active"))
                   (ps:chain btnl class-list (remove "br-active")))
               (ps:chain btnl (set-attribute "aria-pressed" (if lc "true" "false"))))
             (when btns
               (if son
                   (ps:chain btns class-list (add "br-active"))
                   (ps:chain btns class-list (remove "br-active")))
               (ps:chain btns (set-attribute "aria-pressed" (if son "true" "false")))
               (let ((lbl (if son "Sound: On" "Sound: Off")))
                 (unless (eql (ps:@ btns text-content) lbl)
                   (setf (ps:@ btns text-content) lbl))))
             (when (and cue (> (ps:@ cue length) 0))
               (when (and (not (eql last-cue nil)) (not (eql cue last-cue)))
                 (play-cue (aref (ps:chain cue (split ":")) 0)))
               (setf last-cue cue))))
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
         (let ((sync-inp (ps:chain document (get-element-by-id (ps:@ ids acsync)))))
           (when sync-inp
             (let ((arr (read-ac-done)))
               (set-input (ps:@ ids acsync) (ps:chain arr (join ",")) nil))))
         k))
     (setf (ps:@ window br-filter-glossary)
           (lambda (val) (apply-glossary-filter val)))
     (setf (ps:@ window br-preview-bid-coach)
           (lambda (btn)
             (let* ((box (and btn (ps:chain btn (closest ".br-bid-area"))))
                    (out (and box (ps:chain box (query-selector ".br-bid-coach-preview"))))
                    (txt (and btn (ps:chain btn (get-attribute "data-coach-meaning")))))
               (when (and out txt) (setf (ps:@ out text-content) txt)))))
     (setf (ps:@ window br-show-bid-meaning)
           (lambda (btn)
             (let* ((box (and btn (ps:chain btn (closest ".br-auction-wrap"))))
                    (out (and box (ps:chain box (query-selector ".br-bid-meaning"))))
                    (txt (and btn (ps:chain btn (get-attribute "data-meaning")))))
               (when box
                 (ps:chain box (query-selector-all ".br-bid-cell.br-bid-sel")
                           (for-each (lambda (x) (ps:chain x class-list (remove "br-bid-sel"))))))
               (when btn (ps:chain btn class-list (add "br-bid-sel")))
               (when (and out txt) (setf (ps:@ out text-content) txt)))))
     (setf (ps:@ window br-copy-el)
           (lambda (id)
             (let ((e (ps:chain document (get-element-by-id id))))
               (when e
                 (ps:chain e (select))
                 (ps:try
                  (if (ps:@ navigator clipboard)
                      (ps:chain navigator clipboard (write-text (ps:@ e value)))
                      (ps:chain document (exec-command "copy")))
                  (:catch (x) nil))))))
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
                       (ps:chain btn class-list (remove "br-active")))
                   (ps:chain btn (set-attribute "aria-pressed" (if now-on "true" "false"))))))))
     (setf (ps:@ window br-toggle-sound)
           (lambda ()
             (let ((now-on (not (sound-on?))))
               (safe-set local-storage "biritch-sound" (if now-on "1" "0"))
               (sync-ui)
               (when now-on (play-cue "bid")))))
     (setf (ps:@ window br-toggle-large-cards)
           (lambda ()
             (let* ((root (ps:chain document (get-element-by-id "br-root")))
                    (now-on (and root (ps:chain root class-list (toggle "br-large-cards")))))
               (safe-set local-storage "biritch-large-cards" (if now-on "1" "0"))
               (let ((btn (ps:chain document (get-element-by-id "br-large-btn"))))
                 (when btn
                   (if now-on
                       (ps:chain btn class-list (add "br-active"))
                       (ps:chain btn class-list (remove "br-active")))
                   (ps:chain btn (set-attribute "aria-pressed" (if now-on "true" "false"))))))))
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
       (ps:chain document
                 (add-event-listener
                  "keydown"
                  (lambda (e)
                    ;; Shortcuts are ignored with a modifier held or while typing in a field.
                    (let* ((ae (ps:@ document active-element))
                           (tag (and ae (ps:@ ae tag-name))))
                      (unless (or (ps:@ e ctrl-key) (ps:@ e meta-key) (ps:@ e alt-key)
                                  (eql tag "INPUT") (eql tag "TEXTAREA") (eql tag "SELECT")
                                  (and ae (ps:@ ae is-content-editable)))
                      (let ((k (ps:@ e key)))
                        (cond
                          ((or (eql k "ArrowRight") (eql k "ArrowLeft"))
                           (let* ((cards (ps:chain -array (from (ps:chain document (query-selector-all ".br-card-btn.br-legal:not(:disabled)")))))
                                  (bids (ps:chain -array (from (ps:chain document (query-selector-all ".br-bid-area .br-bid-btn:not(:disabled)")))))
                                  (list (if (> (ps:@ cards length) 0) cards bids)))
                             (when (> (ps:@ list length) 0)
                               (ps:chain e (prevent-default))
                               (let* ((cur (ps:chain list (index-of ae)))
                                      (step (if (eql k "ArrowRight") 1 -1))
                                      (next (if (< cur 0)
                                                (if (eql k "ArrowRight") 0 (- (ps:@ list length) 1))
                                                (rem (+ cur step (ps:@ list length)) (ps:@ list length)))))
                                 (ps:chain (aref list next) (focus))))))
                          ((or (eql k "h") (eql k "H"))
                           (let ((btn (ps:chain document (get-element-by-id "br-hint-btn"))))
                             (when (and btn (not (ps:@ btn disabled))) (ps:chain btn (click)))))
                          ((or (eql k "u") (eql k "U"))
                           (let ((btn (ps:chain document (get-element-by-id "br-undo-btn"))))
                             (when (and btn (not (ps:@ btn disabled))) (ps:chain btn (click)))))
                          ((or (eql k "l") (eql k "L"))
                           (let ((btn (ps:chain document (get-element-by-id "br-last-trick-btn"))))
                             (when (and btn (not (ps:@ btn disabled))) (ps:chain btn (click))))))))))))
       (sync-ui)
       ;; Single lightweight heartbeat interval
       (when (eql (typeof gdl-ajax) "function")
         (set-interval (lambda () (ensure-keys) (poll)) 8000))))))

(defun br-page-js (poll-call arrive-call link-call key-id act-id name-id table-id &optional acsync-id)
  (format nil "(function(){
function ev(){return {target:document.body,preventDefault:function(){},stopPropagation:function(){}};}
function poll(){var event=ev();~a}
function arrive(){var event=ev();~a}
function arriveLink(){var event=ev();~a}
var ids={key:'~a',act:'~a',name:'~a',table:'~a',acsync:'~a'};
var acConf=~a;
~a
})();" poll-call arrive-call link-call key-id act-id name-id table-id (or acsync-id "")
          (br-academy-progress-js) *br-page-body-js*))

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
  "Group auction CALLS into rows ordered W N E S, carrying (index . bid) pairs."
  (let* ((order '(:west :north :east :south))
         (lead-blanks (position dealer order))
         (indexed (loop for entry in calls for idx from 0 collect (cons idx (cdr entry))))
         (cells (append (make-list lead-blanks :initial-element nil) indexed))
         (rows nil))
    (loop while cells do
          (let ((row (loop repeat 4 collect (pop cells))))
            (push row rows)))
    (nreverse rows)))

(defun br-render-auction-table (dealer calls &optional conv show-coach?)
  (let ((rows (br-auction-rows dealer calls)))
    (with-lhtml-string ()
      (:div :class "br-auction-wrap"
        (:table :class "br-auction-tbl"
          (:thead (:tr (:th "W") (:th "N") (:th "E") (:th "S")))
          (:tbody
           (if (null rows)
               (htm (:tr (:td :colspan "4" :style "color:#6b7280;font-weight:400"
                              (fmt "Dealer: ~a — awaiting opening call" (br-esc (br-seat-label dealer))))))
               (dolist (row rows)
                 (htm (:tr
                       (dolist (cell row)
                         (if cell
                             (let* ((idx (car cell))
                                    (bid (cdr cell))
                                    (meaning (br-explain-bid calls idx conv))
                                    (esc-m (br-esc meaning)))
                               (htm (:td (:button :type "button" :class "br-bid-cell"
                                                  :title esc-m :data-meaning esc-m
                                                  :onclick "window.brShowBidMeaning(this)"
                                                  (str (br-bid-html bid))))))
                             (htm (:td (str "&nbsp;")))))))))))
        (when calls
          (let ((latest-idx (1- (length calls))))
            (htm (:div :class "br-bid-meaning"
                       (if show-coach?
                           (let ((last-entry (nth latest-idx calls)))
                             (fmt "Latest (~a ~a): ~a"
                                  (br-esc (br-seat-label (car last-entry)))
                                  (br-esc (br-bid-label (cdr last-entry)))
                                  (br-esc (br-explain-bid calls latest-idx conv))))
                           "Tap any bid above to see its meaning.")))))))))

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

(defun br-render-quick-guide-body ()
  "Compact 4-card beginner's Contract Bridge quick reference."
  (with-lhtml-string ()
    (:div :class "br-guide-grid"
      (:div :class "br-guide-card"
        (:h3 "1. Counting Hand Strength (HCP)")
        (:p (:strong "Ace = 4") ", " (:strong "King = 3") ", " (:strong "Queen = 2") ", " (:strong "Jack = 1") ".")
        (:p "There are 40 HCP in the deck (10 is average). Add +1 length point for each card past 4 in a 5+ card suit.")
        (:p "Once you find a trump fit, the hand that will be Dummy adds short-suit points: " (:strong "void 5") ", " (:strong "singleton 3") ", " (:strong "doubleton 1") " with 4+ trumps (3, 2, 1 with three). None in No-Trump."))
      (:div :class "br-guide-card"
        (:h3 "2. Bidding Basics (SAYC)")
        (:p "Open with " (:strong "13+ points") ": " (:strong "1NT") " = 15–17 balanced; " (:strong "1♠ / 1♥") " = 5+ cards; " (:strong "1♦ / 1♣") " = better minor.")
        (:p "Suit order is " (:strong "♣ < ♦ < ♥ < ♠ < NT") ". Aim for ~25 combined points for Game (3NT, 4♥, 4♠). Three passes after a bid end the auction."))
      (:div :class "br-guide-card"
        (:h3 "3. Dummy & Trick Play")
        (:p "The first player on the winning side to bid the trump suit is " (:strong "Declarer") "; their partner is " (:strong "Dummy") ", shown face-up after the opening lead.")
        (:p "You must " (:strong "follow suit") " if able. If void, you may " (:strong "trump (ruff)") " or discard. In solo play, you play both N-S hands whenever your side declares!"))
      (:div :class "br-guide-card"
        (:h3 "4. Duplicate Scoring Basics")
        (:p "Make " (:strong "6 + bid level") " tricks to score. Minor = 20/trick, Major = 30/trick, NT = 40 first + 30 each.")
        (:p "Base trick score ≥ 100 wins a " (:strong "Game bonus") " (+300 NV / +500 Vul); under 100 wins " (:strong "+50 part-score") ". Falling short awards undertrick points to defenders.")))))

(defun br-render-four-hands-review (initial-hands dealer contract &optional dd-analysis)
  "Compact 4-hand starting deal review (N, E, S, W) with HCP and Double-Dummy optimal tricks."
  (when initial-hands
    (let ((dec (and contract (getf contract :declarer)))
          (dum (and contract (getf contract :dummy))))
      (with-lhtml-string ()
        (:div :id "br-four-hands-review" :class "br-review-wrap"
          (when dd-analysis
            (htm
             (:div :id "br-dd-analysis" :style "background:#f0fdf4;border:1px solid #86efac;border-radius:8px;padding:6px 8px;margin-bottom:8px;font-size:12px;color:#14532d;text-align:center"
               (:div :style "font-weight:700"
                     (fmt "Optimal Play (~a): ~d trick~:p in ~a (~a)"
                          (br-esc (br-seat-label (getf dd-analysis :declarer)))
                          (getf dd-analysis :tricks)
                          (br-suit-symbol (getf dd-analysis :strain))
                          (if (getf dd-analysis :exact?) "Exact" "Est.")))
               (:div :style "margin-top:2px;display:flex;flex-wrap:wrap;justify-content:center;gap:8px"
                     (dolist (kv (getf dd-analysis :by-strain))
                       (htm (:span :class (br-suit-css-class (car kv)) :style "font-weight:700"
                                   (fmt "~a ~d" (br-suit-symbol (car kv)) (cdr kv)))))))))
          (:div :class "br-review-title" "All 4 Starting Hands")
          (:div :class "br-review-grid"
            (dolist (seat '(:north :east :south :west))
              (let ((hand (cdr (assoc seat initial-hands))))
                (htm
                 (:div :class "br-review-hand"
                   (:div :class "br-review-head"
                     (:span (str (br-esc (br-seat-label seat)))
                            (when (eq seat dealer) (htm " · D"))
                            (when (eq seat dec) (htm " · Declarer"))
                            (when (eq seat dum) (htm " · Dummy")))
                     (:span :style "color:#6b7280" (fmt "~d HCP" (br-hand-hcp hand))))
                   (dolist (s *br-display-suits*)
                     (let ((cards (br-suit-cards hand s)))
                       (htm
                        (:div :class (format nil "br-review-suit ~a" (br-suit-css-class s))
                              (str (br-suit-symbol s)) " "
                              (str (if cards
                                       (format nil "~{~a~^ ~}"
                                               (mapcar (lambda (c) (br-rank-label (br-card-rank c))) cards))
                                       "—"))))))))))))))))

(defun br-render-rubber-pad (rubber-state)
  "Compact We (N-S) / They (E-W) Rubber Bridge score pad."
  (let ((ns-g (or (getf rubber-state :ns-games) 0))
        (ew-g (or (getf rubber-state :ew-games) 0))
        (ns-b (or (getf rubber-state :ns-below) 0))
        (ew-b (or (getf rubber-state :ew-below) 0))
        (ns-a (or (getf rubber-state :ns-above) 0))
        (ew-a (or (getf rubber-state :ew-above) 0))
        (rc (or (getf rubber-state :rubbers-completed) 0)))
    (with-lhtml-string ()
      (:div :id "br-rubber-pad" :class "br-rubber-pad"
        (:div :style "font-size:11px;font-weight:700;text-transform:uppercase;color:#6b7280;text-align:center;margin-bottom:4px"
              (fmt "Rubber Pad · ~d completed" rc))
        (:div :class "br-rubber-grid"
          (:div :class "br-rubber-col"
            (:div :class "br-rubber-head" (fmt "N-S · Games ~d/2" ns-g))
            (:div :class "br-rubber-above" (fmt "Above: ~d" ns-a))
            (:div :class "br-rubber-line" (fmt "Below: ~d" ns-b)))
          (:div :class "br-rubber-col"
            (:div :class "br-rubber-head" (fmt "E-W · Games ~d/2" ew-g))
            (:div :class "br-rubber-above" (fmt "Above: ~d" ew-a))
            (:div :class "br-rubber-line" (fmt "Below: ~d" ew-b))))))))

(defun br-render-imp-board (imp-results &optional board-no)
  "Compact 4-Board Duplicate IMP Comparison Scoreboard (Your N-S vs Table 2 Computer N-S)."
  (let ((tot (loop for r in imp-results sum (or (getf r :imps) 0))))
    (with-lhtml-string ()
      (:div :id "br-imp-board" :class "br-rubber-pad" :style "text-align:left"
        (:div :style "display:flex;justify-content:space-between;align-items:center;margin-bottom:4px;font-size:12px;font-weight:700;color:#14532d"
              (:span (fmt "4-Board IMP Match (~d/4~:[~; · Complete!~])"
                          (length imp-results) (>= (length imp-results) 4)))
              (:span :style (format nil "color:~a" (cond ((plusp tot) "#15803d") ((minusp tot) "#b91c1c") (t "#374151")))
                     (fmt "Total: ~@d IMP~:p" tot)))
        (if (null imp-results)
            (htm (:div :style "font-size:12px;color:#6b7280"
                       (fmt "Playing Board ~d of 4 — Table 2 computer comparison appears after each board." (or board-no 1))))
            (htm
             (:table :class "br-auction-tbl" :style "margin-bottom:0;font-size:12px"
               (:thead (:tr (:th "Bd") (:th "Your N-S") (:th "Table 2") (:th "IMPs")))
               (:tbody
                (dolist (r imp-results)
                  (let ((im (or (getf r :imps) 0)))
                    (htm
                     (:tr
                      (:td (fmt "~d" (getf r :board)))
                      (:td (fmt "~@d" (or (getf r :my-ns) 0)))
                      (:td (fmt "~@d (~a)" (or (getf r :t2-ns) 0) (br-esc (or (getf r :t2-contract) ""))))
                      (:td :style (format nil "color:~a" (cond ((plusp im) "#15803d") ((minusp im) "#b91c1c") (t "#374151")))
                           (fmt "~@d" im))))))))))))))
