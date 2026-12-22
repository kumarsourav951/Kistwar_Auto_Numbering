;;; ============================================================================
;;; KISTWAR AUTO-NUMBERING, DUPLICATE CHECKER & FALSE LINE (AutoLISP) - V12
;;; Commands:
;;;   KNO / KHESRANUMBERING       - Auto Khesra numbering as MTEXT (Middle-Center)
;;;   FL / FALSELINE              - Perpendicular Elongated S-Shape False Line
;;;   DUPLICATEKHESRASCAN         - Full verification, Auto-Layer Organizer,
;;;                                 TEXT->MTEXT conversion, Missing Khesra list,
;;;                                 Strict Only-Numbers guard (Mark & Zoom)
;;;
;;; On-Load Auto-Run:
;;;   APPLOAD hote hi Auto-Layer Organizer aur TEXT->MTEXT conversion apne aap
;;;   run hoga (height, scaling aur rotation preserve rakhte hue).
;;;
;;; V12 Update:
;;;   - Red color (ACI 1) wale sabhi TEXT/MTEXT (purane Khesra) har haal mein
;;;     scan, numbering, missing check aur auto-organizer se ignore honge.
;;;   - Duplicate text ka color Red (1) se badal kar Blue (5) kar diya gaya hai
;;;     taaki Red purane Khesra ke saath conflict na ho.
;;; ============================================================================

(vl-load-com)

;;; ============================================================================
;;; USER SETTINGS / CONFIGURATION (Aap yahan se apne man-mutabik badal sakte hain)
;;; ============================================================================

;; 1. SCALING / SIZE SETTINGS (Crosshair height ke hisaab se percentage)
(setq *KNO-SCALE-FACTOR* 0.85)  ; Khesra Number ka size: 0.85 = Crosshair ka 85% (e.g. 0.70 = 70%, 1.0 = 100%)
(setq *FL-SCALE-FACTOR*  0.85)  ; False Line ki lambai: 0.85 = Crosshair ka 85% (e.g. 0.65 = 65%, 1.0 = 100%)

;; 2. FALSE LINE (S-CURVE) SHAPE & WIDTH / LINEWEIGHT
(setq *FL-BULGE*         0.65)  ; S-Curve ka ghumav (curve): 0.65 (zyada curve ke liye 0.80, halka curve ke liye 0.45)
(setq *FL-WIDTH-RATIO*   0.04)  ; False Line ki motai (global width): length ka 4% (0.04). Mota karne ke liye 0.06 ya 0.08 karein.

;; 3. LAYER NAMES (Aapke AutoCAD Mobile screenshot ke hisaab se exact naam)
(setq *LYR-KHESRA*       "SS Khesra New") ; Khesra numbers ka layer
(setq *LYR-CUTTING*      "Plot CUTTING")  ; Plot cutting line ka layer
(setq *LYR-FALSELINE*    "SS False Line") ; False line ka layer

;; Protected layers - inke objects ko Auto-Layer Organizer touch nahi karega
(setq *PROTECTED-LAYERS* '("CS KHESRA" "CS MAP" "DIHVASGIT" "SS MAP"))

;; 4. COLOR SETTINGS (AutoCAD ACI Color Codes)
;; Color Guide: 1=Red, 2=Yellow, 3=Green, 4=Cyan, 5=Blue, 6=Magenta, 7=White/Black, 30=Orange, 256=ByLayer
(setq *COL-KHESRA-LYR*   2)     ; SS Khesra New layer ka default color (2 = Yellow)
(setq *COL-CUTTING-LYR*  2)     ; Plot CUTTING layer ka default color (2 = Yellow)
(setq *COL-FL-LYR*       3)     ; SS False Line layer ka default color (3 = Green)

(setq *COL-OLD-KHESRA*   1)     ; Purane Khesra ka color (1 = Red) - har haal mein ignore hoga
(setq *COL-DUP-TEXT*     5)     ; Duplicate Khesra text ka color (5 = Blue, taaki Red purane Khesra se alag rahe)
(setq *COL-DUP-BG*       2)     ; Duplicate Khesra ke peeche background color (2 = Yellow)
(setq *DUP-BG-OFFSET*    1.15)  ; Duplicate background box ka border size (1.15 = normal, 1.30 = thoda bada)

(setq *COL-INVALID-MARK* 6)     ; Non-numeric / galat object ka highlight color (6 = Magenta)
(setq *COL-INVALID-BG*   2)     ; Non-numeric text ke peeche background color (2 = Yellow)

;; 5. EXTRA PRACTICAL SUGGESTIONS (Optional Tweaks)
(setq *KNO-MTEXT-JUST*   5)     ; Alignment: 5 = Middle-Center (Recommended taaki number plot ke beech mein rahe)
(setq *FL-OSNAP-MODE*    512)   ; False Line snap: 512 = Nearest (Boundary line par kahin bhi chipakne ke liye)
(setq *FL-PICK-MULT*     1.5)   ; Snap search radius multiplier (boundary dhundhne ki doori)
(setq *KNO-REACTOR-ON*   T)     ; T = Auto-Reactor ON (Edit/Copy/Delete par auto check), nil = OFF

;;; ============================================================================
;;; INTERNAL GLOBAL STATE (Ise badalne ki zaroorat nahi hai)
;;; ============================================================================
(if (not (boundp '*kno-reactor-active*))
  (setq *kno-reactor-active* nil)
)
(if (not (boundp '*kno-cmd-reactor*))
  (setq *kno-cmd-reactor* nil)
)
(if (not (boundp '*kno-need-scan*))
  (setq *kno-need-scan* nil)
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Ensure a named layer exists with given ACI color
;;; ----------------------------------------------------------------------------
(defun kno:ensure-named-layer (lyr-name color-idx / )
  (if (not (tblsearch "LAYER" lyr-name))
    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 lyr-name)
        '(70 . 0)
        (cons 62 color-idx)
        '(6 . "CONTINUOUS")
      )
    )
  )
  lyr-name
)

(defun kno:ensure-layer ( / )
  (kno:ensure-named-layer *LYR-KHESRA* *COL-KHESRA-LYR*)
)

(defun kno:ensure-cutting-layer ( / )
  (kno:ensure-named-layer *LYR-CUTTING* *COL-CUTTING-LYR*)
)

(defun kno:ensure-fl-layer ( / )
  (kno:ensure-named-layer *LYR-FALSELINE* *COL-FL-LYR*)
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Effective ACI color of an entity (checks explicit color or ByLayer)
;;; ----------------------------------------------------------------------------
(defun kno:get-effective-color (ent / edata col lyr ldata)
  (setq edata (entget ent)
        col (cdr (assoc 62 edata))
  )
  (if (or (not col) (= col 256)) ; BYLAYER
    (progn
      (setq lyr (cdr (assoc 8 edata))
            ldata (tblsearch "LAYER" lyr)
      )
      (if ldata
        (abs (cdr (assoc 62 ldata)))
        7
      )
    )
    (abs col)
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Check if entity is Red (ACI 1) - ignore unconditionally
;;; ----------------------------------------------------------------------------
(defun kno:is-red-old-khesra-p (ent / )
  (= (kno:get-effective-color ent) *COL-OLD-KHESRA*)
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Check if entity is a 3-vertex bulge S-curve False Line
;;; ----------------------------------------------------------------------------
(defun kno:is-fl-scurve-p (ent / edata etype cnt)
  (setq edata (entget ent)
        etype (cdr (assoc 0 edata))
  )
  (if (= etype "LWPOLYLINE")
    (progn
      (setq cnt (cdr (assoc 90 edata)))
      (and (= cnt 3)
           (vl-some '(lambda (x) (and (= (car x) 42) (> (abs (cdr x)) 0.1))) edata)
      )
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Crosshair height calculator (scale-factor se multiply hota hai)
;;; ----------------------------------------------------------------------------
(defun kno:get-crosshair-height (scale-factor / vs cs scr sx sy aspect ch-ht ht)
  (setq vs (getvar "VIEWSIZE")
        cs (getvar "CURSORSIZE")
        scr (getvar "SCREENSIZE")
  )
  (if (or (not vs) (<= vs 0.0))
    (setq vs 100.0)
  )
  (if (or (not cs) (<= cs 0))
    (setq cs 5)
  )
  (setq sx (if (and scr (> (car scr) 0.0)) (float (car scr)) 1920.0)
        sy (if (and scr (> (cadr scr) 0.0)) (float (cadr scr)) 1080.0)
        aspect (/ (max sx sy) sy)
  )
  (if (>= cs 55)
    (setq ch-ht vs)
    (setq ch-ht (* vs (/ (float cs) 100.0) aspect 0.72))
  )
  (setq ht (* ch-ht scale-factor))
  (if (<= ht 0.0)
    (setq ht (* vs 0.055))
  )
  ht
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Strip MTEXT formatting codes to get clean numeric/text string
;;; ----------------------------------------------------------------------------
(defun kno:clean-string (str / res i ch skip-brace skip-semi)
  (if (not str)
    ""
    (progn
      (setq res ""
            i 1
            skip-brace nil
            skip-semi nil
      )
      (while (<= i (strlen str))
        (setq ch (substr str i 1))
        (cond
          ((= ch "{")
           (setq skip-brace T)
          )
          ((= ch "}")
           (setq skip-brace nil)
          )
          ((= ch "\")
           (if (< i (strlen str))
             (progn
               (setq i (1+ i))
               (setq ch (substr str i 1))
               (if (member ch '("f" "F" "H" "h" "C" "c" "T" "t" "Q" "q" "W" "w" "A" "a" "p" "P"))
                 (setq skip-semi T)
               )
             )
           )
          )
          (skip-semi
           (if (= ch ";")
             (setq skip-semi nil)
           )
          )
          (T
           (setq res (strcat res ch))
          )
        )
        (setq i (1+ i))
      )
      (vl-string-trim " 	
" res)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Check if string is strictly digits (positive integer)
;;; ----------------------------------------------------------------------------
(defun kno:is-digits-p (str / i len ch ok)
  (if (or (not str) (= str ""))
    nil
    (progn
      (setq len (strlen str)
            i 1
            ok T
      )
      (while (and ok (<= i len))
        (setq ch (ascii (substr str i 1)))
        (if (or (< ch 48) (> ch 57))
          (setq ok nil)
        )
        (setq i (1+ i))
      )
      ok
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Create normal MTEXT on *LYR-KHESRA*
;;; ----------------------------------------------------------------------------
(defun kno:make-normal-mtext (pt num-str ht / lyr)
  (setq lyr (kno:ensure-layer))
  (entmakex
    (list
      '(0 . "MTEXT")
      '(100 . "AcDbEntity")
      (cons 8 lyr)
      '(62 . 256) ; BYLAYER
      '(100 . "AcDbMText")
      (cons 10 pt)
      (cons 40 ht)
      '(41 . 0.0)
      (cons 71 *KNO-MTEXT-JUST*) ; Middle-Center (5)
      '(72 . 5) ; ByStyle
      (cons 1 num-str)
      '(50 . 0.0)
      '(90 . 0) ; Background mask OFF
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Convert a single TEXT entity to MTEXT on target-lyr
;;; (Exact height, rotation, aur position preserve rehti hai)
;;; ----------------------------------------------------------------------------
(defun kno:convert-text-to-mtext (ent target-lyr / edata pt ht rot txt clean new-ent)
  (if (and ent (entget ent))
    (progn
      (setq edata (entget ent))
      (if (= (cdr (assoc 0 edata)) "TEXT")
        (progn
          (setq ht (cdr (assoc 40 edata)) ; Exact height preserved
                rot (if (assoc 50 edata) (cdr (assoc 50 edata)) 0.0) ; Exact rotation preserved
                txt (cdr (assoc 1 edata))
                clean (kno:clean-string txt)
                pt (if (and (assoc 11 edata)
                            (or (/= (cadr (assoc 11 edata)) 0.0)
                                (/= (caddr (assoc 11 edata)) 0.0)))
                     (cdr (assoc 11 edata))
                     (cdr (assoc 10 edata))
                   )
          )
          (setq new-ent
            (entmakex
              (list
                '(0 . "MTEXT")
                '(100 . "AcDbEntity")
                (cons 8 (if target-lyr target-lyr (cdr (assoc 8 edata))))
                '(62 . 256) ; BYLAYER
                '(100 . "AcDbMText")
                (cons 10 pt)
                (cons 40 ht)
                '(41 . 0.0)
                (cons 71 *KNO-MTEXT-JUST*)
                '(72 . 5)
                (cons 1 clean)
                (cons 50 rot)
                '(90 . 0)
              )
            )
          )
          (if new-ent
            (progn
              (entdel ent)
              new-ent
            )
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Auto-Layer Organizer (Height & scaling strictly preserved)
;;; Returns: (list moved-khesra moved-cutting moved-fl conv-cnt)
;;; ----------------------------------------------------------------------------
(defun kno:auto-organize-layers ( / ss i ent edata etype cur-lyr cur-lyr-up
                                    clean eff-col mv-khesra mv-cutting mv-fl conv-cnt)
  (kno:ensure-layer)
  (kno:ensure-cutting-layer)
  (kno:ensure-fl-layer)

  (setq mv-khesra 0
        mv-cutting 0
        mv-fl 0
        conv-cnt 0
        ss (ssget "_X")
  )
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              edata (entget ent)
              etype (cdr (assoc 0 edata))
              cur-lyr (cdr (assoc 8 edata))
              cur-lyr-up (strcase cur-lyr)
        )
        ;; Protected layers ko skip karein
        (if (not (member cur-lyr-up *PROTECTED-LAYERS*))
          (cond
            ;; 1. TEXT -> Red (purana Khesra) ho to har haal mein ignore karein
            ((= etype "TEXT")
             (if (not (kno:is-red-old-khesra-p ent))
               (progn
                 (setq clean (kno:clean-string (cdr (assoc 1 edata))))
                 (if (or (kno:is-digits-p clean) (= cur-lyr-up (strcase *LYR-KHESRA*)))
                   (progn
                     (if (kno:convert-text-to-mtext ent *LYR-KHESRA*)
                       (progn
                         (setq conv-cnt (1+ conv-cnt))
                         (if (/= cur-lyr-up (strcase *LYR-KHESRA*))
                           (setq mv-khesra (1+ mv-khesra))
                         )
                       )
                     )
                   )
                 )
               )
             )
            )

            ;; 2. MTEXT -> Red (purana Khesra) ho to har haal mein ignore karein
            ((= etype "MTEXT")
             (if (not (kno:is-red-old-khesra-p ent))
               (progn
                 (setq clean (kno:clean-string (cdr (assoc 1 edata))))
                 (if (and (kno:is-digits-p clean)
                          (/= cur-lyr-up (strcase *LYR-KHESRA*)))
                   (progn
                     (setq edata (subst (cons 8 *LYR-KHESRA*) (assoc 8 edata) edata))
                     (entmod edata)
                     (entupd ent)
                     (setq mv-khesra (1+ mv-khesra))
                   )
                 )
               )
             )
            )

            ;; 3. LINE / LWPOLYLINE / POLYLINE -> Green S-curve -> SS False Line, Yellow -> Plot CUTTING
            ((member etype '("LINE" "LWPOLYLINE" "POLYLINE"))
             (setq eff-col (kno:get-effective-color ent))
             (cond
               ;; Green 3-point bulge S-curve -> SS False Line
               ((and (= eff-col *COL-FL-LYR*)
                     (kno:is-fl-scurve-p ent)
                     (/= cur-lyr-up (strcase *LYR-FALSELINE*)))
                (setq edata (subst (cons 8 *LYR-FALSELINE*) (assoc 8 edata) edata))
                (entmod edata)
                (entupd ent)
                (setq mv-fl (1+ mv-fl))
               )
               ;; Yellow Plot Cutting line -> Plot CUTTING
               ((and (= eff-col *COL-CUTTING-LYR*)
                     (/= cur-lyr-up (strcase *LYR-CUTTING*)))
                (setq edata (subst (cons 8 *LYR-CUTTING*) (assoc 8 edata) edata))
                (entmod edata)
                (entupd ent)
                (setq mv-cutting (1+ mv-cutting))
               )
             )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (list mv-khesra mv-cutting mv-fl conv-cnt)
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Mark MTEXT entity as Duplicate (height/scale untouched)
;;; ----------------------------------------------------------------------------
(defun kno:set-entity-duplicate (ent / edata clean)
  (if (and ent (entget ent))
    (progn
      (setq edata (entget ent))
      (if (= (cdr (assoc 0 edata)) "TEXT")
        (setq ent (kno:convert-text-to-mtext ent *LYR-KHESRA*)
              edata (if ent (entget ent) nil)
        )
      )
      (if (and ent edata (= (cdr (assoc 0 edata)) "MTEXT"))
        (progn
          (setq clean (kno:clean-string (cdr (assoc 1 edata))))
          (if (not (and (= (cdr (assoc 62 edata)) *COL-DUP-TEXT*)
                        (= (cdr (assoc 90 edata)) 1)
                        (= (cdr (assoc 63 edata)) *COL-DUP-BG*)
                        (= (cdr (assoc 1 edata)) clean)))
            (progn
              (setq edata (subst (cons 1 clean) (assoc 1 edata) edata))
              (if (assoc 62 edata)
                (setq edata (subst (cons 62 *COL-DUP-TEXT*) (assoc 62 edata) edata))
                (setq edata (append edata (list (cons 62 *COL-DUP-TEXT*))))
              )
              (setq edata
                (vl-remove-if
                  '(lambda (x) (member (car x) '(90 63 45 441)))
                  edata
                )
              )
              (setq edata
                (append edata
                  (list
                    '(90 . 1)
                    (cons 63 *COL-DUP-BG*)
                    (cons 45 *DUP-BG-OFFSET*)
                  )
                )
              )
              (entmod edata)
              (entupd ent)
            )
          )
        )
      )
      ent
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Restore MTEXT entity to Normal (height/scale untouched)
;;; ----------------------------------------------------------------------------
(defun kno:set-entity-normal (ent / edata clean)
  (if (and ent (entget ent))
    (progn
      (setq edata (entget ent))
      (if (= (cdr (assoc 0 edata)) "TEXT")
        (setq ent (kno:convert-text-to-mtext ent *LYR-KHESRA*)
              edata (if ent (entget ent) nil)
        )
      )
      (if (and ent edata (= (cdr (assoc 0 edata)) "MTEXT"))
        (progn
          (setq clean (kno:clean-string (cdr (assoc 1 edata))))
          (if (not (and (= (cdr (assoc 1 edata)) clean)
                        (or (not (assoc 62 edata)) (= (cdr (assoc 62 edata)) 256))
                        (or (not (assoc 90 edata)) (= (cdr (assoc 90 edata)) 0))))
            (progn
              (setq edata (subst (cons 1 clean) (assoc 1 edata) edata))
              (if (assoc 62 edata)
                (setq edata (subst '(62 . 256) (assoc 62 edata) edata))
                (setq edata (append edata '((62 . 256))))
              )
              (setq edata
                (vl-remove-if
                  '(lambda (x) (member (car x) '(90 63 45 441)))
                  edata
                )
              )
              (setq edata (append edata '((90 . 0))))
              (entmod edata)
              (entupd ent)
            )
          )
        )
      )
      ent
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Mark Invalid / Non-Numeric entity on *LYR-KHESRA*
;;; ----------------------------------------------------------------------------
(defun kno:mark-invalid-entity (ent / edata etype)
  (if (and ent (entget ent))
    (progn
      (setq edata (entget ent)
            etype (cdr (assoc 0 edata))
      )
      (if (= etype "TEXT")
        (setq ent (kno:convert-text-to-mtext ent *LYR-KHESRA*)
              edata (if ent (entget ent) nil)
              etype (if edata (cdr (assoc 0 edata)) "")
        )
      )
      (if (assoc 62 edata)
        (setq edata (subst (cons 62 *COL-INVALID-MARK*) (assoc 62 edata) edata))
        (setq edata (append edata (list (cons 62 *COL-INVALID-MARK*))))
      )
      (if (= etype "MTEXT")
        (progn
          (setq edata
            (vl-remove-if
              '(lambda (x) (member (car x) '(90 63 45 441)))
              edata
            )
          )
          (setq edata
            (append edata
              (list
                '(90 . 1)
                (cons 63 *COL-INVALID-BG*)
                '(45 . 1.25)
              )
            )
          )
        )
      )
      (entmod edata)
      (entupd ent)
      ent
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Scan *LYR-KHESRA* layer for max existing integer number
;;; (Red color text/mtext unconditionally ignored)
;;; ----------------------------------------------------------------------------
(defun kno:scan-existing ( / ss i ent edata txt clean num max-num)
  (setq max-num 0
        ss (ssget "_X" (list '(0 . "TEXT,MTEXT") (cons 8 *LYR-KHESRA*)))
  )
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              edata (entget ent)
              txt (cdr (assoc 1 edata))
              clean (kno:clean-string txt)
        )
        (if (and (not (kno:is-red-old-khesra-p ent))
                 (kno:is-digits-p clean))
          (progn
            (setq num (atoi clean))
            (if (> num max-num)
              (setq max-num num)
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  max-num
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Refresh duplicates + organize layers
;;; (Red color text/mtext unconditionally ignored)
;;; Returns: (list dup-cnt valid-cnt max-num invalid-ents org-res)
;;; ----------------------------------------------------------------------------
(defun kno:refresh-duplicates ( / org-res ss-all i ent edata etype clean
                                  assoc-list entry cnt dup-total valid-total
                                  max-num invalid-ents)
  (setq dup-total 0
        valid-total 0
        max-num 0
        invalid-ents nil
        org-res '(0 0 0 0)
  )
  (if (not *kno-reactor-active*)
    (progn
      (setq *kno-reactor-active* T)
      ;; Step 1: Auto-Organize layers & convert TEXT -> MTEXT
      (setq org-res (kno:auto-organize-layers))

      ;; Step 2: Scan ALL entities on *LYR-KHESRA*
      (setq ss-all (ssget "_X" (list (cons 8 *LYR-KHESRA*)))
            assoc-list nil
      )
      (if ss-all
        (progn
          (setq i 0)
          (while (< i (sslength ss-all))
            (setq ent (ssname ss-all i)
                  edata (entget ent)
                  etype (cdr (assoc 0 edata))
            )
            ;; Red color text/mtext (purana Khesra) ko har haal mein ignore karein
            (if (not (and (member etype '("TEXT" "MTEXT"))
                          (kno:is-red-old-khesra-p ent)))
              (if (= etype "MTEXT")
                (progn
                  (setq clean (kno:clean-string (cdr (assoc 1 edata))))
                  (if (kno:is-digits-p clean)
                    (progn
                      (setq valid-total (1+ valid-total))
                      (if (> (atoi clean) max-num)
                        (setq max-num (atoi clean))
                      )
                      (setq entry (assoc clean assoc-list))
                      (if entry
                        (setq assoc-list
                          (subst
                            (cons clean (cons ent (cdr entry)))
                            entry
                            assoc-list
                          )
                        )
                        (setq assoc-list (cons (list clean ent) assoc-list))
                      )
                    )
                    (progn
                      (kno:mark-invalid-entity ent)
                      (setq invalid-ents (cons ent invalid-ents))
                    )
                  )
                )
                (progn
                  (kno:mark-invalid-entity ent)
                  (setq invalid-ents (cons ent invalid-ents))
                )
              )
            )
            (setq i (1+ i))
          )
          (foreach grp assoc-list
            (setq cnt (length (cdr grp)))
            (if (> cnt 1)
              (progn
                (setq dup-total (1+ dup-total))
                (foreach e (cdr grp)
                  (kno:set-entity-duplicate e)
                )
              )
              (foreach e (cdr grp)
                (kno:set-entity-normal e)
              )
            )
          )
        )
      )
      (setq *kno-reactor-active* nil)
    )
  )
  (list dup-total valid-total max-num invalid-ents org-res)
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Find entities matching a specific number string on *LYR-KHESRA*
;;; (Red color text/mtext unconditionally ignored)
;;; ----------------------------------------------------------------------------
(defun kno:find-matching-ents (target-str / ss i ent edata clean matches)
  (setq ss (ssget "_X" (list '(0 . "TEXT,MTEXT") (cons 8 *LYR-KHESRA*)))
        matches nil
  )
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              edata (entget ent)
              clean (kno:clean-string (cdr (assoc 1 edata)))
        )
        (if (and (not (kno:is-red-old-khesra-p ent))
                 (= clean target-str))
          (setq matches (cons ent matches))
        )
        (setq i (1+ i))
      )
    )
  )
  matches
)

;;; ----------------------------------------------------------------------------
;;; HELPER: Find missing integers from 1 to target-max on *LYR-KHESRA*
;;; (Red color text/mtext unconditionally ignored)
;;; ----------------------------------------------------------------------------
(defun kno:find-missing-numbers (target-max / ss i ent clean num-list missing-list n)
  (setq num-list nil
        missing-list nil
        ss (ssget "_X" (list '(0 . "MTEXT") (cons 8 *LYR-KHESRA*)))
  )
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              clean (kno:clean-string (cdr (assoc 1 (entget ent))))
        )
        (if (and (not (kno:is-red-old-khesra-p ent))
                 (kno:is-digits-p clean))
          (setq num-list (cons (atoi clean) num-list))
        )
        (setq i (1+ i))
      )
    )
  )
  (if (and target-max (> target-max 0))
    (progn
      (setq n 1)
      (while (<= n target-max)
        (if (not (member n num-list))
          (setq missing-list (cons n missing-list))
        )
        (setq n (1+ n))
      )
    )
  )
  (reverse missing-list)
)

;;; ----------------------------------------------------------------------------
;;; REACTOR CALLBACKS: Auto-detect manual edits, copies, deletes & property changes
;;; ----------------------------------------------------------------------------
(defun kno:on-command-ended (reactor params / cmd-name res dup-cnt)
  (setq cmd-name (strcase (car params)))
  (if (and *KNO-REACTOR-ON*
           (not *kno-reactor-active*)
           (not (member cmd-name '("KNO" "KHESRANUMBERING" "DUPLICATEKHESRASCAN" "FL" "FALSELINE")))
           (or *kno-need-scan*
               (wcmatch cmd-name
                 "*TEXTEDIT*,*DDEDIT*,*MTEDIT*,*PROPERTIES*,*CHPROP*,*CHANGE*,*COPY*,*MIRROR*,*ARRAY*,*ERASE*,*UNDO*,*U*,*PASTE*,*MATCHPROP*"
               )
           )
      )
    (progn
      (setq *kno-need-scan* nil)
      (if (tblsearch "LAYER" *LYR-KHESRA*)
        (progn
          (setq res (kno:refresh-duplicates)
                dup-cnt (car res)
          )
          (if (> dup-cnt 0)
            (princ (strcat "
[AUTO-ALERT] " (itoa dup-cnt)
                           " duplicate Khesra number(s) on '" *LYR-KHESRA* "' -> Marked Blue + Yellow BG!"
                   )
            )
          )
        )
      )
    )
  )
  (princ)
)

(defun kno:install-reactors ( / )
  (if *kno-cmd-reactor*
    (progn
      (vlr-remove *kno-cmd-reactor*)
      (setq *kno-cmd-reactor* nil)
    )
  )
  (if *KNO-REACTOR-ON*
    (setq *kno-cmd-reactor*
      (vlr-command-reactor
        "KNO-AUTO-DUP-REACTOR"
        '(
          (:vlr-commandEnded . kno:on-command-ended)
          (:vlr-commandCancelled . kno:on-command-ended)
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; HELPERS FOR FL / FALSELINE (3-PT ELONGATED S-SHAPE)
;;; ----------------------------------------------------------------------------
(defun fl:get-snap-and-perp-angle (cur-pt pick-rad / p1 p2 ss i ent best-ent best-dist
                                                    best-pt cp d param deriv ang perp-ang)
  (setq p1 (list (- (car cur-pt) pick-rad) (- (cadr cur-pt) pick-rad))
        p2 (list (+ (car cur-pt) pick-rad) (+ (cadr cur-pt) pick-rad))
        ss (ssget "_C" p1 p2 '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE,ELLIPSE")))
        best-ent nil
        best-dist 1e99
        best-pt cur-pt
        perp-ang (/ pi 2.0)
  )
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (if (/= (strcase (cdr (assoc 8 (entget ent)))) (strcase *LYR-FALSELINE*))
          (progn
            (setq cp (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list ent cur-pt)))
            (if (not (vl-catch-all-error-p cp))
              (progn
                (setq d (distance (list (car cur-pt) (cadr cur-pt))
                                  (list (car cp) (cadr cp))))
                (if (< d best-dist)
                  (progn
                    (setq best-dist d
                          best-ent ent
                          best-pt cp
                    )
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (if best-ent
    (progn
      (setq param (vl-catch-all-apply 'vlax-curve-getParamAtPoint (list best-ent best-pt)))
      (if (not (vl-catch-all-error-p param))
        (progn
          (setq deriv (vl-catch-all-apply 'vlax-curve-getFirstDeriv (list best-ent param)))
          (if (and (not (vl-catch-all-error-p deriv))
                   (or (/= (car deriv) 0.0) (/= (cadr deriv) 0.0)))
            (progn
              (setq ang (atan (cadr deriv) (car deriv)))
              (setq perp-ang (+ ang (/ pi 2.0)))
            )
          )
        )
      )
    )
  )
  (list (list (car best-pt) (cadr best-pt) 0.0) perp-ang)
)

(defun fl:calc-s-vertices (mid-pt perp-ang sz / half-len p-bot p-mid p-top wid)
  (setq half-len (* sz 0.5)
        p-bot (polar mid-pt (+ perp-ang pi) half-len)
        p-mid (list (car mid-pt) (cadr mid-pt))
        p-top (polar mid-pt perp-ang half-len)
        wid (* sz *FL-WIDTH-RATIO*)
  )
  (list (list (car p-bot) (cadr p-bot))
        p-mid
        (list (car p-top) (cadr p-top))
        wid
  )
)

(defun fl:make-s-curve (mid-pt perp-ang sz / lyr geom p1 p2 p3 wid)
  (setq lyr (kno:ensure-fl-layer)
        geom (fl:calc-s-vertices mid-pt perp-ang sz)
        p1 (car geom)
        p2 (cadr geom)
        p3 (caddr geom)
        wid (cadddr geom)
  )
  (entmakex
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      (cons 8 lyr)
      '(62 . 256)
      '(100 . "AcDbPolyline")
      '(90 . 3)
      '(70 . 0)
      (cons 43 wid)
      (cons 10 p1)
      (cons 42 *FL-BULGE*)
      (cons 10 p2)
      (cons 42 (- *FL-BULGE*))
      (cons 10 p3)
      '(42 . 0.0)
    )
  )
)

(defun fl:update-s-curve (ent mid-pt perp-ang sz / geom p1 p2 p3 wid new-edata)
  (if (and ent (entget ent))
    (progn
      (setq geom (fl:calc-s-vertices mid-pt perp-ang sz)
            p1 (car geom)
            p2 (cadr geom)
            p3 (caddr geom)
            wid (cadddr geom)
            new-edata
              (list
                (cons -1 ent)
                '(0 . "LWPOLYLINE")
                '(100 . "AcDbEntity")
                (cons 8 *LYR-FALSELINE*)
                '(62 . 256)
                '(100 . "AcDbPolyline")
                '(90 . 3)
                '(70 . 0)
                (cons 43 wid)
                (cons 10 p1)
                (cons 42 *FL-BULGE*)
                (cons 10 p2)
                (cons 42 (- *FL-BULGE*))
                (cons 10 p3)
                '(42 . 0.0)
              )
      )
      (entmod new-edata)
      (entupd ent)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; COMMAND 1: KNO / KHESRANUMBERING
;;; ----------------------------------------------------------------------------
(defun c:KNO ( / *error* old-osmode old-cmdecho old-clayer lyr-name org-res
                 max-existing cur-num ht start-inp temp-ent gr gr-type
                 gr-data pt num-str placed-ent history-stack inp-str
                 matches edata)

  (defun *error* (msg)
    (setq *kno-reactor-active* nil)
    (if (and temp-ent (entget temp-ent))
      (entdel temp-ent)
    )
    (if old-osmode (setvar "OSMODE" old-osmode))
    (if old-clayer (setvar "CLAYER" old-clayer))
    (if old-cmdecho (setvar "CMDECHO" old-cmdecho))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "
[KNO Error]: " msg))
    )
    (princ)
  )

  (setq old-osmode (getvar "OSMODE")
        old-cmdecho (getvar "CMDECHO")
        old-clayer (getvar "CLAYER")
  )
  (setvar "CMDECHO" 0)

  (setq lyr-name (kno:ensure-layer))
  (setvar "CLAYER" lyr-name)

  ;; Organize layers & convert TEXT->MTEXT
  (setq org-res (kno:auto-organize-layers))

  (setq max-existing (kno:scan-existing)
        cur-num (1+ max-existing)
        ht (kno:get-crosshair-height *KNO-SCALE-FACTOR*)
  )

  (princ (strcat "
[KNO] Layer: '" *LYR-KHESRA* "' (MTEXT) | Last Max Khesra: "
                 (itoa max-existing)
                 " | Next: " (itoa cur-num)
                 " | Scale: " (rtos (* *KNO-SCALE-FACTOR* 100.0) 2 0) "% of Crosshair"
         )
  )

  (setq start-inp (getint (strcat "
Start Khesra Number <" (itoa cur-num) ">: ")))
  (if (and start-inp (> start-inp 0))
    (setq cur-num start-inp)
  )

  (setvar "OSMODE" 0)
  (setq history-stack nil
        temp-ent nil
        inp-str ""
  )

  (princ (strcat "
Click inside plot to place Khesra [" (itoa cur-num)
                 "] or type Number / [Undo/Exit]: "
         )
  )

  (while T
    (setq num-str (itoa cur-num)
          ht (kno:get-crosshair-height *KNO-SCALE-FACTOR*)
    )
    (if (or (not temp-ent) (not (entget temp-ent)))
      (setq temp-ent (kno:make-normal-mtext '(0.0 0.0 0.0) num-str ht))
    )

    (setq gr (grread T 15 0))
    (setq gr-type (car gr)
          gr-data (cadr gr)
    )
    (setq ht (kno:get-crosshair-height *KNO-SCALE-FACTOR*))

    (cond
      ((= gr-type 5)
       (if (and temp-ent (entget temp-ent))
         (progn
           (setq edata (entget temp-ent))
           (setq edata (subst (cons 10 gr-data) (assoc 10 edata) edata))
           (setq edata (subst (cons 40 ht) (assoc 40 edata) edata))
           (entmod edata)
           (entupd temp-ent)
         )
       )
      )

      ((= gr-type 3)
       (setq pt gr-data)
       (if (and temp-ent (entget temp-ent))
         (progn
           (entdel temp-ent)
           (setq temp-ent nil)
         )
       )
       (setq placed-ent (kno:make-normal-mtext pt num-str ht))
       (setq matches (kno:find-matching-ents num-str))
       (if (> (length matches) 1)
         (progn
           (foreach m matches
             (kno:set-entity-duplicate m)
           )
           (princ (strcat "
[ALERT] Duplicate Khesra '" num-str "' detected! Highlighted in Blue + Yellow BG."))
         )
         (princ (strcat "
Placed Khesra (MTEXT): " num-str))
       )
       (setq history-stack (cons (list placed-ent num-str cur-num) history-stack))
       (setq cur-num (1+ cur-num)
             inp-str ""
       )
       (princ (strcat "
Click inside plot to place Khesra [" (itoa cur-num)
                      "] or type Number / [Undo/Exit]: "
              )
       )
      )

      ((= gr-type 25)
       (if (and temp-ent (entget temp-ent))
         (entdel temp-ent)
       )
       (setq temp-ent nil)
       (princ "
[KNO] Numbering completed.")
       (exit)
      )

      ((= gr-type 2)
       (cond
         ((or (= gr-data 13) (= gr-data 32))
          (cond
            ((= inp-str "")
             (if (and temp-ent (entget temp-ent))
               (entdel temp-ent)
             )
             (setq temp-ent nil)
             (princ "
[KNO] Numbering completed.")
             (exit)
            )
            ((or (= (strcase inp-str) "U") (= (strcase inp-str) "UNDO"))
             (setq inp-str "")
             (if history-stack
               (let* ((last-rec (car history-stack))
                      (last-num-str (cadr last-rec))
                      (last-num-val (caddr last-rec))
                      (rem-matches nil))
                 (setq history-stack (cdr history-stack))
                 (setq rem-matches (kno:find-matching-ents last-num-str))
                 (if rem-matches
                   (entdel (car rem-matches))
                 )
                 (setq rem-matches (kno:find-matching-ents last-num-str))
                 (if (= (length rem-matches) 1)
                   (kno:set-entity-normal (car rem-matches))
                 )
                 (setq cur-num last-num-val)
                 (if (and temp-ent (entget temp-ent))
                   (progn
                     (entdel temp-ent)
                     (setq temp-ent nil)
                   )
                 )
                 (princ (strcat "
[UNDO] Removed Khesra " last-num-str ". Counter reset to [" (itoa cur-num) "]."))
               )
               (princ "
[UNDO] Nothing to undo in current session.")
             )
             (princ (strcat "
Click inside plot to place Khesra [" (itoa cur-num)
                            "] or type Number / [Undo/Exit]: "
                    )
             )
            )
            ((or (= (strcase inp-str) "E") (= (strcase inp-str) "EXIT"))
             (if (and temp-ent (entget temp-ent))
               (entdel temp-ent)
             )
             (setq temp-ent nil)
             (princ "
[KNO] Numbering completed.")
             (exit)
            )
            ((kno:is-digits-p inp-str)
             (if (> (atoi inp-str) 0)
               (progn
                 (setq cur-num (atoi inp-str))
                 (if (and temp-ent (entget temp-ent))
                   (progn
                     (entdel temp-ent)
                     (setq temp-ent nil)
                   )
                 )
                 (if (kno:find-matching-ents (itoa cur-num))
                   (princ (strcat "
[WARNING] Khesra '" (itoa cur-num) "' already exists on '" *LYR-KHESRA* "'!"))
                   (princ (strcat "
[KNO] Next Khesra set to: " (itoa cur-num)))
                 )
               )
               (princ "
[KNO] Invalid number (must be > 0).")
             )
             (setq inp-str "")
             (princ (strcat "
Click inside plot to place Khesra [" (itoa cur-num)
                            "] or type Number / [Undo/Exit]: "
                    )
             )
            )
            (T
             (princ (strcat "
[KNO] Invalid option '" inp-str "'. Type number, U, or press Enter to exit."))
             (setq inp-str "")
            )
          )
         )
         ((= gr-data 8)
          (if (> (strlen inp-str) 0)
            (progn
              (setq inp-str (substr inp-str 1 (1- (strlen inp-str))))
              (princ (strcat "Input: " inp-str "   "))
            )
          )
         )
         ((= gr-data 27)
          (if (and temp-ent (entget temp-ent))
            (entdel temp-ent)
          )
          (setq temp-ent nil)
          (princ "
[KNO] Cancelled.")
          (exit)
         )
         ((and (>= gr-data 33) (<= gr-data 126))
          (setq inp-str (strcat inp-str (chr gr-data)))
          (princ (chr gr-data))
         )
       )
      )
    )
  )
)

;;; Alias: KHESRANUMBERING -> KNO
(defun c:KHESRANUMBERING ( / ) (c:KNO))

;;; ----------------------------------------------------------------------------
;;; COMMAND 2: DUPLICATEKHESRASCAN
;;; (Zoom sirf Invalid/Non-Numeric objects par hoga, Duplicates sirf highlight honge)
;;; ----------------------------------------------------------------------------
(defun c:DUPLICATEKHESRASCAN ( / *error* old-cmdecho res dup-count valid-count
                                 max-num invalid-ents org-res mv-k mv-c mv-fl conv-cnt
                                 inp-max target-max missing-list missing-str invalid-ss e)
  (defun *error* (msg)
    (setq *kno-reactor-active* nil)
    (if old-cmdecho (setvar "CMDECHO" old-cmdecho))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "
[DUPLICATEKHESRASCAN Error]: " msg))
    )
    (princ)
  )

  (setq old-cmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (setq res (kno:refresh-duplicates)
        dup-count (car res)
        valid-count (cadr res)
        max-num (caddr res)
        invalid-ents (cadddr res)
        org-res (car (cddddr res))
        mv-k (nth 0 org-res)
        mv-c (nth 1 org-res)
        mv-fl (nth 2 org-res)
        conv-cnt (nth 3 org-res)
  )

  (setq inp-max (getint (strcat "
Max Khesra Number for missing check <" (itoa max-num) ">: ")))
  (setq target-max (if (and inp-max (> inp-max 0)) inp-max max-num))

  (setq missing-list (kno:find-missing-numbers target-max))
  (if missing-list
    (progn
      (setq missing-str "")
      (foreach m missing-list
        (if (= missing-str "")
          (setq missing-str (itoa m))
          (setq missing-str (strcat missing-str ", " (itoa m)))
        )
      )
    )
    (setq missing-str "None")
  )

  (princ
    (strcat "
[SUMMARY] Total Khesra: " (itoa valid-count)
            " | Max No: " (itoa target-max)
            " | Duplicates: " (itoa dup-count)
            " | Missing: " (itoa (length missing-list))
            " | TEXT->MTEXT: " (itoa conv-cnt)
            " | Invalid: " (itoa (length invalid-ents))
            " | Moved(K/C/FL): " (itoa mv-k) "/" (itoa mv-c) "/" (itoa mv-fl)
    )
  )

  (if missing-list
    (princ (strcat "
[MISSING] " missing-str))
    (princ (strcat "
[MISSING] None (1 to " (itoa target-max) " sabhi complete hain)"))
  )

  ;; Zoom sirf Invalid / Non-Numeric objects par
  (if invalid-ents
    (progn
      (princ (strcat "
[INVALID-ALERT] " (itoa (length invalid-ents))
                     " non-numeric/stray object(s) found on '" *LYR-KHESRA* "'! Marked & zooming..."
             )
      )
      (setq invalid-ss (ssadd))
      (foreach e invalid-ents
        (if (and e (entget e))
          (ssadd e invalid-ss)
        )
      )
      (if (> (sslength invalid-ss) 0)
        (progn
          (sssetfirst nil invalid-ss)
          (command "_.ZOOM" "_Object" invalid-ss "")
        )
      )
    )
  )

  (setvar "CMDECHO" old-cmdecho)
  (princ)
)

;;; ----------------------------------------------------------------------------
;;; COMMAND 3: FL / FALSELINE
;;; ----------------------------------------------------------------------------
(defun c:FL ( / *error* old-osmode old-cmdecho old-clayer lyr-name sz
                temp-ent gr gr-type gr-data snap-res snap-pt perp-ang
                placed-ent history-stack inp-str last-ent)

  (defun *error* (msg)
    (if (and temp-ent (entget temp-ent))
      (entdel temp-ent)
    )
    (if old-osmode (setvar "OSMODE" old-osmode))
    (if old-clayer (setvar "CLAYER" old-clayer))
    (if old-cmdecho (setvar "CMDECHO" old-cmdecho))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "
[FL Error]: " msg))
    )
    (princ)
  )

  (setq old-osmode (getvar "OSMODE")
        old-cmdecho (getvar "CMDECHO")
        old-clayer (getvar "CLAYER")
  )
  (setvar "CMDECHO" 0)

  (setq lyr-name (kno:ensure-fl-layer))
  (setvar "CLAYER" lyr-name)
  (setvar "OSMODE" *FL-OSNAP-MODE*)

  (setq sz (kno:get-crosshair-height *FL-SCALE-FACTOR*)
        history-stack nil
        temp-ent nil
        inp-str ""
  )

  (princ (strcat "
[FL] Layer: '" *LYR-FALSELINE* "' | Scale: "
                 (rtos (* *FL-SCALE-FACTOR* 100.0) 2 0) "% of Crosshair"
         )
  )
  (princ "
Hover & click on plot boundary line to place False Line or [Undo/Exit]: ")

  (while T
    (setq sz (kno:get-crosshair-height *FL-SCALE-FACTOR*))
    (if (or (not temp-ent) (not (entget temp-ent)))
      (setq temp-ent (fl:make-s-curve '(0.0 0.0 0.0) (/ pi 2.0) sz))
    )
    (setq gr (grread T 15 0))
    (setq gr-type (car gr)
          gr-data (cadr gr)
    )
    (setq sz (kno:get-crosshair-height *FL-SCALE-FACTOR*))

    (cond
      ((= gr-type 5)
       (setq snap-res (fl:get-snap-and-perp-angle gr-data (* sz *FL-PICK-MULT*))
             snap-pt (car snap-res)
             perp-ang (cadr snap-res)
       )
       (fl:update-s-curve temp-ent snap-pt perp-ang sz)
      )
      ((= gr-type 3)
       (setq snap-res (fl:get-snap-and-perp-angle gr-data (* sz *FL-PICK-MULT*))
             snap-pt (car snap-res)
             perp-ang (cadr snap-res)
       )
       (if (and temp-ent (entget temp-ent))
         (progn
           (entdel temp-ent)
           (setq temp-ent nil)
         )
       )
       (setq placed-ent (fl:make-s-curve snap-pt perp-ang sz))
       (if placed-ent
         (setq history-stack (cons placed-ent history-stack))
       )
       (setq inp-str "")
       (princ "
False Line placed. Click next boundary line or [Undo/Exit]: ")
      )
      ((= gr-type 25)
       (if (and temp-ent (entget temp-ent))
         (entdel temp-ent)
       )
       (setq temp-ent nil)
       (princ "
[FL] False Line placement completed.")
       (exit)
      )
      ((= gr-type 2)
       (cond
         ((or (= gr-data 13) (= gr-data 32))
          (cond
            ((= inp-str "")
             (if (and temp-ent (entget temp-ent))
               (entdel temp-ent)
             )
             (setq temp-ent nil)
             (princ "
[FL] False Line placement completed.")
             (exit)
            )
            ((or (= (strcase inp-str) "U") (= (strcase inp-str) "UNDO"))
             (setq inp-str "")
             (if history-stack
               (progn
                 (setq last-ent (car history-stack)
                       history-stack (cdr history-stack)
                 )
                 (if (and last-ent (entget last-ent))
                   (entdel last-ent)
                 )
                 (princ "
[UNDO] Last False Line removed.")
               )
               (princ "
[UNDO] Nothing to undo in current session.")
             )
             (princ "
Click on plot boundary line to place False Line or [Undo/Exit]: ")
            )
            ((or (= (strcase inp-str) "E") (= (strcase inp-str) "EXIT"))
             (if (and temp-ent (entget temp-ent))
               (entdel temp-ent)
             )
             (setq temp-ent nil)
             (princ "
[FL] False Line placement completed.")
             (exit)
            )
            (T
             (princ (strcat "
[FL] Invalid option '" inp-str "'. Type U or press Enter to exit."))
             (setq inp-str "")
            )
          )
         )
         ((= gr-data 8)
          (if (> (strlen inp-str) 0)
            (progn
              (setq inp-str (substr inp-str 1 (1- (strlen inp-str))))
              (princ (strcat "Input: " inp-str "   "))
            )
          )
         )
         ((= gr-data 27)
          (if (and temp-ent (entget temp-ent))
            (entdel temp-ent)
          )
          (setq temp-ent nil)
          (princ "
[FL] Cancelled.")
          (exit)
         )
         ((and (>= gr-data 33) (<= gr-data 126))
          (setq inp-str (strcat inp-str (chr gr-data)))
          (princ (chr gr-data))
         )
       )
      )
    )
  )
)

;;; Alias: FALSELINE -> FL
(defun c:FALSELINE ( / ) (c:FL))

;;; ============================================================================
;;; ON-LOAD AUTO EXECUTION (APPLOAD hote hi ye apne aap run hoga)
;;; ============================================================================
(kno:install-reactors)

(setq *kno-load-org* (kno:auto-organize-layers))
(princ
  (strcat "
[AUTO-LOAD] Layers organized -> Khesra moved: " (itoa (nth 0 *kno-load-org*))
          " | Cutting moved: " (itoa (nth 1 *kno-load-org*))
          " | FL moved: " (itoa (nth 2 *kno-load-org*))
          " | TEXT->MTEXT: " (itoa (nth 3 *kno-load-org*))
  )
)
(princ "
Kistwar LISP V12 Loaded! Commands: KNO / KHESRANUMBERING | FL / FALSELINE | DUPLICATEKHESRASCAN")
(princ)
