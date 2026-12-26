;;; ==========================================================================
;;; sh_text_clean_core.lsp  (Hosted on GitHub)
;;; AutoCAD Visual LISP port of sh_text_clean.jsx
;;; ==========================================================================
(vl-load-com)

(defun sh-cfg (key) (cdr (assoc key *SH-CFG*)))

;; ---- Regex helper (VBScript.RegExp) ----
(defun sh-rx-test (pattern str ignoreCase / rx res)
  (setq rx (vlax-create-object "VBScript.RegExp"))
  (vlax-put rx 'Pattern pattern)
  (vlax-put rx 'IgnoreCase (if ignoreCase :vlax-true :vlax-false))
  (vlax-put rx 'Global :vlax-true)
  (setq res (= (vlax-invoke rx 'Test str) :vlax-true))
  (vlax-release-object rx)
  res
)

(defun sh-rx-replace (pattern str repl ignoreCase / rx res)
  (setq rx (vlax-create-object "VBScript.RegExp"))
  (vlax-put rx 'Pattern pattern)
  (vlax-put rx 'IgnoreCase (if ignoreCase :vlax-true :vlax-false))
  (vlax-put rx 'Global :vlax-true)
  (setq res (vlax-invoke rx 'Replace str repl))
  (vlax-release-object rx)
  res
)

;; ---- String & MTEXT normalization ----
(defun sh-strip-mtext (s)
  (setq s (sh-rx-replace "\\\\P" s " " nil))          ; paragraph break -> space
  (setq s (sh-rx-replace "\\\\~" s " " nil))          ; non-breaking space -> space
  (setq s (sh-rx-replace "\\\\[A-Za-z][^;]*;" s "" nil)) ; font/color/height codes
  (setq s (sh-rx-replace "[{}]" s "" nil))
  s
)

(defun sh-norm (s)
  (setq s (sh-strip-mtext s))
  (setq s (sh-rx-replace "[\\u2018\\u2019\\u2032]" s "'" nil))
  (setq s (sh-rx-replace "[\\u201C\\u201D\\u2033]" s "\"" nil))
  (setq s (sh-rx-replace "''" s "\"" nil))            ; AutoCAD double-apostrophe -> "
  (setq s (sh-rx-replace "[\\r\\n\\t]+" s " " nil))
  (setq s (sh-rx-replace "\\s+" s " " nil))
  (setq s (sh-rx-replace "\\s*/\\s*" s "/" nil))      ; fix multiline breaks after "/" (e.g. H.S./\P9'-0" CLG.)
  (vl-string-trim " " s)
)

(defun sh-styled (orig rep)
  (if (not (sh-cfg 'KEEP_CASE))
    rep
    (if (and (> (strlen orig) 0) (= orig (strcase orig)))
      (strcase rep)
      rep
    )
  )
)

(defun sh-fix-clg (str)
  (sh-rx-replace "\\bCLG\\b\\.?" str "CEILING" T)
)

;; ---- Parse library lines into assoc list: ((UPPER_FIND . (find words rep)) ...) ----
(defun sh-split-words (s / pos out)
  (setq out '())
  (while (setq pos (vl-string-search " " s))
    (if (> pos 0) (setq out (append out (list (substr s 1 pos)))))
    (setq s (vl-string-left-trim " " (substr s (+ pos 2))))
  )
  (if (> (strlen s) 0) (setq out (append out (list s))))
  out
)

(defun sh-parse-lib (lines / out ln eqPos f rep uf)
  (setq out '())
  (foreach raw lines
    (setq ln (vl-string-trim " \t" raw))
    (if (and (> (strlen ln) 0) (/= (substr ln 1 1) "#"))
      (progn
        (setq eqPos (vl-string-search "=" ln))
        (if eqPos
          (progn
            (setq f   (sh-norm (substr ln 1 eqPos)))
            (setq rep (vl-string-trim " \t" (substr ln (+ eqPos 2))))
            (if (= rep "") (setq rep nil))
          )
          (progn
            (setq f   (sh-norm ln))
            (setq rep nil)
          )
        )
        (if (> (strlen f) 0)
          (progn
            (setq uf (strcase f))
            (setq out (cons (list uf (sh-split-words uf) rep) out))
          )
        )
      )
    )
  )
  (reverse out)
)

;; ---- Layer creation & entity helpers ----
(defun sh-ensure-layer (doc layName / layers lay)
  (setq layers (vla-get-Layers doc))
  (if (vl-catch-all-error-p (setq lay (vl-catch-all-apply 'vla-Item (list layers layName))))
    (setq lay (vla-Add layers layName))
  )
  (if (and lay (not (vl-catch-all-error-p lay)))
    (vl-catch-all-apply 'vla-put-Lock (list lay :vlax-false))
  )
)

(defun sh-get-center (obj / minPt maxPt p1 p2)
  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'minPt 'maxPt))))
    (progn
      (setq p1 (vlax-safearray->list minPt)
            p2 (vlax-safearray->list maxPt))
      (list (/ (+ (car p1) (car p2)) 2.0)
            (/ (+ (cadr p1) (cadr p2)) 2.0)
            0.0)
    )
    (vlax-get obj 'InsertionPoint)
  )
)

(defun sh-move-to-layer (doc obj layName)
  (if (not (sh-cfg 'DRY_RUN))
    (progn
      (sh-ensure-layer doc layName)
      (vl-catch-all-apply 'vla-put-Layer (list obj layName))
    )
  )
)

(defun sh-set-text (obj newStr)
  (if (not (sh-cfg 'DRY_RUN))
    (vl-catch-all-apply 'vla-put-TextString (list obj newStr))
  )
)

(defun sh-center-text (obj / objType oldCtr newCtr dx dy)
  (if (not (sh-cfg 'DRY_RUN))
    (progn
      (setq objType (vla-get-ObjectName obj)
            oldCtr  (sh-get-center obj))
      (cond
        ((= objType "AcDbText")
         (vl-catch-all-apply 'vla-put-Alignment (list obj acAlignmentMiddleCenter))
        )
        ((= objType "AcDbMText")
         (vl-catch-all-apply 'vla-put-AttachmentPoint (list obj acAttachmentPointMiddleCenter))
        )
      )
      (setq newCtr (sh-get-center obj)
            dx (- (car oldCtr) (car newCtr))
            dy (- (cadr oldCtr) (cadr newCtr)))
      (if (or (> (abs dx) 1e-4) (> (abs dy) 1e-4))
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point 0 0 0) (vlax-3d-point dx dy 0)))
      )
    )
  )
)

;; ---- Pattern checks ----
(defun sh-is-ceiling-whole (s)
  (or
    (sh-rx-test "^\\d+(\\.\\d+)?\\s*'\\s*(-?\\s*\\d+\\s*\"?)?\\s*(CEILING|CLG)\\.?$" s T)
    (sh-rx-test "^\\d+(\\.\\d+)?\\s*FT\\.?\\s*(CEILING|CLG)\\.?$" s T)
  )
)

(defun sh-is-dim (s)
  (or
    (sh-rx-test "^\\d+(\\.\\d+)?\\s*'?\\s*(-\\s*\\d+(\\s+\\d+/\\d+)?\\s*\"?)?\\s*[X\\u00D7]\\s*\\d+(\\.\\d+)?\\s*'?\\s*(-\\s*\\d+(\\s+\\d+/\\d+)?\\s*\"?)?$" s T)
    (sh-rx-test "^\\d+\\s*'\\s*-\\s*\\d+(\\s+\\d+/\\d+)?\\s*\"?$" s T)
    (sh-rx-test "^\\d+(\\.\\d+)?\\s*(m|mm|cm)?\\s*[X\\u00D7]\\s*\\d+(\\.\\d+)?\\s*(m|mm|cm)$" s T)
  )
)

;; ---- Main Entry Point ----
(defun sh-text-clean-run ( / doc layers lockedLays layObj ss i n ent obj lay raw s u
                             libRooms libRooms2 libSmall libCeil
                             skipLayers entry rep newTxt
                             cntScanned cntCeil cntRoom cntRoom2 cntDim cntSmall cntRenamed cntJoined
                             heights words hItem wItem bestW bestD d maxDist joinedTxt
                             processedObjs sortedObjs)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        layers (vla-get-Layers doc))
  (vla-StartUndoMark doc)

  ;; Temporarily unlock all layers so moves/renames never fail silently
  (setq lockedLays '())
  (vlax-for layObj layers
    (if (= (vla-get-Lock layObj) :vlax-true)
      (progn
        (setq lockedLays (cons (vla-get-Name layObj) lockedLays))
        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
      )
    )
  )

  (setq libRooms  (sh-parse-lib *SH-LIB-ROOMS*)
        libRooms2 (sh-parse-lib *SH-LIB-ROOMS2*)
        libSmall  (sh-parse-lib *SH-LIB-SMALL*)
        libCeil   (sh-parse-lib *SH-LIB-CEILING*))

  (setq skipLayers
    (if (sh-cfg 'SKIP_EXISTING_LAYERS)
      (list (strcase (sh-cfg 'LAYER_SMALL))
            (strcase (sh-cfg 'LAYER_ROOMS))
            (strcase (sh-cfg 'LAYER_CEILING)))
      '()
    )
  )

  (setq cntScanned 0 cntCeil 0 cntRoom 0 cntRoom2 0 cntDim 0 cntSmall 0 cntRenamed 0 cntJoined 0
        heights '() words '() processedObjs '() sortedObjs '())

  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
  (if (null ss)
    (princ "\n[CleanText] No TEXT or MTEXT objects found.")
    (progn
      (setq n (sslength ss) i 0)
      (while (< i n)
        (setq ent (ssname ss i)
              obj (vlax-ename->vla-object ent)
              lay (strcase (vla-get-Layer obj))
              i   (1+ i))

        (if (not (member lay skipLayers))
          (progn
            (setq cntScanned (1+ cntScanned)
                  processedObjs (cons obj processedObjs)
                  raw (vla-get-TextString obj)
                  s   (sh-norm raw)
                  u   (strcase s))

            (if (and (> (strlen s) 0) (<= (strlen s) (sh-cfg 'MAX_TEXT_LEN)))
              (cond
                ;; 1. Small library
                ((and (sh-cfg 'DO_SMALL) (setq entry (assoc u libSmall)))
                 (setq rep (caddr entry))
                 (if rep
                   (progn (sh-set-text obj (sh-styled s rep)) (setq cntRenamed (1+ cntRenamed)))
                 )
                 (sh-move-to-layer doc obj (sh-cfg 'LAYER_SMALL))
                 (setq cntSmall (1+ cntSmall) sortedObjs (cons obj sortedObjs))
                )

                ;; 2. Room Names library
                ((and (sh-cfg 'DO_ROOMS) (setq entry (assoc u libRooms)))
                 (setq rep (caddr entry))
                 (if rep
                   (progn (sh-set-text obj (sh-styled s rep)) (setq cntRenamed (1+ cntRenamed)))
                 )
                 (sh-move-to-layer doc obj (sh-cfg 'LAYER_ROOMS))
                 (setq cntRoom (1+ cntRoom) sortedObjs (cons obj sortedObjs))
                )

                ;; 3. Secondary Room Names library
                ((and (sh-cfg 'DO_ROOMS2) (setq entry (assoc u libRooms2)))
                 (setq rep (caddr entry))
                 (if rep
                   (progn (sh-set-text obj (sh-styled s rep)) (setq cntRenamed (1+ cntRenamed)))
                 )
                 (sh-move-to-layer doc obj (sh-cfg 'LAYER_ROOMS2))
                 (setq cntRoom2 (1+ cntRoom2) sortedObjs (cons obj sortedObjs))
                )

                ;; 4. Ceiling Height library
                ((and (sh-cfg 'DO_CEILING) (setq entry (assoc u libCeil)))
                 (setq rep (caddr entry))
                 (cond
                   (rep
                    (sh-set-text obj (sh-styled s rep))
                    (setq cntRenamed (1+ cntRenamed)))
                   ((sh-cfg 'REPLACE_CLG)
                    (setq newTxt (sh-fix-clg raw))
                    (if (/= newTxt raw)
                      (progn (sh-set-text obj newTxt) (setq cntRenamed (1+ cntRenamed)))
                    ))
                 )
                 (sh-move-to-layer doc obj (sh-cfg 'LAYER_CEILING))
                 (setq cntCeil (1+ cntCeil) sortedObjs (cons obj sortedObjs))
                )

                ;; 5. Whole-frame Ceiling pattern
                ((and (sh-cfg 'DO_CEILING) (sh-is-ceiling-whole s))
                 (if (sh-cfg 'REPLACE_CLG)
                   (progn
                     (setq newTxt (sh-fix-clg raw))
                     (if (/= newTxt raw)
                       (progn (sh-set-text obj newTxt) (setq cntRenamed (1+ cntRenamed)))
                     )
                   )
                 )
                 (sh-move-to-layer doc obj (sh-cfg 'LAYER_CEILING))
                 (setq cntCeil (1+ cntCeil) sortedObjs (cons obj sortedObjs))
                )

                ;; 6. Split Ceiling candidates (height + CEILING word)
                ((and (sh-cfg 'DO_CEILING) (sh-rx-test "^(CEILING|CLG)\\.?$" s T))
                 (setq words (cons (list obj s (sh-get-center obj) nil) words))
                )
                ((and (sh-cfg 'DO_CEILING) (sh-rx-test "^\\d+(\\.\\d+)?\\s*'$" s T))
                 (setq heights (cons (list obj s (sh-get-center obj) nil) heights))
                )

                ;; 7. Dimensions
                ((and (sh-cfg 'DO_DIMS) (sh-is-dim s))
                 (sh-move-to-layer doc obj (sh-cfg 'LAYER_DIMS))
                 (setq cntDim (1+ cntDim) sortedObjs (cons obj sortedObjs))
                )
              )
            )
          )
        )
      )

      ;; ---- Pair nearby Ceiling Height + CEILING word ----
      (setq maxDist (sh-cfg 'CEILING_PAIR_MAX_DIST))
      (foreach hItem heights
        (setq bestW nil bestD maxDist)
        (foreach wItem words
          (if (not (cadddr wItem))
            (progn
              (setq d (distance (caddr hItem) (caddr wItem)))
              (if (<= d bestD) (setq bestD d bestW wItem))
            )
          )
        )
        (if bestW
          (progn
            (setq words (subst (list (car bestW) (cadr bestW) (caddr bestW) T) bestW words))
            (if (sh-cfg 'JOIN_CEILING_PAIRS)
              (progn
                (setq joinedTxt (strcat (cadr hItem) " " (cadr bestW)))
                (if (sh-cfg 'REPLACE_CLG) (setq joinedTxt (sh-fix-clg joinedTxt)))
                (sh-set-text (car hItem) joinedTxt)
                (if (not (sh-cfg 'DRY_RUN)) (vl-catch-all-apply 'vla-Delete (list (car bestW))))
                (setq cntJoined (1+ cntJoined))
              )
              (sh-move-to-layer doc (car bestW) (sh-cfg 'LAYER_CEILING))
            )
            (sh-move-to-layer doc (car hItem) (sh-cfg 'LAYER_CEILING))
            (setq cntCeil (1+ cntCeil) sortedObjs (cons (car hItem) sortedObjs))
          )
        )
      )

      ;; ---- Move lone unpaired CEILING / CLG words to Ceiling Height ----
      (foreach wItem words
        (if (not (cadddr wItem))
          (progn
            (if (sh-cfg 'REPLACE_CLG)
              (progn
                (setq newTxt (sh-fix-clg (cadr wItem)))
                (if (/= newTxt (cadr wItem))
                  (progn (sh-set-text (car wItem) newTxt) (setq cntRenamed (1+ cntRenamed)))
                )
              )
            )
            (sh-move-to-layer doc (car wItem) (sh-cfg 'LAYER_CEILING))
            (setq cntCeil (1+ cntCeil) sortedObjs (cons (car wItem) sortedObjs))
          )
        )
      )

      ;; ---- Center justification at end ----
      (if (sh-cfg 'CENTER_ALL_TEXT_AT_END)
        (foreach o (if (sh-cfg 'CENTER_ONLY_SORTED_TEXT) sortedObjs processedObjs)
          (if (not (vlax-erased-p o)) (sh-center-text o))
        )
      )
    )
  )

  ;; Restore locked layers
  (foreach lName lockedLays
    (setq layObj (vl-catch-all-apply 'vla-Item (list layers lName)))
    (if (and layObj (not (vl-catch-all-error-p layObj)))
      (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
    )
  )

  (vla-EndUndoMark doc)

  (princ
    (strcat
      "\n================ CleanText Summary ================\n"
      "Scanned: " (itoa cntScanned)
      " | Ceiling: " (itoa cntCeil)
      " | Rooms: " (itoa cntRoom)
      " | Rooms2: " (itoa cntRoom2)
      " | Dims: " (itoa cntDim)
      " | Small: " (itoa cntSmall) "\n"
      "Renamed: " (itoa cntRenamed)
      " | Joined: " (itoa cntJoined) "\n"
      "===================================================\n"
    )
  )
  (princ)
)
