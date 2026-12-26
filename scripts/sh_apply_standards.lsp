;;; ==========================================================================
;;; scripts/sh_apply_standards.lsp  (Hosted on GitHub)
;;; Applies per-layer size, font/style, leading (MTEXT), underline removal,
;;; and common horizontal/vertical scale % in one pass.
;;; Reads overrides from Settings tab (*SH-PANEL-OPTS*) + layout config.
;;; Entry point: (sh-apply-standards-run)  |  Command: APPLYSTANDARDS
;;; ==========================================================================
(vl-load-com)

(defun shs--default-standards ( )
  (list
    ;; (key layerName size fontName fontStyle leading underline)
    (list 'rooms      "Room Names"     10.0 "Garamond" "Regular" 10.0 nil)
    (list 'rooms2     "Room Names 2"    8.0 "Garamond" "Regular"  8.0 nil)
    (list 'dimensions "Dimensions"      8.0 "Garamond" "Regular"  nil nil)
    (list 'ceiling    "Ceiling Height"  6.0 "Garamond" "Regular"  nil nil)
    (list 'small      "Small"           5.0 "Garamond" "Regular"  nil nil)
  )
)

(defun shs--default-common ( )
  (list
    (cons 'horizontalScale 100.0)
    (cons 'verticalScale   100.0)
  )
)

(defun shs--opt-str (k def / v)
  (if (and (boundp '*SH-PANEL-OPTS*) (assoc k *SH-PANEL-OPTS*))
    (progn
      (setq v (vl-string-trim " " (cdr (assoc k *SH-PANEL-OPTS*))))
      (if (> (strlen v) 0) v def)
    )
    def
  )
)

(defun shs--opt-num (k def / raw n)
  (if (and (boundp '*SH-PANEL-OPTS*) (assoc k *SH-PANEL-OPTS*))
    (progn
      (setq raw (cdr (assoc k *SH-PANEL-OPTS*))
            n   (distof raw 2))
      (if (and (numberp n) (> n 0.0)) n def)
    )
    def
  )
)

(defun shs--opt-bool (k def)
  (if (and (boundp '*SH-PANEL-OPTS*) (assoc k *SH-PANEL-OPTS*))
    (= (cdr (assoc k *SH-PANEL-OPTS*)) "1")
    def
  )
)

(defun shs--rx-replace (pattern str repl / rx res)
  (setq rx (vlax-create-object "VBScript.RegExp"))
  (vlax-put rx 'Pattern pattern)
  (vlax-put rx 'IgnoreCase :vlax-true)
  (vlax-put rx 'Global :vlax-true)
  (setq res (vlax-invoke rx 'Replace str repl))
  (vlax-release-object rx)
  res
)

(defun shs--ensure-style (doc styleName fontName fontStyle hScale / styles st isBold isItalic wf)
  (setq styles (vla-get-TextStyles doc))
  (if (vl-catch-all-error-p (setq st (vl-catch-all-apply 'vla-Item (list styles styleName))))
    (setq st (vla-Add styles styleName))
  )
  (if (and st (not (vl-catch-all-error-p st)))
    (progn
      (if (and fontName (> (strlen fontName) 0))
        (progn
          (setq isBold   (if (wcmatch (strcase (if fontStyle fontStyle "")) "*BOLD*") :vlax-true :vlax-false)
                isItalic (if (wcmatch (strcase (if fontStyle fontStyle "")) "*ITALIC*") :vlax-true :vlax-false))
          (vl-catch-all-apply 'vla-SetFont (list st fontName isBold isItalic 0 34))
        )
      )
      (if (and (numberp hScale) (> hScale 0.0))
        (progn
          (setq wf (/ hScale 100.0))
          (vl-catch-all-apply 'vla-put-Width (list st wf))
        )
      )
      (vl-catch-all-apply 'vla-put-Height (list st 0.0))
      styleName
    )
    nil
  )
)

;; Toggle or strip underline on TEXT (%%u) or MTEXT (\L ... \l)
(defun shs--apply-underline (obj isMtext doUl / raw clean newStr)
  (setq raw (vla-get-TextString obj))
  (if isMtext
    (progn
      (setq clean (shs--rx-replace "\\\\[Ll]" raw ""))
      (setq newStr (if doUl (strcat "{\\L" clean "}") clean))
    )
    (progn
      (setq clean (shs--rx-replace "%%[Uu]" raw ""))
      (setq newStr (if doUl (strcat "%%u" clean) clean))
    )
  )
  (if (/= newStr raw)
    (vl-catch-all-apply 'vla-put-TextString (list obj newStr))
  )
)

;; ======================= MAIN ENTRY POINT =======================
(defun sh-apply-standards-run ( / doc layers lockedLays lay baseList stdList commonCfg
                                  hScale vScale vMult removeUl styleMap item key layName
                                  sz fName fStyle lead ul stName szKey
                                  ss i n ent obj oName isMtext layKey std
                                  cntApplied cntScaled cntFailed counts)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        layers (vla-get-Layers doc))

  (setq baseList  (if (and (boundp '*SH-TEXT-STANDARDS*) *SH-TEXT-STANDARDS*)
                    *SH-TEXT-STANDARDS*
                    (shs--default-standards))
        commonCfg (if (and (boundp '*SH-TEXT-COMMON*) *SH-TEXT-COMMON*)
                    *SH-TEXT-COMMON*
                    (shs--default-common)))

  (setq removeUl (shs--opt-bool 'stdRemoveUl T))

  ;; Merge Settings tab overrides (font, style, sizes, remove underline) into standards list
  (setq stdList '())
  (foreach item baseList
    (setq key    (nth 0 item)
          szKey  (cond
                   ((= key 'rooms)      'stdSizeRooms)
                   ((= key 'rooms2)     'stdSizeRooms2)
                   ((= key 'dimensions) 'stdSizeDims)
                   ((= key 'ceiling)    'stdSizeCeil)
                   ((= key 'small)      'stdSizeSmall)
                   (T                   nil))
          sz     (if szKey (shs--opt-num szKey (nth 2 item)) (nth 2 item))
          fName  (shs--opt-str 'stdFontName  (nth 3 item))
          fStyle (shs--opt-str 'stdFontStyle (nth 4 item))
          ul     (if removeUl nil (nth 6 item)))
    (setq stdList (append stdList (list (list key (nth 1 item) sz fName fStyle (nth 5 item) ul))))
  )

  (setq hScale (cdr (assoc 'horizontalScale commonCfg))
        vScale (cdr (assoc 'verticalScale commonCfg)))
  (setq vMult (if (and (numberp vScale) (> vScale 0.0)) (/ vScale 100.0) 1.0))

  (vla-StartUndoMark doc)

  ;; Unlock all layers temporarily
  (setq lockedLays '())
  (vlax-for lay layers
    (if (= (vla-get-Lock lay) :vlax-true)
      (progn
        (setq lockedLays (cons (vla-get-Name lay) lockedLays))
        (vl-catch-all-apply 'vla-put-Lock (list lay :vlax-false))
      )
    )
  )

  ;; Pre-build TextStyles and layer lookup map
  (setq styleMap '() counts '())
  (foreach item stdList
    (setq key     (nth 0 item)
          layName (nth 1 item)
          sz      (nth 2 item)
          fName   (nth 3 item)
          fStyle  (nth 4 item)
          lead    (nth 5 item)
          ul      (nth 6 item)
          stName  (strcat "SH_STD_" (strcase (vl-symbol-name key))))
    (shs--ensure-style doc stName fName fStyle hScale)
    (setq styleMap (cons (cons (strcase layName) (list item stName)) styleMap))
    (setq counts   (cons (cons key 0) counts))
  )

  (setq cntApplied 0 cntScaled 0 cntFailed 0)

  ;; Single pass over all TEXT and MTEXT
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
  (if (null ss)
    (princ "\n[ApplyStandards] No TEXT or MTEXT objects found.")
    (progn
      (setq n (sslength ss) i 0)
      (while (< i n)
        (setq ent     (ssname ss i)
              obj     (vlax-ename->vla-object ent)
              oName   (vla-get-ObjectName obj)
              isMtext (= oName "AcDbMText")
              layKey  (strcase (vla-get-Layer obj))
              std     (cdr (assoc layKey styleMap))
              i       (1+ i))

        (if (vl-catch-all-error-p
              (vl-catch-all-apply
                '(lambda ()
                   (if std
                     (progn
                       (setq item   (car std)
                             stName (cadr std)
                             key    (nth 0 item)
                             sz     (nth 2 item)
                             lead   (nth 5 item)
                             ul     (nth 6 item))

                       (vla-put-StyleName obj stName)

                       (if (and (numberp sz) (> sz 0.0))
                         (vla-put-Height obj (* sz vMult))
                       )

                       (if (and isMtext (numberp lead) (> lead 0.0))
                         (progn
                           (vla-put-LineSpacingStyle obj acLineSpacingStyleExactly)
                           (vla-put-LineSpacingDistance obj lead)
                         )
                       )

                       (shs--apply-underline obj isMtext ul)

                       (setq cntApplied (1+ cntApplied)
                             counts (subst (cons key (1+ (cdr (assoc key counts))))
                                           (assoc key counts)
                                           counts))
                     )
                   )

                   ;; If Remove Underline is checked, also strip underline from any other text
                   (if (and (not std) removeUl)
                     (shs--apply-underline obj isMtext nil)
                   )

                   (if (and (numberp hScale) (> hScale 0.0))
                     (progn
                       (if (not isMtext)
                         (vla-put-ScaleFactor obj (/ hScale 100.0))
                       )
                       (setq cntScaled (1+ cntScaled))
                     )
                   )
                 )
              )
            )
          (setq cntFailed (1+ cntFailed))
        )
      )
    )
  )

  ;; Restore locked layers
  (foreach lName lockedLays
    (setq lay (vl-catch-all-apply 'vla-Item (list layers lName)))
    (if (and lay (not (vl-catch-all-error-p lay)))
      (vl-catch-all-apply 'vla-put-Lock (list lay :vlax-true))
    )
  )

  (vla-Regen doc acAllViewports)
  (vla-EndUndoMark doc)

  ;; Summary report
  (princ "\n================ Apply Standards Summary ================")
  (foreach item stdList
    (setq key (nth 0 item))
    (princ (strcat "\n" (nth 1 item) ": " (itoa (cdr (assoc key counts)))
                   " text(s) (" (rtos (nth 2 item) 2 1) ", " (nth 3 item) " " (nth 4 item)
                   ", UL " (if (nth 6 item) "on" "off") ")"))
  )
  (princ (strcat "\nTotal styled: " (itoa cntApplied)
                 " | Scaled: " (itoa cntScaled)
                 (if (> cntFailed 0) (strcat " | Failed: " (itoa cntFailed)) "")
                 "\n=========================================================\n"))
  (princ)
)

(defun c:APPLYSTANDARDS () (sh-apply-standards-run) (princ))
