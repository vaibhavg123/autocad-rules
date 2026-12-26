;;; ==========================================================================
;;; scripts/sh_move_block.lsp  (Hosted on GitHub)
;;; Moves blocks by name to target layers and explodes them so Illustrator
;;; DXF import preserves the target layers (TOILET, Sink, etc.).
;;; Entry point: (sh-text-step2-run)  |  Command: MOVEBLOCKS
;;; ==========================================================================
(vl-load-com)

;; Default block-to-layer rules (used if *SH-BLOCK-MAP* is not set in layout config)
(defun shmb--default-map ( )
  '(
    ("TOILET1" . "TOILET")
    ("SINKOVL" . "Sink")
  )
)

(defun shmb--ensure-layer (doc layName / layers lay)
  (setq layers (vla-get-Layers doc))
  (if (vl-catch-all-error-p (setq lay (vl-catch-all-apply 'vla-Item (list layers layName))))
    (setq lay (vla-Add layers layName))
  )
  (if (and lay (not (vl-catch-all-error-p lay)))
    (vl-catch-all-apply 'vla-put-Lock (list lay :vlax-false))
  )
)

(defun shmb--block-name (obj / nm)
  (if (vlax-property-available-p obj 'EffectiveName)
    (setq nm (vl-catch-all-apply 'vla-get-EffectiveName (list obj)))
    (setq nm (vl-catch-all-apply 'vla-get-Name (list obj)))
  )
  (if (and nm (not (vl-catch-all-error-p nm)))
    (strcase nm)
    ""
  )
)

;; Main entry point (matches panel_manifest.lsp)
(defun sh-text-step2-run ( / doc layers lockedLays layObj rawMap blkMap pair
                             ss i n ent obj bName targetLay exploded subObj
                             cntScanned cntMoved cntExploded cntFailed)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        layers (vla-get-Layers doc))

  (setq rawMap (if (and (boundp '*SH-BLOCK-MAP*) *SH-BLOCK-MAP*)
                 *SH-BLOCK-MAP*
                 (shmb--default-map)))

  ;; Build uppercase lookup table
  (setq blkMap '())
  (foreach pair rawMap
    (setq blkMap (cons (cons (strcase (car pair)) (cdr pair)) blkMap))
  )

  (vla-StartUndoMark doc)

  ;; Temporarily unlock all layers
  (setq lockedLays '())
  (vlax-for layObj layers
    (if (= (vla-get-Lock layObj) :vlax-true)
      (progn
        (setq lockedLays (cons (vla-get-Name layObj) lockedLays))
        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
      )
    )
  )

  (setq cntScanned 0 cntMoved 0 cntExploded 0 cntFailed 0)

  (setq ss (ssget "_X" '((0 . "INSERT"))))
  (if (null ss)
    (princ "\n[MoveBlock] No blocks found in drawing.")
    (progn
      (setq n (sslength ss) i 0)
      (while (< i n)
        (setq ent        (ssname ss i)
              obj        (vlax-ename->vla-object ent)
              bName      (shmb--block-name obj)
              targetLay  (cdr (assoc bName blkMap))
              cntScanned (1+ cntScanned)
              i          (1+ i))

        (if targetLay
          (progn
            (shmb--ensure-layer doc targetLay)
            ;; Explode block so actual geometry lives on targetLay for Illustrator DXF import
            (setq exploded (vl-catch-all-apply 'vlax-invoke (list obj 'Explode)))
            (if (and exploded (not (vl-catch-all-error-p exploded)))
              (progn
                (foreach subObj exploded
                  (vl-catch-all-apply 'vla-put-Layer (list subObj targetLay))
                )
                (vl-catch-all-apply 'vla-Delete (list obj))
                (setq cntMoved (1+ cntMoved)
                      cntExploded (1+ cntExploded))
              )
              ;; Fallback: if block cannot be exploded, move the block reference itself
              (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Layer (list obj targetLay)))
                (setq cntFailed (1+ cntFailed))
                (setq cntMoved (1+ cntMoved))
              )
            )
          )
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
      "\n================ Move Block Summary ================\n"
      "Blocks scanned: " (itoa cntScanned)
      " | Moved: " (itoa cntMoved)
      " (Exploded for DXF: " (itoa cntExploded) ")"
      (if (> cntFailed 0) (strcat " | Failed: " (itoa cntFailed)) "") "\n"
      "====================================================\n"
    )
  )
  (princ)
)

;; Optional standalone command
(defun c:MOVEBLOCKS () (sh-text-step2-run) (princ))
