;;; ==========================================================================
;;; scripts/sh_flatten_layers.lsp  (Hosted on GitHub)
;;; Flattens all layers to "0" while preserving exact visual appearance
;;; (copies ByLayer Color, Linetype, and Lineweight onto each object first).
;;; Entry point: (sh-flatten-layers-run)  |  Command: FLATTENLAYERS
;;; ==========================================================================
(vl-load-com)

(defun shf--bake-and-move (doc obj targetLay / origLayName layObj col tc lt lw)
  (setq origLayName (vla-get-Layer obj))
  (if (/= (strcase origLayName) (strcase targetLay))
    (progn
      (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) origLayName)))
      (if (and layObj (not (vl-catch-all-error-p layObj)))
        (progn
          ;; 1. Preserve Color (handles both ACI and RGB TrueColor)
          (setq col (vl-catch-all-apply 'vla-get-Color (list obj)))
          (if (and (numberp col) (= col 256)) ; 256 = acByLayer
            (progn
              (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
              (if (and tc (not (vl-catch-all-error-p tc)))
                (vl-catch-all-apply 'vla-put-TrueColor (list obj tc))
              )
            )
          )

          ;; 2. Preserve Linetype
          (setq lt (vl-catch-all-apply 'vla-get-Linetype (list obj)))
          (if (and (eq (type lt) 'STR) (= (strcase lt) "BYLAYER"))
            (vl-catch-all-apply 'vla-put-Linetype (list obj (vla-get-Linetype layObj)))
          )

          ;; 3. Preserve Lineweight (-1 = acLnWtByLayer)
          (setq lw (vl-catch-all-apply 'vla-get-Lineweight (list obj)))
          (if (and (numberp lw) (= lw -1))
            (vl-catch-all-apply 'vla-put-Lineweight (list obj (vla-get-Lineweight layObj)))
          )
        )
      )

      ;; 4. Move to target layer
      (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Layer (list obj targetLay))))
    )
    nil
  )
)

(defun sh-flatten-layers-run ( / doc layers targetLay lockedLays blk cntMoved cntPurged lay)
  (setq doc       (vla-get-ActiveDocument (vlax-get-acad-object))
        layers    (vla-get-Layers doc)
        targetLay "0"
        cntMoved  0
        cntPurged 0)

  (vla-StartUndoMark doc)

  ;; Unlock all layers temporarily so locked objects can be moved
  (setq lockedLays '())
  (vlax-for lay layers
    (if (= (vla-get-Lock lay) :vlax-true)
      (progn
        (setq lockedLays (cons (vla-get-Name lay) lockedLays))
        (vl-catch-all-apply 'vla-put-Lock (list lay :vlax-false))
      )
    )
  )

  ;; Set current layer to "0" so old active layer can be purged
  (setvar "CLAYER" targetLay)

  ;; Process ModelSpace, PaperSpace, and all non-Xref Block definitions
  (vlax-for blk (vla-get-Blocks doc)
    (if (= (vla-get-IsXref blk) :vlax-false)
      (vlax-for obj blk
        (if (shf--bake-and-move doc obj targetLay)
          (setq cntMoved (1+ cntMoved))
        )
      )
    )
  )

  ;; Delete now-empty layers (skipping "0" and "Defpoints")
  (vlax-for lay layers
    (if (and (/= (strcase (vla-get-Name lay)) "0")
             (/= (strcase (vla-get-Name lay)) "DEFPOINTS"))
      (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Delete (list lay))))
        (setq cntPurged (1+ cntPurged))
      )
    )
  )

  ;; Restore lock state on any remaining layers that could not be deleted (e.g. Xref layers)
  (foreach lName lockedLays
    (setq lay (vl-catch-all-apply 'vla-Item (list layers lName)))
    (if (and lay (not (vl-catch-all-error-p lay)))
      (vl-catch-all-apply 'vla-put-Lock (list lay :vlax-true))
    )
  )

  (vla-Regen doc acAllViewports)
  (vla-EndUndoMark doc)

  (princ
    (strcat
      "\n================ Flatten Layers Summary ================\n"
      "Objects moved to layer \"" targetLay "\": " (itoa cntMoved) "\n"
      "Empty layers removed: " (itoa cntPurged) "\n"
      "========================================================\n"
    )
  )
  (princ)
)

;; Optional standalone command
(defun c:FLATTENLAYERS () (sh-flatten-layers-run) (princ))
