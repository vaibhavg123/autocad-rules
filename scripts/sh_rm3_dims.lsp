;;; ==========================================================================
;;; scripts/sh_rm3_dims.lsp  (Hosted on GitHub)
;;; 3-Point Room Dimension Placer (5" text, 17'-4" format)
;;; Entry point: (sh-rm3-run)  |  Command: RM3
;;; ==========================================================================

(defun RM3:FmtDim (val / raw qPos ftPart inPart)
  (if (member (getvar "LUNITS") '(3 4))
    (progn
      ;; AutoCAD (rtos val 4 0) already returns e.g. 17'-4" or 17'4"
      (setq raw (vl-string-subst "" "--" (rtos val 4 0))
            qPos (vl-string-search "'" raw))
      (if qPos
        (progn
          (setq ftPart (substr raw 1 (+ 1 qPos))
                inPart (substr raw (+ 2 qPos)))
          ;; Remove leading "-" if already present so we never get "--"
          (if (and (> (strlen inPart) 0) (= (substr inPart 1 1) "-"))
            (setq inPart (substr inPart 2))
          )
          (strcat ftPart "-" inPart)
        )
        raw
      )
    )
    (rtos val 2 2)
  )
)

(defun RM3:EnsureLayer (layName / )
  (if (not (tblsearch "LAYER" layName))
    (command "_.-LAYER" "_Make" layName "")
    (setvar "CLAYER" layName)
  )
)

(defun sh-rm3-run ( / p1 p2 p3 xs ys dx dy txtPt hStr vStr labelStr oldOs oldLay dimLay loopActive)
  (setq oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        dimLay     (if (and (boundp '*SH-CFG*) (assoc 'LAYER_DIMS *SH-CFG*))
                     (cdr (assoc 'LAYER_DIMS *SH-CFG*))
                     "dimensions")
        loopActive T)

  (RM3:EnsureLayer dimLay)

  (while loopActive
    (setvar "OSMODE" 35) ; Endpoint (1) + Midpoint (2) + Intersection (32)
    (princ "\n[Enter/Esc to stop] ")
    (setq p1 (getpoint "\n1st corner: "))
    (if (not p1)
      (setq loopActive nil)
      (progn
        (setq p2 (getpoint p1 "\n2nd corner: "))
        (if (not p2)
          (setq loopActive nil)
          (progn
            (setq p3 (getpoint p2 "\n3rd corner: "))
            (if (not p3)
              (setq loopActive nil)
              (progn
                (setq xs (list (car p1) (car p2) (car p3))
                      ys (list (cadr p1) (cadr p2) (cadr p3))
                      dx (- (apply 'max xs) (apply 'min xs))
                      dy (- (apply 'max ys) (apply 'min ys))
                      txtPt (list (/ (apply '+ xs) 3.0)
                                  (/ (apply '+ ys) 3.0)
                                  0.0)
                      hStr (RM3:FmtDim dx)
                      vStr (RM3:FmtDim dy)
                      labelStr (strcat hStr "x " vStr))
                (setvar "OSMODE" 0) ; avoid snapping the text center point
                (command "_.TEXT" "_J" "_MC" txtPt 5.0 "0" labelStr)
                (princ (strcat "\nPlaced on [" dimLay "]: " labelStr))
              )
            )
          )
        )
      )
    )
  )

  (setvar "CLAYER" oldLay)
  (setvar "OSMODE" oldOs)
  (princ "\nRM3 finished. Restored previous layer and OSNAP.")
  (princ)
)

;; Standalone command
(defun c:RM3 () (sh-rm3-run) (princ))
(princ "\nLoaded RM3 (5\" text, 17'-4\" format). Type RM3 to start.")
(princ)
