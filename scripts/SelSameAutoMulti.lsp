;;; ==========================================================================
;;; scripts/SelSameAutoMulti.lsp  (Hosted on GitHub)
;;; Selects matching TEXT/MTEXT by content, or graphic objects by Width & Height.
;;; Entry point: (SelSameAutoMulti-run)  |  Command: SelSameAutoMulti
;;; ==========================================================================
(vl-load-com)

(defun SelSameAutoMulti-run (/ ent obj typ txt ss i e o match ans minp maxp w h omin omax ow oh)
  (while (setq ent (car (entsel "\nSelect object <Enter to Exit>: ")))
    (setq obj   (vlax-ename->vla-object ent)
          typ   (vla-get-ObjectName obj)
          match (ssadd))

    ;; ---------------- TEXT / MTEXT ----------------
    (if (member typ '("AcDbText" "AcDbMText"))
      (progn
        (setq txt (vla-get-TextString obj)
              ss  (ssget "_X" '((0 . "TEXT,MTEXT"))))
        (if ss
          (progn
            (setq i 0)
            (while (< i (sslength ss))
              (setq e (ssname ss i)
                    o (vlax-ename->vla-object e))
              (if (= (vla-get-TextString o) txt)
                (setq match (ssadd e match))
              )
              (setq i (1+ i))
            )
          )
        )
        (princ (strcat "\nFound " (itoa (sslength match)) " matching text object(s)."))
      )

      ;; ---------------- GRAPHIC OBJECTS ----------------
      (progn
        (if (not (vl-catch-all-error-p
                   (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'minp 'maxp))))
          (progn
            (setq minp (vlax-safearray->list minp)
                  maxp (vlax-safearray->list maxp)
                  w    (- (car maxp) (car minp))
                  h    (- (cadr maxp) (cadr minp))
                  ss   (ssget "_X"))
            (if ss
              (progn
                (setq i 0)
                (while (< i (sslength ss))
                  (setq e (ssname ss i)
                        o (vlax-ename->vla-object e))
                  (if (not (vl-catch-all-error-p
                             (vl-catch-all-apply 'vla-GetBoundingBox (list o 'omin 'omax))))
                    (progn
                      (setq omin (vlax-safearray->list omin)
                            omax (vlax-safearray->list omax)
                            ow   (- (car omax) (car omin))
                            oh   (- (cadr omax) (cadr omin)))
                      (if (and (equal ow w 0.0001) (equal oh h 0.0001))
                        (setq match (ssadd e match))
                      )
                    )
                  )
                  (setq i (1+ i))
                )
              )
            )
            (princ (strcat "\nFound " (itoa (sslength match)) " object(s) with same Width & Height."))
          )
          (princ "\nCould not read bounding box of selected object.")
        )
      )
    )

    ;; Select found objects and prompt to erase
    (if (> (sslength match) 0)
      (progn
        (sssetfirst nil match)
        (initget "Yes No")
        (setq ans (getkword "\nErase selected objects? [Yes/No] <No>: "))
        (if (= ans "Yes")
          (command "_.ERASE" match "")
        )
      )
    )
  )

  (princ "\nFinished.")
  (princ)
)

;; Standalone command
(defun c:SelSameAutoMulti () (SelSameAutoMulti-run) (princ))
