(defun c:SelSameAutoMulti (/ ent obj typ txt ss i e o match ans minp maxp w h omin omax ow oh)

  (vl-load-com)

  (while (setq ent (car (entsel "\nSelect object <Enter to Exit>: ")))

    (setq obj (vlax-ename->vla-object ent))
    (setq typ (vla-get-ObjectName obj))
    (setq match (ssadd))

    ;; ---------------- TEXT / MTEXT ----------------
    (if (member typ '("AcDbText" "AcDbMText"))

      (progn

        (setq txt (vla-get-TextString obj))
        (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))

        (if ss
          (progn
            (setq i 0)

            (while (< i (sslength ss))

              (setq e (ssname ss i))
              (setq o (vlax-ename->vla-object e))

              (if (= (vla-get-TextString o) txt)
                (setq match (ssadd e match))
              )

              (setq i (1+ i))
            )
          )
        )

        (princ
          (strcat
            "\nFound "
            (itoa (sslength match))
            " matching text object(s)."
          )
        )
      )


      ;; ---------------- GRAPHIC OBJECTS ----------------
      (progn

        ;; Get selected object's size
        (vla-GetBoundingBox obj 'minp 'maxp)

        (setq minp (vlax-safearray->list minp))
        (setq maxp (vlax-safearray->list maxp))

        (setq w (- (car maxp) (car minp)))
        (setq h (- (cadr maxp) (cadr minp)))

        ;; All objects
        (setq ss (ssget "_X"))

        (if ss
          (progn

            (setq i 0)

            (while (< i (sslength ss))

              (setq e (ssname ss i))
              (setq o (vlax-ename->vla-object e))

              (if
                (not
                  (vl-catch-all-error-p
                    (vl-catch-all-apply
                      'vla-GetBoundingBox
                      (list o 'omin 'omax)
                    )
                  )
                )

                (progn

                  (setq omin (vlax-safearray->list omin))
                  (setq omax (vlax-safearray->list omax))

                  (setq ow (- (car omax) (car omin)))
                  (setq oh (- (cadr omax) (cadr omin)))

                  (if
                    (and
                      (equal ow w 0.0001)
                      (equal oh h 0.0001)
                    )
                    (setq match (ssadd e match))
                  )
                )
              )

              (setq i (1+ i))
            )
          )
        )

        (princ
          (strcat
            "\nFound "
            (itoa (sslength match))
            " object(s) with same Width & Height."
          )
        )
      )
    )


    ;; Select found objects
    (sssetfirst nil match)


    ;; Erase option
    (initget "Yes No")
    (setq ans (getkword "\nErase selected objects? [Yes/No] <No>: "))

    (if (= ans "Yes")
      (command "_.ERASE" match "")
    )

  )

  (princ "\nFinished.")
  (princ)
)
