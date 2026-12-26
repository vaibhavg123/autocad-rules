;;; ==========================================================================
;;; scripts/sh_align_vertical.lsp  (Hosted on GitHub)
;;; AutoCAD Visual LISP port of align_vertical.jsx
;;; Finds nearest Dimensions & Ceiling Height for each Room Name,
;;; optionally rotates non-horizontal text 90 deg, centers & stacks vertically.
;;; Entry point: (sh-align-vertical-run)  |  Command: ALIGNVERTICAL
;;; ==========================================================================
(vl-load-com)

;; ---- Panel option helpers (fall back to defaults if run standalone) ----
(defun shav--opt-num (key def / raw n)
  (if (and (boundp '*SH-PANEL-OPTS*) (assoc key *SH-PANEL-OPTS*))
    (progn
      (setq raw (cdr (assoc key *SH-PANEL-OPTS*))
            n   (distof raw 2))
      (if (numberp n) n def)
    )
    def
  )
)

(defun shav--opt-bool (key def)
  (if (and (boundp '*SH-PANEL-OPTS*) (assoc key *SH-PANEL-OPTS*))
    (= (cdr (assoc key *SH-PANEL-OPTS*)) "1")
    def
  )
)

;; ---- Geometry & rotation helpers ----
;; Returns (left bottom right top cx cy) or nil
(defun shav--bbox (obj / minPt maxPt p1 p2 l b r t1)
  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'minPt 'maxPt))))
    (progn
      (setq p1 (vlax-safearray->list minPt)
            p2 (vlax-safearray->list maxPt)
            l  (car p1)  b  (cadr p1)
            r  (car p2)  t1 (cadr p2))
      (if (or (> (- r l) 0.0) (> (- t1 b) 0.0))
        (list l b r t1 (/ (+ l r) 2.0) (/ (+ b t1) 2.0))
        nil
      )
    )
    nil
  )
)

(defun shav--is-horizontal (obj / rot deg)
  (setq rot (vl-catch-all-apply 'vla-get-Rotation (list obj)))
  (if (numberp rot)
    (progn
      (setq deg (* (/ rot pi) 180.0))
      (while (< deg 0.0)    (setq deg (+ deg 360.0)))
      (while (>= deg 360.0) (setq deg (- deg 360.0)))
      (or (<= deg 15.0)
          (>= deg 345.0)
          (and (>= deg 165.0) (<= deg 195.0)))
    )
    T
  )
)

(defun shav--rotate-center (obj angleRad / bb ctr)
  (setq bb (shav--bbox obj))
  (if bb
    (progn
      (setq ctr (vlax-3d-point (nth 4 bb) (nth 5 bb) 0.0))
      (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Rotate (list obj ctr angleRad))))
    )
    nil
  )
)

;; Box-to-box gap distance (0 if overlapping). bb = (l b r t cx cy)
(defun shav--gap-dist (a b / gx gy)
  (setq gx (max 0.0 (- (max (nth 0 a) (nth 0 b)) (min (nth 2 a) (nth 2 b))))
        gy (max 0.0 (- (max (nth 1 a) (nth 1 b)) (min (nth 3 a) (nth 3 b)))))
  (sqrt (+ (* gx gx) (* gy gy)))
)

(defun shav--center-dist (a b / dx dy)
  (setq dx (- (nth 4 a) (nth 4 b))
        dy (- (nth 5 a) (nth 5 b)))
  (sqrt (+ (* dx dx) (* dy dy)))
)

(defun shav--move-xy (obj dx dy)
  (if (and (numberp dx) (numberp dy))
    (not (vl-catch-all-error-p
           (vl-catch-all-apply 'vla-Move
             (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0)))))
    nil
  )
)

;; ======================= MAIN ENTRY POINT =======================
(defun sh-align-vertical-run ( / doc layers lockedLays layObj
                                 spacing radius rotEnabled rotCCW rotAngle
                                 roomLays dimLay ceilLay
                                 ss i n ent obj lay bb rooms cands
                                 sets rIdx cItem bestIdx bestD bestCD d cd st
                                 setsAligned itemsMoved roomsRotOnly roomsSkipped
                                 members stackTopY anchorX curBottomY m objM shiftX shiftY nb)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        layers (vla-get-Layers doc))

  ;; Read settings from panel (or defaults)
  (setq spacing    (shav--opt-num  'alignSpacing 0.0)
        radius     (shav--opt-num  'alignRadius  60.0)
        rotCCW     (shav--opt-bool 'alignRotCCW  nil)
        rotEnabled (or (shav--opt-bool 'alignRotate nil) rotCCW))
  (if (<= radius 0.0) (setq radius 60.0))
  (setq rotAngle (if rotCCW (/ pi 2.0) (- (/ pi 2.0))))

  ;; Layer names (respects *SH-CFG* if loaded)
  (setq roomLays (list (strcase (if (and (boundp '*SH-CFG*) (assoc 'LAYER_ROOMS *SH-CFG*))
                                  (cdr (assoc 'LAYER_ROOMS *SH-CFG*)) "Room Names"))
                       (strcase (if (and (boundp '*SH-CFG*) (assoc 'LAYER_ROOMS2 *SH-CFG*))
                                  (cdr (assoc 'LAYER_ROOMS2 *SH-CFG*)) "Room Names 2")))
        dimLay   (strcase (if (and (boundp '*SH-CFG*) (assoc 'LAYER_DIMS *SH-CFG*))
                            (cdr (assoc 'LAYER_DIMS *SH-CFG*)) "Dimensions"))
        ceilLay  (strcase (if (and (boundp '*SH-CFG*) (assoc 'LAYER_CEILING *SH-CFG*))
                            (cdr (assoc 'LAYER_CEILING *SH-CFG*)) "Ceiling Height")))

  (vla-StartUndoMark doc)

  ;; Unlock all layers temporarily
  (setq lockedLays '())
  (vlax-for layObj layers
    (if (= (vla-get-Lock layObj) :vlax-true)
      (progn
        (setq lockedLays (cons (vla-get-Name layObj) lockedLays))
        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
      )
    )
  )

  ;; Collect TEXT & MTEXT on Room, Dimensions, and Ceiling layers
  ;; Item format: (list obj kind bb)
  (setq rooms '() cands '())
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
  (if ss
    (progn
      (setq n (sslength ss) i 0)
      (while (< i n)
        (setq ent (ssname ss i)
              obj (vlax-ename->vla-object ent)
              lay (strcase (vla-get-Layer obj))
              i   (1+ i))
        (cond
          ((member lay roomLays)
           (if (setq bb (shav--bbox obj))
             (setq rooms (cons (list obj 'room bb) rooms))
           ))
          ((= lay dimLay)
           (if (setq bb (shav--bbox obj))
             (setq cands (cons (list obj 'dim bb) cands))
           ))
          ((= lay ceilLay)
           (if (setq bb (shav--bbox obj))
             (setq cands (cons (list obj 'ceil bb) cands))
           ))
        )
      )
    )
  )

  (if (null rooms)
    (princ "\n[AlignVertical] No items found on Room Names / Room Names 2 layers - skipped.")
    (progn
      ;; Prepare one slot per room: (list idx roomItem dimItem dimD ceilItem ceilD)
      (setq sets '() rIdx 0)
      (foreach rItem rooms
        (setq sets (cons (list rIdx rItem nil 0.0 nil 0.0) sets)
              rIdx (1+ rIdx))
      )
      (setq sets (reverse sets))

      ;; Assign each candidate to its nearest room within radius
      (foreach cItem cands
        (setq bestIdx nil bestD 0.0 bestCD 0.0 rIdx 0)
        (foreach rItem rooms
          (setq d (shav--gap-dist (caddr cItem) (caddr rItem)))
          (if (<= d radius)
            (progn
              (setq cd (shav--center-dist (caddr cItem) (caddr rItem)))
              (if (or (null bestIdx) (< d bestD) (and (= d bestD) (< cd bestCD)))
                (setq bestIdx rIdx bestD d bestCD cd)
              )
            )
          )
          (setq rIdx (1+ rIdx))
        )
        (if bestIdx
          (progn
            (setq st (nth bestIdx sets))
            (if (= (cadr cItem) 'dim)
              (if (or (null (nth 2 st)) (< bestD (nth 3 st)))
                (setq sets (subst (list (nth 0 st) (nth 1 st) cItem bestD (nth 4 st) (nth 5 st)) st sets))
              )
              (if (or (null (nth 4 st)) (< bestD (nth 5 st)))
                (setq sets (subst (list (nth 0 st) (nth 1 st) (nth 2 st) (nth 3 st) cItem bestD) st sets))
              )
            )
          )
        )
      )

      ;; Align each set
      (setq setsAligned 0 itemsMoved 0 roomsRotOnly 0 roomsSkipped 0)
      (foreach st sets
        (setq members (list (nth 1 st)))
        (if (nth 2 st) (setq members (append members (list (nth 2 st)))))
        (if (nth 4 st) (setq members (append members (list (nth 4 st)))))

        (if (< (length members) 2)
          ;; Standalone Room Name
          (if (and rotEnabled (not (shav--is-horizontal (car (nth 1 st)))))
            (if (shav--rotate-center (car (nth 1 st)) rotAngle)
              (setq roomsRotOnly (1+ roomsRotOnly))
              (setq roomsSkipped (1+ roomsSkipped))
            )
            (setq roomsSkipped (1+ roomsSkipped))
          )

          ;; Multi-item set: Room > Dimensions > Ceiling Height
          (progn
            ;; 1. Rotate non-horizontal items first if enabled
            (if rotEnabled
              (foreach m members
                (if (not (shav--is-horizontal (car m)))
                  (shav--rotate-center (car m) rotAngle)
                )
              )
            )

            ;; 2. Refresh bounds after rotation
            (setq stackTopY nil anchorX (nth 4 (caddr (car members))) i 0)
            (foreach m members
              (setq bb (shav--bbox (car m)))
              (if bb
                (progn
                  (if (or (null stackTopY) (> (nth 3 bb) stackTopY)) (setq stackTopY (nth 3 bb)))
                  (if (= i 0) (setq anchorX (nth 4 bb)))
                )
              )
              (setq i (1+ i))
            )
            (if (null stackTopY) (setq stackTopY (nth 3 (caddr (car members)))))

            ;; 3. Center-align horizontally and stack vertically
            (setq curBottomY nil i 0)
            (foreach m members
              (setq objM (car m)
                    bb   (shav--bbox objM))
              (if bb
                (progn
                  (setq shiftX (- anchorX (nth 4 bb))
                        shiftY (if (= i 0)
                                 (- stackTopY (nth 3 bb))
                                 (- (- curBottomY spacing) (nth 3 bb))))
                  (if (shav--move-xy objM shiftX shiftY)
                    (setq itemsMoved (1+ itemsMoved))
                  )
                  (setq nb (shav--bbox objM)
                        curBottomY (if nb (nth 1 nb) (nth 1 bb)))
                )
              )
              (setq i (1+ i))
            )
            (setq setsAligned (1+ setsAligned))
          )
        )
      )

      (princ
        (strcat
          "\n================ Align Vertical Summary ================\n"
          "Aligned sets : " (itoa setsAligned) " (" (itoa itemsMoved) " objects)\n"
          "Rotated only : " (itoa roomsRotOnly) " | Skipped: " (itoa roomsSkipped) "\n"
          "Spacing      : " (rtos spacing 2 2) " | Radius: " (rtos radius 2 2)
          " | Rotate: " (if rotEnabled (if rotCCW "CCW 90" "CW 90") "Off") "\n"
          "========================================================\n"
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

  (vla-Regen doc acAllViewports)
  (vla-EndUndoMark doc)
  (princ)
)

;; Optional standalone command
(defun c:ALIGNVERTICAL () (sh-align-vertical-run) (princ))
