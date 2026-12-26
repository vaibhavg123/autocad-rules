;;; ============================================================================
;;; scripts/sh_xkeep.lsp  (Hosted on GitHub)
;;; Explode XCLIPped block(s) and keep ONLY the part inside the clip boundary.
;;; Entry point: (sh-xkeep-run)  |  Command: XKEEP
;;; ============================================================================

(vl-load-com)

;;; ---------------------------------------------------------------- helpers --

(defun xk:valid-p (e / r)
  (and e
       (not (vl-catch-all-error-p
              (setq r (vl-catch-all-apply 'entget (list e)))))
       r
       T))

(defun xk:type (e) (cdr (assoc 0 (entget e))))

(defun xk:clipped-p (e / ed xd)
  (and e
       (setq ed (entget e))
       (= (cdr (assoc 0 ed)) "INSERT")
       (setq xd (cdr (assoc 360 ed)))
       (dictsearch xd "ACAD_FILTER")
       T))

(defun xk:poly-p (e)
  (and e (xk:valid-p e) (member (xk:type e) '("LWPOLYLINE" "POLYLINE")) T))

(defun xk:ss->list (ss / i lst)
  (if ss
    (progn
      (setq i (sslength ss))
      (repeat i
        (setq i (1- i))
        (setq lst (cons (ssname ss i) lst)))))
  lst)

;; all enames created after MARK
(defun xk:after (mark / e lst)
  (setq e (entnext mark))
  (while e (setq lst (cons e lst) e (entnext e)))
  lst)

;; vertex list ((x y 0.0) ...) of a polyline
(defun xk:pts (pl / ed pts g e vd)
  (setq ed (entget pl))
  (if (= (cdr (assoc 0 ed)) "LWPOLYLINE")
    (foreach g ed
      (if (= (car g) 10)
        (setq pts (cons (list (cadr g) (caddr g) 0.0) pts))))
    (progn
      (setq e (entnext pl))
      (while (and e (= (xk:type e) "VERTEX"))
        (setq vd  (cdr (assoc 10 (entget e)))
              pts (cons (list (car vd) (cadr vd) 0.0) pts)
              e   (entnext e)))))
  (reverse pts))

;; 2D point in polygon (ray casting)
(defun xk:inside-p (pt pts / n i p q c x y)
  (setq n (length pts) i 0 c nil x (car pt) y (cadr pt))
  (repeat n
    (setq p (nth i pts) q (nth (rem (1+ i) n) pts))
    (if (and (/= (if (> (cadr p) y) 1 0) (if (> (cadr q) y) 1 0))
             (< x (+ (car p)
                     (/ (* (- y (cadr p)) (- (car q) (car p)))
                        (- (cadr q) (cadr p))))))
      (setq c (not c)))
    (setq i (1+ i)))
  c)

;; let a running command finish (Enter to any extra prompt)
(defun xk:finish ( / n)
  (setq n 0)
  (while (and (> (getvar "CMDACTIVE") 0) (< n 6))
    (command "")
    (setq n (1+ n)))
  (if (> (getvar "CMDACTIVE") 0) (command)))

;;; ------------------------------------------------------ LINE: pure geometry --

;; parameters t (0..1) where segment P-Q crosses the polygon edges
(defun xk:seg-ts (p q pts / n i a b rx ry sx sy den ax ay tt u lst)
  (setq n (length pts) i 0
        rx (- (car q) (car p))
        ry (- (cadr q) (cadr p)))
  (repeat n
    (setq a  (nth i pts)
          b  (nth (rem (1+ i) n) pts)
          sx (- (car b) (car a))
          sy (- (cadr b) (cadr a))
          den (- (* rx sy) (* ry sx)))
    (if (> (abs den) 1e-12)
      (progn
        (setq ax (- (car a) (car p))
              ay (- (cadr a) (cadr p))
              tt (/ (- (* ax sy) (* ay sx)) den)
              u  (/ (- (* ax ry) (* ay rx)) den))
        (if (and (> tt 1e-9) (< tt (- 1.0 1e-9)) (>= u -1e-9) (<= u (+ 1.0 1e-9)))
          (setq lst (cons tt lst)))))
    (setq i (1+ i)))
  lst)

;; keep only the parts of LINE E that are inside the polygon
(defun xk:clip-line (e pts / ed p q rx ry rz ts pcs i a b m mp base np nq first pc ed2)
  (setq ed (entget e)
        p  (cdr (assoc 10 ed))
        q  (cdr (assoc 11 ed))
        rx (- (car q) (car p))
        ry (- (cadr q) (cadr p))
        rz (- (caddr q) (caddr p))
        ts (vl-sort (append (list 0.0 1.0) (xk:seg-ts p q pts)) '<)
        i  0)
  (while (< (1+ i) (length ts))
    (setq a (nth i ts) b (nth (1+ i) ts))
    (if (> (- b a) 1e-9)
      (progn
        (setq m  (/ (+ a b) 2.0)
              mp (list (+ (car p) (* m rx)) (+ (cadr p) (* m ry)) 0.0))
        (if (xk:inside-p mp pts) (setq pcs (cons (list a b) pcs)))))
    (setq i (1+ i)))
  (setq pcs (reverse pcs))
  (if (not pcs)
    (entdel e)
    (progn
      (setq base (vl-remove-if '(lambda (g) (member (car g) '(-1 5 330 102 360))) ed))
      (foreach pc pcs
        (setq np (list (+ (car p) (* (car pc)  rx))
                       (+ (cadr p) (* (car pc)  ry))
                       (+ (caddr p) (* (car pc)  rz)))
              nq (list (+ (car p) (* (cadr pc) rx))
                       (+ (cadr p) (* (cadr pc) ry))
                       (+ (caddr p) (* (cadr pc) rz))))
        (if first
          (progn
            (setq ed2 (subst (cons 10 np) (assoc 10 base) base)
                  ed2 (subst (cons 11 nq) (assoc 11 ed2) ed2))
            (entmake ed2))
          (progn
            (setq first T
                  ed2 (subst (cons 10 np) (assoc 10 ed) ed)
                  ed2 (subst (cons 11 nq) (assoc 11 ed2) ed2))
            (entmod ed2)))))))

;;; ---------------------------------------------- other curves: TRIM, 1 object --

;; a point on curve E lying OUTSIDE the polygon (nil if none)
(defun xk:outside-pick (e pl pts / obj plo ir ps prm pt i a b m res)
  (setq obj (vlax-ename->vla-object e)
        plo (vlax-ename->vla-object pl)
        ps  (list (vlax-curve-getStartParam e) (vlax-curve-getEndParam e))
        ir  (vl-catch-all-apply 'vlax-invoke (list obj 'IntersectWith plo 0)))
  (if (and ir (not (vl-catch-all-error-p ir)))
    (while (>= (length ir) 3)
      (setq pt  (list (car ir) (cadr ir) (caddr ir))
            ir  (cdddr ir)
            prm (vl-catch-all-apply 'vlax-curve-getParamAtPoint (list e pt)))
      (if (numberp prm) (setq ps (cons prm ps)))))
  (setq ps (vl-sort ps '<) i 0)
  (while (and (not res) (< (1+ i) (length ps)))
    (setq a (nth i ps) b (nth (1+ i) ps))
    (if (> (- b a) 1e-9)
      (progn
        (setq m  (/ (+ a b) 2.0)
              pt (vl-catch-all-apply 'vlax-curve-getPointAtParam (list e m)))
        (if (and (listp pt) (not (vl-catch-all-error-p pt))
                 (not (xk:inside-p pt pts)))
          (setq res pt))))
    (setq i (1+ i)))
  res)

;; TRIM one object against the boundary polyline ONLY
(defun xk:trim-outside (e pl pts / queue cur pick marker nxt steps)
  (setq queue (list e) steps 0)
  (while (and queue (< steps 300))
    (setq cur   (car queue)
          queue (cdr queue)
          steps (1+ steps))
    (if (and (xk:valid-p cur)
             (member (xk:type cur)
                     '("ARC" "CIRCLE" "LWPOLYLINE" "POLYLINE" "ELLIPSE" "SPLINE")))
      (if (setq pick (xk:outside-pick cur pl pts))
        (progn
          (setq marker (entlast))
          (command "_.TRIM" pl "" (list cur pick) "")
          (xk:finish)
          (setq nxt (entnext marker))
          (while nxt
            (setq queue (cons nxt queue) nxt (entnext nxt)))
          (setq queue (cons cur queue)))))))

;;; ------------------------------------------------------------ main worker --

;; returns (polyline . auto-created-flag) or nil
(defun xk:get-boundary (ent / before pl man)
  (setq before (entlast))
  (command "_.XCLIP" ent "" "_P")
  (xk:finish)
  (setq pl (entlast))
  (if (and pl (not (equal pl before)) (xk:poly-p pl))
    (cons pl T)
    (progn
      (prompt "\n  ! Automatic XCLIP > Polyline failed.")
      (prompt "\n    (Tip: run XCLIP > Polyline yourself first, leave the polyline, then XKEEP.)")
      (setq man (car (entsel "\n  Select the boundary polyline of this block (Enter = skip): ")))
      (if (xk:poly-p man) (cons man nil) nil))))

(defun xk:process (ent depth / bnd pl auto pts mark lst newl e wpl cpl cnt cross nontrim)
  (if (> depth 6)
    nil
    (if (not (setq bnd (xk:get-boundary ent)))
      (progn (prompt "\n  Block skipped (no boundary).") nil)
      (progn
        (setq pl (car bnd) auto (cdr bnd) pts (xk:pts pl))
        (if (< (length pts) 3)
          (progn (prompt "\n  Boundary has too few vertices - skipped.")
                 (if auto (entdel pl)) nil)
          (progn
            (prompt (strcat "\n  Boundary: " (itoa (length pts)) " vertices."))
            ;; temporary marker: everything created after it comes from the explode
            (entmake (list '(0 . "POINT") (list 10 0.0 0.0 0.0)))
            (setq mark (entlast))
            (command "_.EXPLODE" ent)
            (xk:finish)
            ;; nested clipped blocks first
            (setq lst (reverse (xk:after mark)))
            (foreach e lst
              (if (and (xk:valid-p e) (xk:clipped-p e))
                (progn
                  (prompt "\n  Nested clipped block found - processing...")
                  (xk:process e (1+ depth)))))
            ;; objects that came from this block
            (setq newl (xk:after mark))
            (setq wpl (xk:ss->list (ssget "_WP" pts))
                  cpl (xk:ss->list (ssget "_CP" pts))
                  cnt 0)
            (foreach e newl
              (cond
                ((member e wpl) nil)
                ((member e cpl) (setq cross (cons e cross)))
                (t (entdel e) (setq cnt (1+ cnt)))))
            (prompt (strcat "\n  " (itoa cnt) " outside object(s) erased, "
                            (itoa (length cross)) " crossing the boundary."))
            ;; cut the crossing ones (only exploded objects)
            (foreach e cross
              (if (xk:valid-p e)
                (cond
                  ((= (xk:type e) "LINE") (xk:clip-line e pts))
                  (t (xk:trim-outside e pl pts)))))
            ;; crossing objects that cannot be cut
            (setq nontrim '("HATCH" "TEXT" "MTEXT" "INSERT" "DIMENSION" "ATTDEF"
                            "SOLID" "WIPEOUT" "IMAGE" "MLEADER" "LEADER" "TABLE"))
            (foreach e cross
              (if (and (xk:valid-p e) (member (xk:type e) nontrim))
                (setq *xk-left* (cons e *xk-left*))))
            ;; clean up
            (if (xk:valid-p mark) (entdel mark))
            (if (and auto (xk:valid-p pl)) (entdel pl))
            T))))))

;;; ---------------------------------------------------- panel entry & command --

(defun sh-xkeep-run ( / *error* oldcmd oldosm oldworld ss lst left sel n)
  (defun *error* (msg)
    (if (> (getvar "CMDACTIVE") 0) (command))
    (if oldworld (command "_.UCS" "_P"))
    (if oldosm (setvar "OSMODE" oldosm))
    (if oldcmd (setvar "CMDECHO" oldcmd))
    (command "_.UNDO" "_End")
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*EXIT*")))
      (prompt (strcat "\nError: " msg "   (type U to undo this attempt)")))
    (princ))

  (setq oldcmd (getvar "CMDECHO")
        oldosm (getvar "OSMODE"))
  (setvar "CMDECHO" 0)
  (setvar "OSMODE" 0)
  (setvar "XCLIPFRAME" 1)

  (prompt "\nSelect the XCLIPped block(s) (frames are now visible): ")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (not ss)
    (prompt "\nNothing selected.")
    (progn
      (setq lst (xk:ss->list ss))
      (command "_.UNDO" "_Begin")
      (if (= (getvar "WORLDUCS") 0)
        (progn (command "_.UCS" "_W") (setq oldworld T)))
      (setq n 0 *xk-left* nil)
      (foreach e lst
        (setq n (1+ n))
        (prompt (strcat "\nBlock " (itoa n) " of " (itoa (length lst)) ":"))
        (xk:process e 0))
      (if oldworld (command "_.UCS" "_P"))
      (command "_.UNDO" "_End")
      (if (setq left *xk-left*)
        (progn
          (setq sel (ssadd))
          (foreach e left (if (xk:valid-p e) (ssadd e sel)))
          (sssetfirst nil sel)
          (prompt (strcat "\n\nDone. " (itoa (sslength sel))
                  " hatch/text/block object(s) cross the boundary and are "
                  "left SELECTED - check or delete them by hand.")))
        (prompt "\n\nDone. Only geometry inside the clip boundary remains."))))
  (setvar "OSMODE" oldosm)
  (setvar "CMDECHO" oldcmd)
  (princ))

;; Standalone command
(defun c:XKEEP () (sh-xkeep-run) (princ))
(prompt "\nXKEEP loaded.  Type XKEEP, select the clipped block(s).")
(princ)
