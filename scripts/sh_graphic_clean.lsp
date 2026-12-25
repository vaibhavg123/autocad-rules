;;; ==========================================================================
;;; scripts/sh_graphic_clean.lsp  (Hosted on GitHub)
;;; AutoCAD Visual LISP port of Plan_Graphics_Sorter.jsx
;;; Entry point: (sh-graphic-clean-run)  |  Command: CLEANGRAPHICS
;;; ==========================================================================
(vl-load-com)

;; ---- Read panel toggle safely (falls back to default if run standalone) ----
(defun shg--opt-bool (key def / val)
  (if (and (boundp '*SH-PANEL-OPTS*) (assoc key *SH-PANEL-OPTS*))
    (= (cdr (assoc key *SH-PANEL-OPTS*)) "1")
    def
  )
)

;; ---- Layer & Linetype helpers ----
(defun shg--ensure-layer (doc layName / layers lay)
  (setq layers (vla-get-Layers doc))
  (if (vl-catch-all-error-p (setq lay (vl-catch-all-apply 'vla-Item (list layers layName))))
    (setq lay (vla-Add layers layName))
  )
  lay
)

(defun shg--ensure-dashed-lt (doc / lts)
  (setq lts (vla-get-Linetypes doc))
  (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-Item (list lts "DASHED")))
    (vl-catch-all-apply 'vla-Load (list lts "DASHED" "acad.lin"))
  )
  (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Item (list lts "DASHED"))))
)

(defun shg--move-layer (doc obj layName)
  (shg--ensure-layer doc layName)
  (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Layer (list obj layName))))
)

;; ---- Geometry & Property helpers ----
(defun shg--bbox-size (obj / minPt maxPt p1 p2)
  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'minPt 'maxPt))))
    (progn
      (setq p1 (vlax-safearray->list minPt)
            p2 (vlax-safearray->list maxPt))
      (list (abs (- (car p2) (car p1))) (abs (- (cadr p2) (cadr p1))))
    )
    nil
  )
)

(defun shg--is-white (obj / col tc)
  (setq col (vl-catch-all-apply 'vla-get-Color (list obj)))
  (cond
    ((and (numberp col) (or (= col 7) (= col 255))) T)
    (T
     (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
     (if (and tc (not (vl-catch-all-error-p tc)))
       (and (= (vla-get-Red tc) 255)
            (= (vla-get-Green tc) 255)
            (= (vla-get-Blue tc) 255))
       nil
     ))
  )
)

(defun shg--effective-linetype (doc obj / lt layObj)
  (setq lt (strcase (vla-get-Linetype obj)))
  (if (= lt "BYLAYER")
    (progn
      (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) (vla-get-Layer obj))))
      (if (and layObj (not (vl-catch-all-error-p layObj)))
        (setq lt (strcase (vla-get-Linetype layObj)))
      )
    )
  )
  lt
)

(defun shg--is-dashed-lt (lt)
  (and lt
       (/= lt "CONTINUOUS")
       (/= lt "BYLAYER")
       (/= lt "BYBLOCK")
       (or (wcmatch lt "*DASH*")
           (wcmatch lt "*HID*")
           (wcmatch lt "*CEN*")
           (wcmatch lt "*PHAN*")
           (wcmatch lt "*DOT*")
           (wcmatch lt "*DIV*"))
  )
)

;; Extract 2D endpoints if object is a straight 2-point LINE or 2-vertex open LWPOLYLINE
(defun shg--straight-seg (obj / oName p1 p2 coords)
  (setq oName (vla-get-ObjectName obj))
  (cond
    ((= oName "AcDbLine")
     (setq p1 (vlax-get obj 'StartPoint)
           p2 (vlax-get obj 'EndPoint))
     (list (list (car p1) (cadr p1)) (list (car p2) (cadr p2)))
    )
    ((= oName "AcDbPolyline")
     (if (= (vla-get-Closed obj) :vlax-false)
       (progn
         (setq coords (vlax-get obj 'Coordinates))
         (if (= (length coords) 4)
           (list (list (nth 0 coords) (nth 1 coords))
                 (list (nth 2 coords) (nth 3 coords)))
           nil
         )
       )
       nil
     )
    )
    (T nil)
  )
)

(defun shg--dist2d (a b)
  (sqrt (+ (expt (- (car a) (car b)) 2) (expt (- (cadr a) (cadr b)) 2)))
)

(defun shg--angle-deg (a b / ang)
  (setq ang (* (/ (atan (- (cadr b) (cadr a)) (- (car b) (car a))) pi) 180.0))
  (while (< ang 0.0)    (setq ang (+ ang 180.0)))
  (while (>= ang 180.0) (setq ang (- ang 180.0)))
  ang
)

(defun shg--angle-diff (a1 a2 / d)
  (setq d (abs (- a1 a2)))
  (min d (- 180.0 d))
)

;; Check if two straight segments are collinear and within maxGap
;; Piece format: (list idx obj p1 p2 len ang)
(defun shg--collinear-gap (pc1 pc2 maxGap angTol latTol / p1a p1b p2a p2b dmin pair dx dy ux uy lat)
  (if (> (shg--angle-diff (nth 5 pc1) (nth 5 pc2)) angTol)
    nil
    (progn
      (setq p1a (nth 2 pc1) p1b (nth 3 pc1)
            p2a (nth 2 pc2) p2b (nth 3 pc2))
      (setq dmin 1e99 pair nil)
      (foreach pr (list (list p1a p2a) (list p1a p2b) (list p1b p2a) (list p1b p2b))
        (if (< (shg--dist2d (car pr) (cadr pr)) dmin)
          (setq dmin (shg--dist2d (car pr) (cadr pr)) pair pr)
        )
      )
      (if (and pair (<= dmin maxGap))
        (progn
          ;; Lateral perpendicular distance from pc1's line to pc2's midpoint
          (setq dx (- (car p1b) (car p1a))
                dy (- (cadr p1b) (cadr p1a)))
          (if (> (nth 4 pc1) 1e-6)
            (progn
              (setq ux (/ dx (nth 4 pc1))
                    uy (/ dy (nth 4 pc1))
                    lat (abs (- (* ux (- (/ (+ (cadr p2a) (cadr p2b)) 2.0) (cadr p1a)))
                                (* uy (- (/ (+ (car p2a) (car p2b)) 2.0) (car p1a))))))
              (if (<= lat (+ latTol (* 0.15 dmin))) dmin nil)
            )
            nil
          )
        )
        nil
      )
    )
  )
)

;; ---- Phase 2: Chain broken straight dash pieces ----
(defun shg--detect-chains (pieces maxGap minDashes / used chains pc i queue cur nxt cand d)
  (setq used '() chains '())
  (foreach pc pieces
    (if (not (member (car pc) used))
      (progn
        (setq queue (list pc) cur (list pc) used (cons (car pc) used))
        (while queue
          (setq nxt (car queue) queue (cdr queue))
          (foreach cand pieces
            (if (not (member (car cand) used))
              (if (shg--collinear-gap nxt cand maxGap 5.0 0.25)
                (progn
                  (setq used  (cons (car cand) used)
                        cur   (cons cand cur)
                        queue (cons cand queue))
                )
              )
            )
          )
        )
        (if (>= (length cur) minDashes)
          (setq chains (cons cur chains))
        )
      )
    )
  )
  chains
)

;; Build one continuous LWPOLYLINE from a chain of collinear pieces
(defun shg--build-chain-pline (doc ms chain dashLay origLay hasDashed / pts p0 ang ux uy projList minP maxP ptArr pl refObj)
  (setq pts '())
  (foreach pc chain
    (setq pts (cons (nth 2 pc) (cons (nth 3 pc) pts)))
  )
  ;; Project all endpoints onto the chain's axis to find the two outer extremes
  (setq p0  (car pts)
        ang (* (/ (nth 5 (car chain)) 180.0) pi)
        ux  (cos ang)
        uy  (sin ang)
        minP nil maxP nil)
  (foreach pt pts
    (setq d (+ (* (- (car pt) (car p0)) ux) (* (- (cadr pt) (cadr p0)) uy)))
    (if (or (null minP) (< d (car minP))) (setq minP (cons d pt)))
    (if (or (null maxP) (> d (car maxP))) (setq maxP (cons d pt)))
  )
  (if (and minP maxP)
    (progn
      (setq ptArr (vlax-make-safearray vlax-vbDouble '(0 . 3)))
      (vlax-safearray-fill ptArr (list (car (cdr minP)) (cadr (cdr minP))
                                       (car (cdr maxP)) (cadr (cdr maxP))))
      (setq pl (vla-AddLightWeightPolyline ms ptArr))
      (setq refObj (cadr (car chain)))
      (shg--ensure-layer doc dashLay)
      (vla-put-Layer pl dashLay)
      (vl-catch-all-apply 'vla-put-Color (list pl (vla-get-Color refObj)))
      (vl-catch-all-apply 'vla-put-Lineweight (list pl (vla-get-Lineweight refObj)))
      (if hasDashed (vl-catch-all-apply 'vla-put-Linetype (list pl "DASHED")))

      ;; Move broken originals to hidden layer
      (foreach pc chain
        (shg--move-layer doc (cadr pc) origLay)
      )
      T
    )
    nil
  )
)

;; ---- Phase 3: Detect diagonal parallel hatch strokes ----
(defun shg--detect-hatch (pieces claimedIds maxLen minLen axisTol angTol nDist minNbrs / cand out pc ang mx my cnt o)
  (setq cand '() out '())
  (foreach pc pieces
    (if (and (not (member (car pc) claimedIds))
             (<= (nth 4 pc) maxLen)
             (>= (nth 4 pc) minLen))
      (progn
        (setq ang (nth 5 pc))
        (if (>= (min ang (abs (- 90.0 ang)) (- 180.0 ang)) axisTol)
          (progn
            (setq mx (/ (+ (car (nth 2 pc)) (car (nth 3 pc))) 2.0)
                  my (/ (+ (cadr (nth 2 pc)) (cadr (nth 3 pc))) 2.0))
            (setq cand (cons (list pc mx my ang) cand))
          )
        )
      )
    )
  )
  (foreach c cand
    (setq cnt 0)
    (foreach o cand
      (if (and (/= (car (car c)) (car (car o)))
               (<= (shg--angle-diff (cadddr c) (cadddr o)) angTol)
               (<= (shg--dist2d (list (cadr c) (caddr c)) (list (cadr o) (caddr o))) nDist))
        (setq cnt (1+ cnt))
      )
    )
    (if (>= cnt minNbrs) (setq out (cons (car c) out)))
  )
  out
)

;; ======================= MAIN ENTRY POINT =======================
(defun sh-graphic-clean-run ( / doc ms ss i n ent obj oName lay
                                doDash doExisting doHatch doFill doWhite doZeroSize doZeroStroke doLines doOther
                                layFill layHatch layLines layDash layOrig layZeroSize layZeroStroke
                                skipLays sz w h lw lt seg len ang
                                pieces wallItems hatchItems dashOrigItems lineItems zeroSizeItems zeroStrokeItems otherItems
                                chains claimedIds hatchPieces hatchIds hasDashed origLayerObj
                                cntScanned cntChains cntChainPcs cntDashOrig cntHatch cntFill cntLines cntOther cntZeroSize cntZeroStroke cntWhiteLeft)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        ms  (vla-get-ModelSpace doc))

  ;; Read panel checkboxes (with defaults matching Plan_Graphics_Sorter.jsx)
  (setq doDash       (shg--opt-bool 'gfxConvert    nil)
        doExisting   (shg--opt-bool 'gfxExisting   T)
        doHatch      (shg--opt-bool 'gfxHatch      T)
        doFill       (shg--opt-bool 'gfxFill       T)
        doWhite      (shg--opt-bool 'gfxWhite      T)
        doZeroSize   (shg--opt-bool 'gfxZeroSize   T)
        doZeroStroke (shg--opt-bool 'gfxZeroStroke T)
        doLines      (shg--opt-bool 'gfxLines      T)
        doOther      (shg--opt-bool 'gfxOther      T))

  (if (not (or doDash doExisting doHatch doFill doZeroSize doZeroStroke doLines doOther))
    (progn
      (princ "\n[CleanGraphics] No cleaning parameters selected in Settings.")
      (exit)
    )
  )

  (setq layFill       "Fill"
        layHatch      "Hatch"
        layLines      "Lines"
        layDash       "Dashed"
        layOrig       "Dashed Segments (original, hidden)"
        layZeroSize   "Zero Size"
        layZeroStroke "Zero Stroke")

  (setq skipLays (mapcar 'strcase (list layFill layHatch layLines layDash layOrig layZeroSize layZeroStroke)))

  (vla-StartUndoMark doc)

  (setq pieces '() wallItems '() hatchItems '() dashOrigItems '() lineItems '()
        zeroSizeItems '() zeroStrokeItems '() otherItems '()
        cntScanned 0 cntChains 0 cntChainPcs 0 cntDashOrig 0 cntHatch 0
        cntFill 0 cntLines 0 cntOther 0 cntZeroSize 0 cntZeroStroke 0 cntWhiteLeft 0)

  ;; Phase 1: Single scan of ModelSpace objects
  (setq ss (ssget "_X" '((410 . "Model"))))
  (if (null ss)
    (princ "\n[CleanGraphics] No objects found in ModelSpace.")
    (progn
      (setq n (sslength ss) i 0)
      (while (< i n)
        (setq ent   (ssname ss i)
              obj   (vlax-ename->vla-object ent)
              oName (vla-get-ObjectName obj)
              lay   (strcase (vla-get-Layer obj))
              i     (1+ i))

        ;; Skip output layers, text, dimensions, and guides (XLINE/RAY)
        (if (and (not (member lay skipLays))
                 (not (member oName '("AcDbText" "AcDbMText" "AcDbAttributeDefinition"
                                      "AcDbAlignedDimension" "AcDbRotatedDimension"
                                      "AcDbRadialDimension" "AcDbDiametricDimension"
                                      "AcDbAngularDimension" "AcDbLeader" "AcDbMLeader"
                                      "AcDbXline" "AcDbRay"))))
          (progn
            (setq cntScanned (1+ cntScanned)
                  sz (shg--bbox-size obj))
            (cond
              ;; 0. Zero-size objects (stray points or ~0 width & height)
              ((and doZeroSize
                    (or (= oName "AcDbPoint")
                        (and sz (< (car sz) 0.01) (< (cadr sz) 0.01))))
               (setq zeroSizeItems (cons obj zeroSizeItems))
              )

              ;; 1. Solid Fills & Pattern Hatches
              ((= oName "AcDbHatch")
               (if (= (strcase (vla-get-PatternName obj)) "SOLID")
                 (if doFill
                   (if (and (not doWhite) (shg--is-white obj))
                     (setq cntWhiteLeft (1+ cntWhiteLeft))
                     (setq wallItems (cons obj wallItems))
                   )
                 )
                 (if doHatch (setq hatchItems (cons obj hatchItems)))
               )
              )

              ((or (= oName "AcDbTrace") (= oName "AcDbSolid") (= oName "AcDbMPolygon"))
               (if doFill
                 (if (and (not doWhite) (shg--is-white obj))
                   (setq cntWhiteLeft (1+ cntWhiteLeft))
                   (setq wallItems (cons obj wallItems))
                 )
               )
              )

              ;; 2. Linework (LINE, LWPOLYLINE, POLYLINE, ARC, CIRCLE, ELLIPSE, SPLINE)
              ((member oName '("AcDbLine" "AcDbPolyline" "AcDb2dPolyline" "AcDb3dPolyline"
                               "AcDbArc" "AcDbCircle" "AcDbEllipse" "AcDbSpline"))
               (setq lw (vl-catch-all-apply 'vla-get-Lineweight (list obj))
                     lt (shg--effective-linetype doc obj))
               (cond
                 ;; Zero-stroke (0.00mm lineweight)
                 ((and doZeroStroke (numberp lw) (= lw 0))
                  (setq zeroStrokeItems (cons obj zeroStrokeItems))
                 )
                 ;; Existing dashed linetype
                 ((shg--is-dashed-lt lt)
                  (if doExisting
                    (setq dashOrigItems (cons obj dashOrigItems))
                    (if doLines (setq lineItems (cons obj lineItems)))
                  )
                 )
                 ;; Candidate short straight piece for broken-dash chaining or diagonal hatch
                 ((and (or doDash doHatch)
                       (setq seg (shg--straight-seg obj))
                       (<= (setq len (shg--dist2d (car seg) (cadr seg))) 30.0)
                       (>= len 0.05))
                  (setq ang (shg--angle-deg (car seg) (cadr seg)))
                  (setq pieces (cons (list i obj (car seg) (cadr seg) len ang) pieces))
                 )
                 ;; Remaining stroked lines
                 (doLines
                  (setq lineItems (cons obj lineItems))
                 )
               )
              )

              ;; 3. Everything else (Blocks, Images, Wipeouts, OLE, etc.)
              (doOther
               (setq otherItems (cons obj otherItems))
              )
            )
          )
        )
      )

      ;; Always create core layers if enabled
      (if doFill (shg--ensure-layer doc layFill))
      (if doLines (shg--ensure-layer doc layLines))
      (if (or doDash doExisting) (shg--ensure-layer doc layDash))

      ;; Phase 2: Chain broken dashes
      (setq claimedIds '())
      (if (and doDash pieces)
        (progn
          (setq chains (shg--detect-chains pieces 15.0 3)
                hasDashed (shg--ensure-dashed-lt doc))
          (if chains
            (progn
              (setq origLayerObj (shg--ensure-layer doc layOrig))
              (foreach ch chains
                (if (shg--build-chain-pline doc ms ch layDash layOrig hasDashed)
                  (progn
                    (setq cntChains (1+ cntChains)
                          cntChainPcs (+ cntChainPcs (length ch)))
                    (foreach pc ch (setq claimedIds (cons (car pc) claimedIds)))
                  )
                )
              )
              (vl-catch-all-apply 'vla-put-LayerOn (list origLayerObj :vlax-false))
            )
          )
        )
      )

      ;; Phase 3: Detect diagonal hatch among unclaimed short pieces
      (setq hatchIds '())
      (if (and doHatch pieces)
        (progn
          (setq hatchPieces (shg--detect-hatch pieces claimedIds 12.0 0.3 2.0 3.0 6.0 2))
          (foreach pc hatchPieces
            (setq hatchIds (cons (car pc) hatchIds)
                  hatchItems (cons (cadr pc) hatchItems))
          )
        )
      )

      ;; Remaining unclaimed short pieces go to Lines
      (if doLines
        (foreach pc pieces
          (if (and (not (member (car pc) claimedIds))
                   (not (member (car pc) hatchIds)))
            (setq lineItems (cons (cadr pc) lineItems))
          )
        )
      )

      ;; Phase 4: Apply layer moves
      (foreach o wallItems       (if (shg--move-layer doc o layFill)       (setq cntFill (1+ cntFill))))
      (foreach o hatchItems      (if (shg--move-layer doc o layHatch)      (setq cntHatch (1+ cntHatch))))
      (foreach o dashOrigItems   (if (shg--move-layer doc o layDash)       (setq cntDashOrig (1+ cntDashOrig))))
      (foreach o lineItems       (if (shg--move-layer doc o layLines)      (setq cntLines (1+ cntLines))))
      (foreach o otherItems      (if (shg--move-layer doc o layLines)      (setq cntOther (1+ cntOther))))
      (foreach o zeroSizeItems   (if (shg--move-layer doc o layZeroSize)   (setq cntZeroSize (1+ cntZeroSize))))
      (foreach o zeroStrokeItems (if (shg--move-layer doc o layZeroStroke) (setq cntZeroStroke (1+ cntZeroStroke))))
    )
  )

  (vla-EndUndoMark doc)

  (princ
    (strcat
      "\n================ CleanGraphics Summary ================\n"
      "Scanned: " (itoa cntScanned) "\n"
      "Dashed : " (itoa cntChains) " converted (" (itoa cntChainPcs) " pieces) + " (itoa cntDashOrig) " existing\n"
      "Hatch  : " (itoa cntHatch) " | Fill: " (itoa cntFill)
      (if (> cntWhiteLeft 0) (strcat " (" (itoa cntWhiteLeft) " white left)") "") "\n"
      "Lines  : " (itoa cntLines) " (+ " (itoa cntOther) " other)\n"
      "ZeroSz : " (itoa cntZeroSize) " | ZeroStroke: " (itoa cntZeroStroke) "\n"
      "=======================================================\n"
    )
  )
  (princ)
)

;; Optional standalone command
(defun c:CLEANGRAPHICS () (sh-graphic-clean-run) (princ))
