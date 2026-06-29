;;; Four-bar crank-rocker linkage - STATIC DRAW + ANIMATION
;;;
;;; HOW TO USE:
;;;   1. In AutoCAD type:  APPLOAD
;;;   2. Browse to this file (four_bar_linkage.lsp), click Load, close dialog
;;;   3. Type:  ANIMATE        <-- this rotates the crank and animates the linkage
;;;      (or type  LINKAGE  for a single static drawing, no motion)
;;;   4. Press ESC at any time to stop the animation early
;;;
;;; Ground link  = 100   Crank = 40   Coupler = 90   Rocker = 70  (mm)

(defun pt (x y) (list x y 0.0))

(defun calc-A (theta Lcrank)
  (pt (* Lcrank (cos theta)) (* Lcrank (sin theta)))
)

(defun ptdist (p1 p2)
  (sqrt (+ (expt (- (car p2) (car p1)) 2)
           (expt (- (cadr p2) (cadr p1)) 2)))
)

;; circle-circle intersection: circle(A,Lcoupler) & circle(O4,Lrocker)
;; returns the solution closest to prevB, to keep motion continuous
(defun calc-B (A O4 Lcoupler Lrocker prevB)
  (setq dx (- (car O4) (car A)))
  (setq dy (- (cadr O4) (cadr A)))
  (setq d (sqrt (+ (* dx dx) (* dy dy))))
  (if (> d (- (+ Lcoupler Lrocker) 0.001))
      (setq d (- (+ Lcoupler Lrocker) 0.001))
  )
  (if (< d (+ (abs (- Lcoupler Lrocker)) 0.001))
      (setq d (+ (abs (- Lcoupler Lrocker)) 0.001))
  )
  (setq aoff (/ (+ (- (* Lcoupler Lcoupler) (* Lrocker Lrocker)) (* d d)) (* 2.0 d)))
  (setq hh (- (* Lcoupler Lcoupler) (* aoff aoff)))
  (if (< hh 0) (setq hh 0.0))
  (setq h (sqrt hh))
  (setq ux (/ dx d))
  (setq uy (/ dy d))
  (setq px (+ (car A) (* aoff ux)))
  (setq py (+ (cadr A) (* aoff uy)))
  (setq Bx1 (- px (* h uy)))
  (setq By1 (+ py (* h ux)))
  (setq Bx2 (+ px (* h uy)))
  (setq By2 (- py (* h ux)))
  (if (< (ptdist (pt Bx1 By1) prevB) (ptdist (pt Bx2 By2) prevB))
      (pt Bx1 By1)
      (pt Bx2 By2)
  )
)

;; ---------- one-shot static drawing ----------
(defun C:LINKAGE ()
  (setvar "CMDECHO" 0)
  (setq O2 (pt 0.0 0.0))
  (setq O4 (pt 100.0 0.0))
  (setq theta (/ (* 60.0 pi) 180.0))
  (setq A (calc-A theta 40.0))
  (setq B (calc-B A O4 90.0 70.0 (pt 100.0 70.0)))

  (command "LINE" O2 O4 "")
  (command "CIRCLE" O2 "2")
  (command "CIRCLE" O4 "2")
  (command "LINE" O2 A "")
  (command "LINE" A B "")
  (command "LINE" B O4 "")
  (command "CIRCLE" A "2")
  (command "CIRCLE" B "2")
  (command "ZOOM" "E")
  (setvar "CMDECHO" 1)
  (princ "\nFour-bar linkage drawn (static).")
  (princ)
)

;; ---------- animated version ----------
(defun C:ANIMATE ()
  (setvar "CMDECHO" 0)
  (setq O2 (pt 0.0 0.0))
  (setq O4 (pt 100.0 0.0))
  (setq Lcrank 40.0)
  (setq Lcoupler 90.0)
  (setq Lrocker 70.0)

  ;; fixed ground + pivots, drawn once
  (command "LINE" O2 O4 "")
  (command "CIRCLE" O2 "2")
  (command "CIRCLE" O4 "2")
  (command "ZOOM" "C" (pt 50.0 30.0) "180")

  (setq theta (/ (* 60.0 pi) 180.0))
  (setq A (calc-A theta Lcrank))
  (setq B (calc-B A O4 Lcoupler Lrocker (pt 100.0 70.0)))

  (command "LINE" O2 A "")
  (setq crankEnt (entlast))
  (command "LINE" A B "")
  (setq couplerEnt (entlast))
  (command "LINE" B O4 "")
  (setq rockerEnt (entlast))
  (command "CIRCLE" A "2")
  (setq Acirc (entlast))
  (command "CIRCLE" B "2")
  (setq Bcirc (entlast))

  (setq step (/ (* 4.0 pi) 180.0))   ;; 4 degrees per frame
  (setq n 0)

  (while (< n 180)                   ;; 180 frames = 2 full crank rotations
    (setq theta (+ theta step))
    (setq A (calc-A theta Lcrank))
    (setq B (calc-B A O4 Lcoupler Lrocker B))

    (entdel crankEnt)
    (entdel couplerEnt)
    (entdel rockerEnt)
    (entdel Acirc)
    (entdel Bcirc)

    (command "LINE" O2 A "")
    (setq crankEnt (entlast))
    (command "LINE" A B "")
    (setq couplerEnt (entlast))
    (command "LINE" B O4 "")
    (setq rockerEnt (entlast))
    (command "CIRCLE" A "2")
    (setq Acirc (entlast))
    (command "CIRCLE" B "2")
    (setq Bcirc (entlast))

    (command "DELAY" 80)
    (setq n (1+ n))
  )

  (setvar "CMDECHO" 1)
  (princ "\nAnimation finished. Type ANIMATE to run it again.")
  (princ)
)

(princ "\nLoaded. Type LINKAGE for a static drawing, or ANIMATE to see it rotate.")
(princ)
