(in-package #:rogue-company)

;;; Dessin des soldats, vus par une caméra (camera.lisp). Deux modes selon le zoom :
;;;
;;; - Morceaux (zoom d'au moins *SPRITE-PIXELS-PER-METER*, soldier-parts.lisp) :
;;;   corps, tête, mains, pieds et armes, en vue de trois quarts. Un soldat plus
;;;   bas sur l'écran passe devant : les soldats sont parcourus dans l'ordre de
;;;   la grille spatiale, triée par rangées de 1 m à chaque tick. Les soldats
;;;   hors de l'écran sont sautés.
;;; - Vue d'ensemble : un rectangle par soldat, tourné selon son orientation,
;;;   l'avant plus clair.
;;;
;;; Chaque mode part en un seul lot rlgl (voir draw-bench-rlgl, et la règle sur
;;; les structures par valeur dans CLAUDE.md). Position et orientation sont
;;; interpolées entre le tick précédent et le tick courant avec l'alpha de
;;; l'horloge.

(defparameter *soldier-width* 0.7f0 "Largeur d'un soldat, le long du front, en mètres.")
(defparameter *soldier-depth* 0.6f0 "Épaisseur d'un soldat, vers l'avant, en mètres.")
(defparameter *soldier-front* 0.4f0
  "Part avant de l'épaisseur dessinée plus clair : l'indicateur de direction.")
(defparameter *front-lightening* 0.6f0
  "Mélange de la couleur du camp avec le blanc pour l'avant du soldat.")

(defparameter *side-colors* #((205 70 60) (70 115 220))
  "Couleur de chaque camp, en r g b.")

(defparameter *finial-length* 0.12f0
  "Pointe dorée de la hampe du porteur dessiné en morceaux, en mètres.")

(defparameter *walk-frames-per-second* 9f0
  "Cadence de la marche dessinée, en huitièmes de cycle (deux pas) par seconde
de bataille : un cycle en 0,9 s, pour 1,3 m/s.")

(defparameter *walk-threshold* 0.01f0
  "Déplacement minimum en un tick, en mètres, pour dessiner la marche : une
légère poussée de collision ne fait pas marcher.")

(defparameter *flag-morale-steps* #(0.6667f0 0.3333f0)
  "Seuils de l'état du drapeau, en part du moral entre le seuil de débandade et
la valeur de départ : au-dessus du premier, intact ; puis troué ; sous le
second, en lambeaux. Débandé, il pend.")

(defparameter *overview-flag-height* 2f0
  "En vue éloignée, hauteur du sommet de la hampe au-dessus du porteur, en mètres.")

(defparameter *overview-flag-scale* 2f0
  "En vue éloignée, échelle du drapeau : fixe, pour rester lisible à tous les zooms.")

(defparameter *flag-enlargement* 2f0
  "Agrandissement du drapeau, de près comme en vue éloignée : pour la lisibilité,
il est dessiné ce nombre de fois plus grand que l'échelle des soldats.")

;;; Piques dessinées : une ligne par piquier, à la longueur réelle, que le
;;; sprite de 32 px ne peut pas contenir. Dressée et un peu penchée vers l'avant
;;; en marche ; croisée à l'horizontale vers l'ennemi pour les premiers rangs
;;; d'un régiment qui attaque. Le coup la pousse en avant puis la ramène.

(defparameter *draw-pikes* t
  "Dessine les piques à part (et plus l'animation d'attaque du sprite).")

(defparameter *pike-length* 5f0 "Longueur de la pique, en mètres.")
(defparameter *pike-head* 0.3f0 "Longueur du fer, en mètres.")
(defparameter *pike-width* 1f0 "Épaisseur de la pique, en pixels du sprite.")
(defparameter *pike-wood* '(110 72 40) "Couleur de la hampe.")
(defparameter *pike-steel* '(205 212 222) "Couleur du fer.")
(defparameter *pike-lean* 0.8f0
  "Pique dressée : avance du fer vers l'avant du soldat, en mètres.")
(defparameter *pike-hand-height* 0.9f0
  "Pique croisée : hauteur des mains du premier rang au-dessus du sol, en mètres.")
(defparameter *pike-rank-rise* 0.2f0
  "Pique croisée : chaque rang tient la sienne plus haut que le précédent, par-dessus
l'épaule de l'homme de devant, en mètres.")
(defparameter *pike-behind* 1.2f0
  "Pique croisée : longueur qui dépasse derrière les mains, en mètres.")
(defparameter *pike-lowered-ranks* 4
  "Rangs qui croisent la pique quand le régiment attaque ; les autres la gardent dressée.")
(defparameter *pike-thrust* 0.7f0 "Allonge du coup de pique, en mètres.")
(defparameter *pike-thrust-seconds* 0.5f0 "Durée du coup : la pique part puis revient.")

(defvar *bearers* (make-array 0 :element-type 'fixnum)
  "Porteur d'étendard de chaque régiment, recalculé à chaque image : le dessin
compare chaque soldat à celui de son régiment sans rappeler REGIMENT-BEARER.
Réutilisé d'une image à l'autre, agrandi seulement quand des régiments s'ajoutent.")

(defvar *lowered-ends* (make-array 0 :element-type 'fixnum)
  "Pour chaque régiment, le nombre de premiers rangs à pique croisée (0 si
aucun). Même usage que *BEARERS*.")

(defvar *regiment-weapons* (make-array 0 :element-type 'fixnum)
  "Arme dessinée de chaque régiment, d'après son arme principale : 0 aucune,
1 pique, 2 épée (REGIMENT-WEAPON-LOOK). Même usage que *BEARERS*.")

(defvar *regiment-shields* (make-array 0 :element-type 'fixnum)
  "1 si le régiment porte une rondache, sinon 0. Même usage que *BEARERS*.")

(defparameter *horse-seat* 0.95f0
  "Hausse du cavalier sur la selle, en mètres : le cavalier en morceaux
(soldier-parts.lisp) et la hampe du porteur à cheval (DRAW-FLAGS).")

(defvar *regiment-square-depths* (make-array 0 :element-type 'fixnum)
  "Par régiment : rangs du carré de piques (exercice :SQUARE), ou 0.")

(defvar *regiment-square-files* (make-array 0 :element-type 'fixnum)
  "Par régiment : files de sa grille, pour situer chaque soldat dans le carré.")

(defvar *regiment-mounts* (make-array 0 :element-type 'fixnum)
  "1 si le régiment est monté (une monture dans sa dotation), sinon 0.")

(defvar *regiment-crouch* (make-array 0 :element-type 'fixnum)
  "Par régiment, pour l'image : premiers rangs accroupis (feu par rang).")

(defvar *regiment-aim-ranks* (make-array 0 :element-type 'fixnum)
  "Par régiment : rangs qui peuvent tirer (REGIMENT-FIRING-RANKS), seuls en joue.")

(defvar *regiment-stoop* (make-array 0 :element-type 'fixnum)
  "Par régiment, pour l'image : rang courbé (salvée), ou -1.")

(defvar *regiment-guards* (make-array 0 :element-type 'fixnum)
  "1 si le régiment a un ordre d'attaque : il tient son arme en garde. Même
usage que *BEARERS*.")

(defun regiment-weapon-look (regiment)
  "Arme à dessiner pour REGIMENT : 1 pique, 2 épée, 3 hallebarde, 4 arme à feu,
5 espadon, 6 lance, 0 rien."
  (case (getf (stats-loadout (regiment-stats regiment)) :main)
    (:pike 1)
    (:sword 2)
    (:halberd 3)
    ((:arquebus :musket) 4)
    (:greatsword 5)
    (:lance 6)
    (t 0)))

(defun update-bearers (battle)
  "Remplit les tampons par régiment pour l'image, et renvoie *BEARERS*."
  (let ((regiments (battle-regiments battle)))
    (when (< (length *regiment-weapons*) (length regiments))
      (setf *regiment-weapons* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *regiment-shields*) (length regiments))
      (setf *regiment-shields* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *regiment-square-depths*) (length regiments))
      (setf *regiment-square-depths* (make-array (length regiments) :element-type 'fixnum)
            *regiment-square-files* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *regiment-mounts*) (length regiments))
      (setf *regiment-mounts* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *regiment-guards*) (length regiments))
      (setf *regiment-guards* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *regiment-crouch*) (length regiments))
      (setf *regiment-crouch* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *regiment-aim-ranks*) (length regiments))
      (setf *regiment-aim-ranks* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *regiment-stoop*) (length regiments))
      (setf *regiment-stoop* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *bearers*) (length regiments))
      (setf *bearers* (make-array (length regiments) :element-type 'fixnum)))
    (when (< (length *lowered-ends*) (length regiments))
      (setf *lowered-ends* (make-array (length regiments) :element-type 'fixnum)))
    (loop for regiment across regiments
          for k from 0
          do (setf (aref *regiment-weapons* k) (regiment-weapon-look regiment)
                   (aref *regiment-shields* k)
                   (if (getf (stats-loadout (regiment-stats regiment)) :shield) 1 0)
                   (aref *regiment-square-depths* k)
                   (if (regiment-square-p regiment) (max 1 (regiment-depth regiment)) 0)
                   (aref *regiment-square-files* k)
                   (formation-files (regiment-formation regiment) (max 1 (regiment-alive regiment)))
                   (aref *regiment-mounts* k)
                   (if (getf (stats-loadout (regiment-stats regiment)) :mount) 1 0)
                   (aref *regiment-crouch* k) (regiment-crouch regiment)
                   (aref *regiment-stoop* k) (regiment-stoop regiment)
                   (aref *regiment-aim-ranks* k) (if (ranged-regiment-p regiment)
                                                     (regiment-firing-ranks regiment)
                                                     0)
                   (aref *regiment-guards* k)
                   ;; En garde sous un ordre d'attaque, ou l'ennemi proche (défense).
                   ;; Des tireurs ne mettent en joue qu'un ennemi à portée devant
                   ;; eux (alerte), pas dès l'ordre d'attaque.
                   (if (or (and (eq (first (regiment-orders regiment)) :attack)
                                (not (ranged-regiment-p regiment)))
                           (regiment-alert-p regiment))
                       1 0))
             (setf (aref *bearers* k) (regiment-bearer regiment)
                   (aref *lowered-ends* k)
                   (if (and (= 1 (aref *regiment-guards* k))
                            (= 1 (aref *regiment-weapons* k)))
                       *pike-lowered-ranks*
                       0)))
    *bearers*))

(defun draw-soldiers (battle alpha camera)
  (let ((atlas (ensure-atlas)))
    (cond ((not (camera-sprite-scale camera)) (draw-soldier-markers battle alpha camera))
          (t (draw-blood battle alpha camera atlas 0)
             (draw-corpses battle alpha camera atlas)
             (draw-soldier-parts battle alpha camera atlas)
             (draw-blood battle alpha camera atlas 1)))
    (draw-flags battle alpha camera atlas)))

(defun flag-state (regiment)
  "Image du drapeau de REGIMENT selon son moral : 0 intact, 1 troué, 2 en
lambeaux, 3 pendant (débandade)."
  (if (regiment-routed-p regiment)
      3
      (let* ((start (stats-morale (regiment-stats regiment)))
             (span (max 1f0 (- start *rout-morale*)))
             (part (/ (- (regiment-morale regiment) *rout-morale*) span))
             (steps *flag-morale-steps*))
        (cond ((> part (aref steps 0)) 0)
              ((> part (aref steps 1)) 1)
              (t 2)))))

(defun side-color (side)
  (svref *side-colors* (mod side (length *side-colors*))))

(defun draw-soldier-markers (battle alpha camera)
  (declare (optimize (speed 3) (safety 1))
           (type single-float alpha))
  (let* ((soldiers (battle-soldiers battle))
         (xs (soldiers-x soldiers)) (ys (soldiers-y soldiers))
         (prev-xs (soldiers-prev-x soldiers)) (prev-ys (soldiers-prev-y soldiers))
         (facings (soldiers-facing soldiers)) (prev-facings (soldiers-prev-facing soldiers))
         (scale (camera-zoom camera))
         (origin-x (- (* 0.5f0 (float (the fixnum *window-width*) 1f0))
                      (* scale (the single-float (camera-x camera)))))
         (origin-y (- (* 0.5f0 (float (the fixnum *window-height*) 1f0))
                      (* scale (the single-float (camera-y camera)))))
         (half-depth (* 0.5f0 scale (the single-float *soldier-depth*)))
         (half-width (* 0.5f0 scale (the single-float *soldier-width*)))
         ;; Bord arrière de l'avant clair, en part de la demi-épaisseur depuis le centre.
         (front-back (- 1f0 (* 2f0 (the single-float *soldier-front*))))
         (lightening (the single-float *front-lightening*)))
    (declare (type float-array xs ys prev-xs prev-ys facings prev-facings)
             (type single-float scale origin-x origin-y half-depth half-width front-back lightening))
    (rlgl:set-texture (rlgl:get-texture-id-default))
    (rlgl:begin 7)                      ; RL_QUADS
    (rlgl::texcoord-2f 0f0 0f0)
    (loop for regiment across (the vector (battle-regiments battle))
          do (let* ((color (side-color (regiment-side regiment)))
                    (red (first color)) (green (second color)) (blue (third color)))
               (declare (type (integer 0 255) red green blue))
               (flet ((light (channel)
                        (declare (type (integer 0 255) channel))
                        (min 255 (round (+ channel (* lightening (- 255 channel)))))))
                 (let ((light-red (light red)) (light-green (light green)) (light-blue (light blue)))
                   (loop for i of-type fixnum from (regiment-start regiment)
                           below (regiment-end regiment)
                         do (let* ((px (aref prev-xs i)) (py (aref prev-ys i))
                                   (x (+ origin-x (* scale (+ px (* alpha (- (aref xs i) px))))))
                                   (y (+ origin-y (* scale (+ py (* alpha (- (aref ys i) py))))))
                                   ;; Orientation interpolée par le plus court chemin.
                                   (pf (aref prev-facings i))
                                   (facing (+ pf (* alpha (wrap-angle (- (aref facings i) pf)))))
                                   (c (cos facing)) (s (sin facing))
                                   ;; Demi-axes, en pixels : vers l'avant et vers la droite.
                                   (fx (* c half-depth)) (fy (* s half-depth))
                                   (rx (* (- s) half-width)) (ry (* c half-width))
                                   (bx (* front-back fx)) (by (* front-back fy)))
                              (declare (type single-float px py x y pf facing c s fx fy rx ry bx by))
                              ;; Corps puis avant, chacun de coins (-avant, -droite)
                              ;; (-avant, +droite) (+avant, +droite) (+avant, -droite) :
                              ;; l'ordre de draw-bench-rlgl, vu de face.
                              (rlgl:color-4ub red green blue 255)
                              (rlgl:vertex-2f (- x fx rx) (- y fy ry))
                              (rlgl:vertex-2f (+ (- x fx) rx) (+ (- y fy) ry))
                              (rlgl:vertex-2f (+ x fx rx) (+ y fy ry))
                              (rlgl:vertex-2f (- (+ x fx) rx) (- (+ y fy) ry))
                              (rlgl:color-4ub light-red light-green light-blue 255)
                              (rlgl:vertex-2f (- (+ x bx) rx) (- (+ y by) ry))
                              (rlgl:vertex-2f (+ x bx rx) (+ y by ry))
                              (rlgl:vertex-2f (+ x fx rx) (+ y fy ry))
                              (rlgl:vertex-2f (- (+ x fx) rx) (- (+ y fy) ry))))))))
    (rlgl:end)
    (rlgl:set-texture 0)))

(defparameter *emblem-offset* '(7 3)
  "Coin de l'emblème de l'arme sur le drapeau, en pixels du drapeau : centré sur
le tissu, et à la même place en miroir (le drapeau a 23 pixels de large).")

(defun draw-flags (battle alpha camera atlas)
  "Le drapeau de chaque régiment, par-dessus les soldats, dans l'état de son
moral (FLAG-STATE), l'emblème de son arme au centre (REGIMENT-WEAPON-LOOK,
surimpression :EMBLEM), sauf quand il pend. Agrandi de *FLAG-ENLARGEMENT* pour
rester lisible. De près, il s'accroche sous la pointe de la hampe du porteur
(BEARER-POLE-TOP) et flotte à l'opposé de son regard, en miroir vers l'ouest. En
vue éloignée, il flotte au-dessus du porteur, à une échelle fixe
(*OVERVIEW-FLAG-SCALE*)."
  (declare (type single-float alpha))
  (multiple-value-bind (flag-row flag-frames flag-width flag-height) (atlas-overlay atlas :flag)
    (declare (ignore flag-frames))
    (multiple-value-bind (emblem-row emblem-frames emblem-size) (atlas-overlay atlas :emblem)
    (when flag-row
      (let* ((soldiers (battle-soldiers battle))
             (xs (soldiers-x soldiers)) (ys (soldiers-y soldiers))
             (prev-xs (soldiers-prev-x soldiers)) (prev-ys (soldiers-prev-y soldiers))
             (facings (soldiers-facing soldiers)) (prev-facings (soldiers-prev-facing soldiers))
             (zoom (camera-zoom camera))
             (scale (camera-sprite-scale camera))
             (flag-scale (* *flag-enlargement* (or scale *overview-flag-scale*)))
             (origin-x (- (* 0.5f0 (float *window-width* 1f0)) (* zoom (camera-x camera))))
             (origin-y (- (* 0.5f0 (float *window-height* 1f0)) (* zoom (camera-y camera))))
             (cell (float (atlas-cell atlas) 1f0))
             (cell-u (/ cell (atlas-width atlas)))
             (cell-v (/ cell (atlas-height atlas)))
             (flag-u (/ (float flag-width 1f0) (atlas-width atlas)))
             (flag-v (/ (float flag-height 1f0) (atlas-height atlas)))
             (eighth (/ (float pi 1f0) 4f0)))
        (rlgl:set-texture (raylib:texture-id (atlas-texture atlas)))
        (rlgl:begin 7)                  ; RL_QUADS
        (loop for regiment across (battle-regiments battle)
              for i = (regiment-bearer regiment)
              when (>= i 0)
                do (let* ((px (aref prev-xs i)) (py (aref prev-ys i))
                          (x (+ origin-x (* zoom (+ px (* alpha (- (aref xs i) px))))))
                          (y (+ origin-y (* zoom (+ py (* alpha (- (aref ys i) py))))))
                          (pf (aref prev-facings i))
                          (facing (+ pf (* alpha (wrap-angle (- (aref facings i) pf)))))
                          (direction (mod (round facing eighth) 8))
                          (mirror (eql 1 (svref *direction-mirrored* direction)))
                          ;; Porteur à cheval : sa hampe part de la selle.
                          (pole-y (if (getf (stats-loadout (regiment-stats regiment)) :mount)
                                      (- y (* zoom *horse-seat*))
                                      y))
                          ;; Le drapeau touche la hampe, sous la pointe dorée.
                          (voxel (voxel-bearer-p regiment atlas))
                          (pole-left (if scale
                                         (fround (bearer-pole-top x pole-y facing zoom voxel))
                                         (fround x)))
                          (top (if scale
                                   (fround (+ (nth-value 1 (bearer-pole-top x pole-y facing zoom voxel))
                                              (* zoom (bearer-finial-length voxel))))
                                   (fround (- y (* zoom *overview-flag-height*)))))
                          (w (* flag-scale flag-width))
                          (left (if mirror (- pole-left w) (+ pole-left flag-scale)))
                          (right (+ left w))
                          (bottom (+ top (* flag-scale flag-height)))
                          (u-left (* cell-u (flag-state regiment)))
                          (u-right (+ u-left flag-u))
                          (u0 (if mirror u-right u-left))
                          (u1 (if mirror u-left u-right))
                          (v0 (* cell-v flag-row))
                          (v1 (+ v0 flag-v))
                          (mask-v0 (+ v0 cell-v))
                          (mask-v1 (+ mask-v0 flag-v))
                          (color (side-color (regiment-side regiment))))
                     (flet ((quad (red green blue tv0 tv1)
                              (rlgl:color-4ub red green blue 255)
                              (rlgl::texcoord-2f u0 tv0) (rlgl:vertex-2f left top)
                              (rlgl::texcoord-2f u0 tv1) (rlgl:vertex-2f left bottom)
                              (rlgl::texcoord-2f u1 tv1) (rlgl:vertex-2f right bottom)
                              (rlgl::texcoord-2f u1 tv0) (rlgl:vertex-2f right top)))
                       (quad 255 255 255 v0 v1)
                       (quad (first color) (second color) (third color) mask-v0 mask-v1))
                     ;; L'emblème de l'arme, au centre du tissu déployé.
                     (let ((look (regiment-weapon-look regiment)))
                       (when (and emblem-row (<= 1 look emblem-frames) (< (flag-state regiment) 3))
                         (let* ((e-left (+ left (* flag-scale (first *emblem-offset*))))
                                (e-top (+ top (* flag-scale (second *emblem-offset*))))
                                (e-size (* flag-scale emblem-size))
                                (e-u-left (* cell-u (1- look)))
                                (e-u-right (+ e-u-left (/ (float emblem-size 1f0) (atlas-width atlas))))
                                (e-v0 (* cell-v emblem-row))
                                (e-v1 (+ e-v0 (/ (float emblem-size 1f0) (atlas-height atlas))))
                                (e-u0 (if mirror e-u-right e-u-left))
                                (e-u1 (if mirror e-u-left e-u-right)))
                           (rlgl:color-4ub 255 255 255 255)
                           (rlgl::texcoord-2f e-u0 e-v0) (rlgl:vertex-2f e-left e-top)
                           (rlgl::texcoord-2f e-u0 e-v1) (rlgl:vertex-2f e-left (+ e-top e-size))
                           (rlgl::texcoord-2f e-u1 e-v1) (rlgl:vertex-2f (+ e-left e-size) (+ e-top e-size))
                           (rlgl::texcoord-2f e-u1 e-v0) (rlgl:vertex-2f (+ e-left e-size) e-top))))))
        (rlgl:end)
        (rlgl:set-texture 0))))))
