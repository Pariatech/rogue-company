(in-package #:rogue-company)

;;; Déploiement : avant une bataille contre l'IA, la simulation attend (tick 0)
;;; et le joueur place ses régiments dans sa zone (DEPLOY-ZONE), de son côté du
;;; champ. Ses ordres (marche, ligne, halte, groupes, formations, exercice) s'y
;;; appliquent aussitôt : après chacun, l'ordre (:deploy indices x0 y0 x1 y1)
;;; ramène chaque formation dans la zone et y pose ses soldats, à l'arrêt
;;; (DEPLOY-REGIMENTS). Inscrit au journal au tick 0, il se rejoue avant le
;;; premier tick. La bataille commence par le bouton ou Entrée (battle-scene.lisp).

(defparameter *deploy-front* 30f0
  "Distance, en mètres, du centre du champ au bord avant de la zone de déploiement.")

(defparameter *deploy-margin* 8f0
  "Marge, en mètres, entre la zone de déploiement et les bords du champ.")

(defun battle-half-size (battle)
  "Demi-côté du champ de BATTLE, en mètres (centré sur l'origine)."
  (let ((grid (battle-grid battle)))
    (* 0.5f0 (grid-columns grid) (grid-cell-size grid))))

(defun deploy-zone (battle side)
  "Zone de déploiement du camp SIDE : (x0 y0 x1 y1), de son côté du champ (celui
où sont ses régiments), jusqu'à *DEPLOY-FRONT* du centre."
  (let* ((half (- (battle-half-size battle) *deploy-margin*))
         (soldiers (battle-soldiers battle))
         (sx (loop for regiment across (battle-regiments battle)
                   when (and (= (regiment-side regiment) side) (plusp (regiment-alive regiment)))
                     sum (regiment-centroid regiment soldiers))))
    (if (minusp sx)
        (list (- half) (- half) (- *deploy-front*) half)
        (list *deploy-front* (- half) half half))))

(defun deploy-regiments (battle indices x0 y0 x1 y1)
  "Pose chaque régiment vivant de INDICES à sa place : sa formation ramenée dans
la zone X0 Y0 X1 Y1, ses soldats à leurs emplacements, tournés vers son front,
à l'arrêt."
  (let ((soldiers (battle-soldiers battle)))
    (dolist (k indices)
      (let* ((regiment (aref (battle-regiments battle) k))
             (formation (regiment-formation regiment)))
        (when (plusp (regiment-alive regiment))
          (let ((x (max (float x0 1f0) (min (float x1 1f0) (formation-x formation))))
                (y (max (float y0 1f0) (min (float y1 1f0) (formation-y formation))))
                (facing (formation-facing formation)))
            (setf (formation-x formation) x
                  (formation-y formation) y
                  (regiment-orders regiment) (list :move x y facing)
                  (regiment-holding-p regiment) nil
                  (regiment-reform-pending-p regiment) nil
                  (regiment-slots-dirty-p regiment) t)
            (layout-regiment regiment soldiers)
            (update-regiment-slots regiment soldiers)
            (loop for i from (regiment-start regiment) below (regiment-end regiment)
                  do (setf (aref (soldiers-x soldiers) i) (aref (soldiers-slot-x soldiers) i)
                           (aref (soldiers-y soldiers) i) (aref (soldiers-slot-y soldiers) i)
                           (aref (soldiers-prev-x soldiers) i) (aref (soldiers-x soldiers) i)
                           (aref (soldiers-prev-y soldiers) i) (aref (soldiers-y soldiers) i)
                           (aref (soldiers-facing soldiers) i) (wrap-angle facing)
                           (aref (soldiers-prev-facing soldiers) i) (wrap-angle facing)
                           (aref (soldiers-walking soldiers) i) 0))))))))

(defun deploy-order (battle zone)
  "L'ordre :DEPLOY de tous les régiments commandables du joueur dans ZONE."
  (list* :deploy
         (loop for regiment across (battle-regiments battle)
               when (commandable-p regiment) collect (regiment-index regiment))
         zone))

;;; Bouton « Commencer la bataille », en haut au centre

(defparameter *deploy-button-label* "Commencer la bataille (Entrée)")

(defmacro with-deploy-button ((x y width height) &body body)
  (let ((size (gensym)))
    `(let* ((,size (text-size 20))
            (,width (+ (measure-text *deploy-button-label* ,size) 28))
            (,height (+ ,size 14))
            (,x (- (floor *window-width* 2) (floor ,width 2)))
            (,y (+ 12 (text-size 20) 34)))
       ,@body)))

(defun deploy-button-hit-p (mx my)
  (with-deploy-button (x y width height)
    (and (<= x mx (+ x width)) (<= y my (+ y height)))))

(defparameter *deploy-zone-color* '(120 200 255 35))
(defparameter *deploy-edge-color* '(120 200 255 160))

(defun draw-deploy-zone (zone camera)
  "La zone de déploiement, teintée, et ses bords."
  (destructuring-bind (x0 y0 x1 y1) zone
    (multiple-value-bind (sx0 sy0) (world->screen camera x0 y0)
      (multiple-value-bind (sx1 sy1) (world->screen camera x1 y1)
        (draw-rectangle (min sx0 sx1) (min sy0 sy1) (abs (- sx1 sx0)) (abs (- sy1 sy0))
                        *deploy-zone-color*)
        (draw-line sx0 sy0 sx1 sy0 *deploy-edge-color*)
        (draw-line sx1 sy0 sx1 sy1 *deploy-edge-color*)
        (draw-line sx1 sy1 sx0 sy1 *deploy-edge-color*)
        (draw-line sx0 sy1 sx0 sy0 *deploy-edge-color*)))))

(defun draw-deploy-banner ()
  "Titre du déploiement et bouton pour commencer."
  (let ((size (text-size 24)))
    (draw-text-centered "Déploiement : placez vos régiments dans la zone bleue"
                        (floor *window-width* 2) 12 size :white))
  (with-deploy-button (x y width height)
    (let ((hover (and (<= x (mouse-x) (+ x width)) (<= y (mouse-y) (+ y height)))))
      (draw-rectangle x y width height (if hover '(170 130 50 240) '(120 90 30 230)))
      (draw-text *deploy-button-label* (+ x 14) (+ y 7) (text-size 20) :white))))
