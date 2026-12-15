(in-package #:rogue-company)

;;; Atlas des soldats : assets/atlas.png et assets/atlas.sexp, construits par
;;; scripts/build-atlas.lisp à partir de assets/overlays/ (morceaux des soldats,
;;; drapeau, carré blanc). Chaque surimpression occupe deux rangées : ses
;;; images en colonnes, puis leurs masques de couleur de camp, dessinés
;;; par-dessus et teintés. Les morceaux qui ont une direction en ont cinq
;;; (est, sud-est, sud, nord-est, nord) : sud-ouest, ouest et nord-ouest sont
;;; les miroirs de sud-est, est et nord-est.
;;;
;;; Sous cette grille, les planches de voxelite (scripts/build-atlas.lisp) : un
;;; modèle .vxl rendu sous 16 directions × les images de ses clips, chaque image
;;; rognée et rangée, suivie de son masque de camp (voir VOXEL-SHEET).
;;;
;;; La texture vit dans le GPU : elle se charge sur le thread principal, au
;;; premier dessin. RELOAD-ATLAS la recharge après une reconstruction.

(defparameter *atlas-directory* (asdf:system-relative-pathname :rogue-company "assets/"))

(defclass atlas ()
  ((texture :initarg :texture :reader atlas-texture)
   (cell :initarg :cell :reader atlas-cell :documentation "Côté d'une case, en pixels.")
   (width :initarg :width :reader atlas-width)
   (height :initarg :height :reader atlas-height)
   (overlays :initarg :overlays :reader atlas-overlays
             :documentation "Plist surimpression -> (rangée images largeur hauteur).")
   (sheets :initarg :sheets :initform nil :reader atlas-sheets
           :documentation "Plist nom -> VOXEL-SHEET.")))

(defun atlas-sheet (atlas name)
  "La planche de voxelite NAME (:piquier…), ou NIL."
  (getf (atlas-sheets atlas) name))

(defvar *atlas* nil "Atlas chargé, ou NIL avant le premier dessin.")

;;; Clips d'une planche de voxelite, dans l'ordre de VOXEL-SHEET-CLIPS.
(defconstant +clip-repos+ 0)
(defconstant +clip-marche+ 1)
(defconstant +clip-garde-pique+ 2)
(defconstant +clip-attaque-pique+ 3)
(defconstant +clip-garde-epee+ 4)
(defconstant +clip-attaque-epee+ 5)
(defconstant +clip-etourdi+ 6)
(defconstant +clip-mort+ 7)
(defconstant +clip-marche-pique+ 8)
;;; Arquebusier (et mousquetaire) : en joue debout, à genoux et courbé, coup de
;;; feu dans chacune, abaisser, recharger, relever en joue ou à l'épaule.
(defconstant +clip-joue+ 9)
(defconstant +clip-tir+ 10)
(defconstant +clip-abaisse+ 11)
(defconstant +clip-recharge+ 12)
(defconstant +clip-releve+ 13)
(defconstant +clip-epaule+ 14)
(defconstant +clip-joue-genou+ 15)
(defconstant +clip-joue-courbe+ 16)
(defconstant +clip-tir-genou+ 17)
(defconstant +clip-tir-courbe+ 18)
(defconstant +voxel-clip-slots+ 64
  "Deux entiers par clip : jusqu'à 32 clips (le type (simple-array fixnum (64)) le répète).")
(defparameter *voxel-clip-names*
  #(:repos :marche :garde-pique :attaque-pique :garde-epee :attaque-epee :etourdi :mort
    :marche-pique :joue :tir :abaisse :recharge :releve :epaule :joue-genou :joue-courbe
    :tir-genou :tir-courbe))

(defstruct (voxel-sheet (:constructor %make-voxel-sheet))
  "Planche de voxelite dans l'atlas. FRAMES : 6 entiers par case (colonne × ROWS
+ rangée) : x, y, largeur, hauteur du rectangle dans l'atlas (largeur nulle :
case vide), puis sa place dans une case de CELL pixels. ANCHOR : le pixel de la
case où le sol croise l'axe du modèle. MASK-DY : le masque de camp d'un
rectangle est MASK-DY pixels plus bas. CLIPS : pour chaque clip de
*VOXEL-CLIP-NAMES*, première colonne et nombre d'images (0 : absent). Rangée 0 :
de face (le soldat regarde vers le bas de l'écran), puis tout le tour, de
22,5° en 22,5°, en le voyant par sa droite."
  (frames (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (rows 16 :type fixnum)
  (anchor-x 0 :type fixnum)
  (anchor-y 0 :type fixnum)
  (mask-dy 0 :type fixnum)
  (clips (make-array +voxel-clip-slots+ :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (64))))

(defun make-voxel-sheet (description)
  "VOXEL-SHEET d'une entrée :sheets de atlas.sexp."
  (destructuring-bind (&key rows anchor mask-dy animations frames &allow-other-keys) description
    (let ((flat (make-array (* 6 (length frames)) :element-type 'fixnum))
          (clips (make-array +voxel-clip-slots+ :element-type 'fixnum :initial-element 0)))
      (loop for frame across frames for k from 0
            do (loop for v in frame for j from 0 do (setf (aref flat (+ (* 6 k) j)) v)))
      (loop for name across *voxel-clip-names* for k from 0
            for entry = (assoc name animations)
            when entry
              do (setf (aref clips (* 2 k)) (second entry)
                       (aref clips (1+ (* 2 k))) (third entry)))
      (%make-voxel-sheet :frames flat :rows rows :anchor-x (first anchor) :anchor-y (second anchor)
                         :mask-dy mask-dy :clips clips))))

(defvar *atlas-stale* nil
  "Vrai quand l'atlas chargé doit être relu : ce fichier vient d'être rechargé,
et le format de sa description a pu changer.")
(setf *atlas-stale* t)

(defun read-atlas-description ()
  (with-open-file (in (merge-pathnames "atlas.sexp" *atlas-directory*))
    (with-standard-io-syntax
      (let ((*read-eval* nil)) (read in)))))

(defun load-atlas ()
  (let* ((description (read-atlas-description))
         (texture (raylib:load-texture
                   (namestring (merge-pathnames "atlas.png" *atlas-directory*)))))
    (when (zerop (raylib:texture-id texture))
      (error "Impossible de charger ~aatlas.png" *atlas-directory*))
    (make-instance 'atlas
                   :texture texture
                   :cell (getf description :cell)
                   :width (raylib:texture-width texture)
                   :height (raylib:texture-height texture)
                   :sheets (loop for (name . properties) in (getf description :sheets)
                                 append (list name (make-voxel-sheet properties)))
                   :overlays (loop for (name . properties) in (getf description :overlays)
                                   append (list name
                                                (list (getf properties :row)
                                                      (getf properties :frames)
                                                      (getf properties :width)
                                                      (getf properties :height)))))))

(defun ensure-atlas ()
  "L'atlas, chargé au premier appel et relu après un rechargement de ce
fichier. Thread principal seulement."
  (when (and *atlas* *atlas-stale*)
    (raylib:unload-texture (atlas-texture *atlas*))
    (setf *atlas* nil))
  (setf *atlas-stale* nil)
  (or *atlas* (setf *atlas* (load-atlas))))

(defun reload-atlas ()
  "Recharge l'atlas après scripts/build-atlas.lisp. Thread principal seulement."
  (when *atlas*
    (raylib:unload-texture (atlas-texture *atlas*))
    (setf *atlas* nil))
  (ensure-atlas))

(defun atlas-overlay (atlas name)
  "Rangée, nombre d'images, largeur et hauteur de la surimpression NAME, ou NIL."
  (values-list (getf (atlas-overlays atlas) name)))

(defparameter *direction-strips* #(0 1 2 1 0 3 4 3)
  "Pour chacune des 8 directions (est, sud-est, sud, sud-ouest, ouest,
nord-ouest, nord, nord-est), le numéro de la direction stockée qui la dessine.")

(defparameter *direction-mirrored* #(0 0 0 1 1 1 0 0)
  "1 si la direction se dessine en miroir de sa direction stockée.")
