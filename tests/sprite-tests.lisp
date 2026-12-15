(in-package #:rogue-company/tests)

;;; Planches de voxelite dans l'atlas (sprites.lisp), sans fenêtre.

(def-suite sprites :description "Planches de voxelite : description et directions.")
(in-suite sprites)

(defun check-voxel-sheet (description name clip-names)
  "Planche NAME de l'atlas : 16 rangées, une case par colonne et rangée, chaque
clip de CLIP-NAMES dans ses colonnes, rectangles sous la grille des surimpressions."
  (let* ((entry (rest (assoc name (getf description :sheets))))
         (sheet (rogue-company::make-voxel-sheet entry))
         (frames (rogue-company::voxel-sheet-frames sheet))
         (clips (rogue-company::voxel-sheet-clips sheet)))
    (is (= 16 (rogue-company::voxel-sheet-rows sheet)))
    (is (= (* 6 16 (getf entry :columns)) (length frames)))
    (dolist (clip clip-names)
      (let ((k (position clip rogue-company::*voxel-clip-names*)))
        (is (plusp (aref clips (1+ (* 2 k)))) "~a : pas de clip ~a" name clip)
        (is (<= (+ (aref clips (* 2 k)) (aref clips (1+ (* 2 k)))) (getf entry :columns)))))
    ;; Rectangles sous la grille des surimpressions, masque compris.
    (let ((grid (* (getf description :cell) 2 (length (getf description :overlays)))))
      (loop for k from 0 below (length frames) by 6
            when (plusp (aref frames (+ k 2)))
              do (is (>= (aref frames (1+ k)) grid))))))

(test atlas-has-the-voxel-sheets
  (let ((description (rogue-company::read-atlas-description)))
    (check-voxel-sheet description :piquier
                       '(:repos :marche :garde-pique :attaque-pique :garde-epee :attaque-epee
                         :etourdi :mort :marche-pique))
    (check-voxel-sheet description :porte-enseigne '(:repos :marche :etourdi :mort))
    (check-voxel-sheet description :porte-enseigne-arquebusier '(:repos :marche :etourdi :mort))
    (check-voxel-sheet description :arquebusier
                       '(:repos :marche :garde-epee :attaque-epee :etourdi :mort :joue :tir
                         :abaisse :recharge :releve :epaule :joue-genou :joue-courbe
                         :tir-genou :tir-courbe))))

(test voxel-rows-follow-the-facing
  ;; Rangée 0 : vers le bas de l'écran ; 4 : vers l'est ; 8 : vers le haut ; 12 : l'ouest.
  (is (= 0 (rogue-company::voxel-row (* 0.5f0 pi))))
  (is (= 4 (rogue-company::voxel-row 0f0)))
  (is (= 8 (rogue-company::voxel-row (* -0.5f0 pi))))
  (is (= 12 (rogue-company::voxel-row (float pi 1f0))))
  (is (= 3 (rogue-company::voxel-row (/ pi 8)))))
