(in-package #:rogue-company/tests)

;;; Planches de voxelite dans l'atlas (sprites.lisp), sans fenêtre.

(def-suite sprites :description "Planches de voxelite : description et directions.")
(in-suite sprites)

(test atlas-has-the-piquier-sheet
  (let* ((description (rogue-company::read-atlas-description))
         (entry (rest (assoc :piquier (getf description :sheets))))
         (sheet (rogue-company::make-voxel-sheet entry))
         (frames (rogue-company::voxel-sheet-frames sheet))
         (clips (rogue-company::voxel-sheet-clips sheet)))
    (is (= 16 (rogue-company::voxel-sheet-rows sheet)))
    (is (= (* 6 16 (getf entry :columns)) (length frames)))
    ;; Chaque clip attendu est là, dans les colonnes de la planche.
    (loop for k below (length rogue-company::*voxel-clip-names*)
          do (is (plusp (aref clips (1+ (* 2 k)))))
             (is (<= (+ (aref clips (* 2 k)) (aref clips (1+ (* 2 k)))) (getf entry :columns))))
    ;; Rectangles sous la grille des surimpressions, masque compris.
    (let ((grid (* (getf description :cell) 2 (length (getf description :overlays)))))
      (loop for k from 0 below (length frames) by 6
            when (plusp (aref frames (+ k 2)))
              do (is (>= (aref frames (1+ k)) grid))))))

(test voxel-rows-follow-the-facing
  ;; Rangée 0 : vers le bas de l'écran ; 4 : vers l'est ; 8 : vers le haut ; 12 : l'ouest.
  (is (= 0 (rogue-company::voxel-row (* 0.5f0 pi))))
  (is (= 4 (rogue-company::voxel-row 0f0)))
  (is (= 8 (rogue-company::voxel-row (* -0.5f0 pi))))
  (is (= 12 (rogue-company::voxel-row (float pi 1f0))))
  (is (= 3 (rogue-company::voxel-row (/ pi 8)))))
