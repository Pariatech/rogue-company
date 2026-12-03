(in-package #:rogue-company/tests)

(def-suite cases :description "Cases d'un régiment : gravité, déplacements, dormance.")
(in-suite cases)

;;; Un régiment de piquiers seul, sur 4 files de 3 rangs. Chaque soldat porte
;;; son étiquette (son rang dans la plage de départ + 1) dans ses points de vie.

(defun lone-regiment (count)
  (let* ((b (rogue-company::make-battle :seed 1))
         (r (rogue-company::add-regiment b (rogue-company::dotation-stats :pikemen) count
                                         :ranks 3))
         (so (rogue-company::battle-soldiers b)))
    (dotimes (k count)
      (setf (aref (rogue-company::soldiers-hp so) (+ (rogue-company::regiment-start r) k))
            (float (1+ k))))
    (values b r so)))

(defun file-labels (r so file)
  "(rang étiquette) des soldats de la file FILE, dans l'ordre de la plage."
  (loop for i from (rogue-company::regiment-start r) below (rogue-company::regiment-end r)
        when (= file (aref (rogue-company::soldiers-file so) i))
          collect (list (aref (rogue-company::soldiers-rank so) i)
                        (round (aref (rogue-company::soldiers-hp so) i)))))

(defun sorted-by-case-p (r so)
  (loop for i from (1+ (rogue-company::regiment-start r)) below (rogue-company::regiment-end r)
        always (< (rogue-company::soldier-case r so (1- i))
                  (rogue-company::soldier-case r so i))))

(defun make-arquebusier (b r so i)
  "Le soldat I devient arquebusier, et sa case attend une arquebuse."
  (let ((index (rogue-company::loadout-index b (rogue-company::dotation-stats :arquebusiers))))
    (setf (aref (rogue-company::soldiers-loadout so) i) index
          (svref (rogue-company::regiment-case-weapons r) (rogue-company::soldier-case r so i))
          :arquebus)))

(defun case-of (r rank file)
  (rogue-company::case-index r rank file))

(test layout-gives-cases
  "12 piquiers sur 3 rangs : 4 files pleines, toutes les cases attendent la pique."
  (multiple-value-bind (b r so) (lone-regiment 12)
    (declare (ignore b))
    (is (= 4 (rogue-company::regiment-case-files r)))
    (is (equal '((0 1) (1 5) (2 9)) (file-labels r so 0)))
    (is (eq :pike (svref (rogue-company::regiment-case-weapons r) (case-of r 2 3))))
    (is (sorted-by-case-p r so))))

(test gravity-pulls-the-same-weapon
  "Le piquier de tête meurt : l'arquebusier derrière lui reste dans sa case,
le piquier du rang suivant passe devant lui."
  (multiple-value-bind (b r so) (lone-regiment 12)
    (let ((start (rogue-company::regiment-start r)))
      (make-arquebusier b r so (+ start 4))
      (rogue-company::remove-soldier r so start)
      (is (equal '((0 9) (1 5)) (file-labels r so 0)))
      (is (sorted-by-case-p r so)))))

(test move-to-another-rectangle-leaves-a-dormant-case
  "10 piquiers : les cases (2, 0) et (2, 3) sont vides. Le soldat de tête de la
file 3 part en (2, 3), d'un autre rectangle : sa case dort, la file n'avance pas."
  (multiple-value-bind (b r so) (lone-regiment 10)
    (declare (ignore b))
    (is (equal '((0 4) (1 8)) (file-labels r so 3)))
    (setf (aref (rogue-company::regiment-case-rectangles r) (case-of r 2 3)) 1)
    (rogue-company::set-move r 0 (+ (rogue-company::regiment-start r) 3) (case-of r 2 3))
    (is (= 1 (rogue-company::move-soldiers r so 1)))
    (is (equal '((1 8) (2 4)) (file-labels r so 3)))
    (is (= 1 (sbit (rogue-company::regiment-case-dormant r) (case-of r 0 3))))
    (is (sorted-by-case-p r so))))

(test move-within-the-rectangle-settles-the-file
  "Le même déplacement dans son rectangle : sa case reste éveillée, la file
avance, et lui s'arrête derrière le dernier."
  (multiple-value-bind (b r so) (lone-regiment 10)
    (declare (ignore b))
    (rogue-company::set-move r 0 (+ (rogue-company::regiment-start r) 3) (case-of r 2 3))
    (is (= 1 (rogue-company::move-soldiers r so 1)))
    (is (equal '((0 8) (1 4)) (file-labels r so 3)))
    (is (zerop (sbit (rogue-company::regiment-case-dormant r) (case-of r 0 3))))
    (is (sorted-by-case-p r so))))

(test one-soldier-per-case
  "Deux soldats vers la même case vide : seul le premier y va. Vers la case
d'un soldat qui reste : sauté."
  (multiple-value-bind (b r so) (lone-regiment 10)
    (declare (ignore b))
    (let ((start (rogue-company::regiment-start r)))
      (setf (aref (rogue-company::regiment-case-rectangles r) (case-of r 2 0)) 1)
      (rogue-company::set-move r 0 start (case-of r 2 0))
      (rogue-company::set-move r 1 (+ start 3) (case-of r 2 0))
      (rogue-company::set-move r 2 (+ start 1) (case-of r 1 1))
      (is (= 1 (rogue-company::move-soldiers r so 3)))
      (is (equal '((1 5) (2 1)) (file-labels r so 0)))
      (is (equal '((0 4) (1 8)) (file-labels r so 3)))
      (is (equal '((0 2) (1 6) (2 9)) (file-labels r so 1)))
      (is (sorted-by-case-p r so)))))

(test soldiers-can-swap-cases
  "Deux soldats qui échangent leurs cases : chacun quitte la case que l'autre
vise, les deux déplacements sont valides."
  (multiple-value-bind (b r so) (lone-regiment 12)
    (declare (ignore b))
    (let ((start (rogue-company::regiment-start r)))
      (rogue-company::set-move r 0 start (case-of r 0 1))
      (rogue-company::set-move r 1 (1+ start) (case-of r 0 0))
      (is (= 2 (rogue-company::move-soldiers r so 2)))
      (is (equal '((0 2) (1 5) (2 9)) (file-labels r so 0)))
      (is (equal '((0 1) (1 6) (2 10)) (file-labels r so 1)))
      (is (sorted-by-case-p r so)))))
