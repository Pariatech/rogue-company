(in-package #:rogue-company)

;;; Ciblage par soldat (étape 3 de la refonte des régiments). Chaque soldat
;;; choisit sa cible avec les armes de sa propre dotation (SOLDIER-STATS) ; le
;;; régiment ne fournit plus qu'une intention, le régiment ennemi que vise son
;;; ordre d'attaque, et un cadre : débandade, carré, front de la formation,
;;; tireurs en mêlée.
;;;
;;; Mêlée (ACQUIRE-TARGETS, phase 1 du combat) : parmi les ennemis à portée de
;;; l'arme, dans la grille spatiale, le plus proche de bord à bord, celui du
;;; régiment visé compté plus près de *TARGET-INTENT-BONUS*. La portée ne se
;;; corrige pas : un soldat ne vise jamais hors de portée.
;;;
;;; Rien d'autre ne corrige la distance : l'arrêt au contact et le serrage
;;; (MOVE-TOWARD-SLOTS, CLOSE-IN) se règlent sur la distance à la cible, qui
;;; doit rester celle de l'homme d'en face. Essayés puis écartés : répartir les
;;; coups sur les ennemis les moins visés (le piquier du premier rang visait le
;;; deuxième rang ennemi, la formation serrait l'ennemi pour l'atteindre ;
;;; l'ordre lâche répartit déjà les siens, LOOSEN-FORMATION) et garder sa cible
;;; du tick précédent (après une mort, l'indice gardé désigne un autre homme,
;;; plus loin) : tous deux cassaient le contact des piques. Le choix de l'arme
;;; et le contact se lisent sur l'ennemi le plus proche, pas sur la cible.
;;;
;;; Tir (SHOT-TARGET, appelé par FIRE-SHOTS au moment du coup) : chaque tireur
;;; prend sa cible parmi les soldats exposés (deux premiers rangs) des régiments
;;; ennemis à sa portée, devant sa formation ; le régiment visé passe devant
;;; (*FIRE-INTENT-BONUS*). Le drill décide toujours qui tire et quand.

(defparameter *target-intent-bonus* 0.5f0
  "Mêlée : mètres retirés à la distance d'un ennemi du régiment que vise l'ordre
d'attaque : à portée égale, le soldat frappe le régiment désigné.")

(defparameter *fire-intent-bonus* 10f0
  "Tir : mètres retirés à la distance d'un soldat du régiment que vise l'ordre
d'attaque : le tireur ne le délaisse que pour un ennemi bien plus près.")

(defparameter *shot-draws* 3
  "Tir : soldats exposés tirés au hasard dans chaque régiment candidat ; le plus
proche à portée compte (de biais, les plus éloignés sont hors de portée).")

(defun intent-regiment (regiment)
  "Indice du régiment ennemi que vise l'ordre d'attaque de REGIMENT, ou -1."
  (let ((orders (regiment-orders regiment)))
    (if (eq (first orders) :attack) (second orders) -1)))

(defun melee-reaches (attack)
  "Portée minimale et maximale de ATTACK, ou NIL si elle ne frappe pas en mêlée."
  (when (eq (attack-kind attack) :melee)
    (values (attack-min-reach attack) (attack-reach attack))))

(defun melee-search (stats)
  "Plus grande portée de mêlée des armes de STATS, -1 si aucune ne frappe en mêlée."
  (flet ((reach (attack)
           (if (eq (attack-kind attack) :melee) (attack-reach attack) -1f0)))
    (max (reach (stats-primary stats)) (reach (stats-secondary stats)))))

(defun regiment-melee-search (regiment loadouts soldier-loadouts)
  "Plus grande portée de mêlée des soldats de REGIMENT, -1 si aucun ne frappe en mêlée."
  (let ((search -1f0) (last -1))
    (loop for i from (regiment-start regiment) below (regiment-end regiment)
          do (let ((loadout (aref soldier-loadouts i)))
               (unless (= loadout last)
                 (setf last loadout
                       search (max search (melee-search (aref loadouts loadout)))))))
    search))

;;; 1. Ciblage de mêlée

(defun acquire-targets (battle regiment)
  "Phase 1 pour les soldats de REGIMENT : arme en main, cible et minuteries,
chacun selon sa dotation. N'écrit que dans les cases de ces soldats, et compte
les engagés, et ceux du premier rang qui sont au contact (ennemi le plus proche
à la distance d'arrêt)."
  (declare (optimize (speed 3) (safety 1)))
  (let* ((soldiers (battle-soldiers battle))
         (grid (battle-grid battle))
         (loadouts (battle-loadouts battle))
         (soldier-loadouts (soldiers-loadout soldiers))
         (side (regiment-side regiment))
         (start (regiment-start regiment))
         (end (regiment-end regiment))
         (targets (soldiers-target soldiers))
         (owners (soldiers-regiment soldiers))
         (weapons (soldiers-weapon soldiers))
         (switch-timers (soldiers-switch-timer soldiers))
         (cooldowns (soldiers-cooldown soldiers))
         (calms (soldiers-calm soldiers))
         (max-radius (battle-max-radius battle))
         (closed-distance (+ (regiment-hold-distance regiment) *closed-margin*))
         (intent (intent-regiment regiment))
         (intent-bonus (the single-float *target-intent-bonus*))
         ;; Rang de chaque soldat : seul le premier compte au contact (poussée,
         ;; arrêt).
         (ranks (soldiers-rank soldiers))
         ;; Une arme longue ne vise que devant sa formation (flanks.lisp).
         (front-x (cos (formation-facing (regiment-formation regiment))))
         (front-y (sin (formation-facing (regiment-formation regiment))))
         (front-cos (the single-float *front-cos*))
         ;; Tireurs en mêlée : tous tirent l'épée, même sans ennemi à portée.
         (in-melee (regiment-in-melee-p regiment))
         ;; En carré, chacun vise devant le côté du bloc le plus proche de sa
         ;; place, et les soldats du bord sont au contact (formation.lisp).
         (square-depth (if (regiment-square-p regiment) (max 1 (regiment-depth regiment)) 0))
         (square-files (formation-files (regiment-formation regiment)
                                        (max 1 (regiment-alive regiment))))
         (soldier-files (soldiers-file soldiers))
         (search (regiment-melee-search regiment loadouts soldier-loadouts))
         ;; Personne n'a de cible : aucune arme de mêlée, débandade, ou aucun
         ;; ennemi assez près du régiment.
         (idle (or (< (the single-float search) 0f0)
                   (regiment-routed-p regiment)
                   (not (enemy-within-p battle regiment
                                        (+ (the single-float search) (* 2f0 max-radius))))))
         (return-ticks *primary-return-ticks*)
         ;; Armes de la dotation en cours, recalculées quand elle change.
         (loadout -1)
         (primary nil) (secondary nil)
         (p-usable nil) (p-returns nil) (s-usable nil) (draw nil)
         (p-min 0f0) (p-reach -1f0) (s-reach -1f0) (reach -1f0)
         (engaged 0)
         (closed 0))
    (declare (type fixnum side start end engaged closed square-depth square-files intent
                   loadout return-ticks)
             (type vector loadouts)
             (type fixnum-array soldier-files soldier-loadouts owners)
             (type single-float front-x front-y front-cos closed-distance
                   intent-bonus p-min p-reach s-reach reach)
             (type fixnum-array targets weapons switch-timers cooldowns calms ranks)
             (type single-float max-radius))
    ;; Minuteries : elles avancent même sans ennemi.
    (loop for i of-type fixnum from start below end
          do (when (plusp (aref switch-timers i)) (decf (aref switch-timers i)))
             (when (plusp (aref cooldowns i)) (decf (aref cooldowns i))))
    (let ((xs (soldiers-x soldiers)) (ys (soldiers-y soldiers))
          (radii (soldiers-radius soldiers))
          (sides (soldiers-side soldiers))
          (columns (grid-columns grid))
          (cell-size (grid-cell-size grid))
          (cell-start (grid-cell-start grid))
          (sorted (grid-sorted grid))
          (soldier-cell (grid-soldier-cell grid)))
      (declare (type float-array xs ys radii)
               (type fixnum-array sides cell-start sorted soldier-cell)
               (type fixnum columns)
               (type single-float cell-size))
      (loop for i of-type fixnum from start below end
            do (unless (= loadout (aref soldier-loadouts i))
                 (setf loadout (aref soldier-loadouts i))
                 (let ((stats (aref loadouts loadout)))
                   (setf primary (stats-primary stats)
                         secondary (stats-secondary stats))
                   (multiple-value-bind (min max) (melee-reaches primary)
                     (setf p-usable (and max t)
                           p-min (if max (the single-float min) 0f0)
                           p-reach (if max (the single-float max) -1f0)))
                   (multiple-value-bind (min max) (melee-reaches secondary)
                     (declare (ignore min))
                     (setf s-usable (and max t)
                           s-reach (if max (the single-float max) -1f0)))
                   ;; Arme principale à reprendre après le contact : de mêlée, ou
                   ;; de tir (sans cible de mêlée, elle ne vise rien ici :
                   ;; shooting.lisp).
                   (setf p-returns (or p-usable (eq (attack-kind primary) :ranged))
                         draw (and s-usable in-melee (eq (attack-kind primary) :ranged))
                         reach (max p-reach s-reach))))
               (if (or idle (< reach 0f0))
                   ;; Personne à portée : pas de cible, et l'arme principale revient
                   ;; après le calme.
                   (progn
                     (setf (aref targets i) -1 (aref cooldowns i) -1)
                     (setf (aref calms i) (min 1000000 (1+ (aref calms i))))
                     (when (and (= 1 (aref weapons i)) p-returns
                                (>= (aref calms i) return-ticks))
                       (setf (aref weapons i) 0
                             (aref switch-timers i) (attack-ready-time primary))))
                   (let* ((xi (aref xs i)) (yi (aref ys i)) (ri (aref radii i))
                          (cell (aref soldier-cell i))
                          (row (floor cell columns))
                          (column (- cell (* row columns)))
                          (span (min 8 (the fixnum (ceiling (+ reach ri max-radius) cell-size))))
                          ;; Cible notée de chaque arme, et ennemi le plus proche.
                          (best-p -1) (best-p-score most-positive-single-float)
                          (best-s -1) (best-s-score most-positive-single-float)
                          (near-p most-positive-single-float)
                          (near-s most-positive-single-float)
                          (aim-x front-x) (aim-y front-y))
                     (declare (type single-float xi yi ri best-p-score best-s-score near-p near-s
                                    aim-x aim-y)
                              (type fixnum cell row column span best-p best-s))
                     (when (plusp square-depth)
                       (multiple-value-setq (aim-x aim-y)
                         (square-outward (formation-facing (regiment-formation regiment))
                                         square-depth square-files
                                         (aref ranks i) (aref soldier-files i))))
                     (loop for r of-type fixnum from (max 0 (- row span))
                             to (min (1- columns) (+ row span))
                           do (loop for c of-type fixnum from (max 0 (- column span))
                                      to (min (1- columns) (+ column span))
                                    do (let ((neighbour (+ (* r columns) c)))
                                         (declare (type fixnum neighbour))
                                         (loop for k of-type fixnum from (aref cell-start neighbour)
                                                 below (aref cell-start (1+ neighbour))
                                               do (let ((j (aref sorted k)))
                                                    (declare (type fixnum j))
                                                    (unless (= (aref sides j) side)
                                                      (let* ((dx (- (aref xs j) xi))
                                                             (dy (- (aref ys j) yi))
                                                             (center (sqrt (the (single-float 0f0)
                                                                                (+ (* dx dx) (* dy dy)))))
                                                             (d (- center ri (aref radii j)))
                                                             (score (if (= (aref owners j) intent)
                                                                        (- d intent-bonus)
                                                                        d)))
                                                        (declare (type single-float dx dy center d score))
                                                        (when (and (<= p-min d p-reach)
                                                                   (or (zerop p-min)
                                                                       (>= (+ (* dx aim-x) (* dy aim-y))
                                                                           (* front-cos center))))
                                                          (setf near-p (min near-p d))
                                                          (when (< score best-p-score)
                                                            (setf best-p j best-p-score score)))
                                                        (when (<= d s-reach)
                                                          (setf near-s (min near-s d))
                                                          (when (< score best-s-score)
                                                            (setf best-s j best-s-score score))))))))))
                     (setf (aref calms i)
                           (if (>= best-s 0) 0 (min 1000000 (1+ (aref calms i)))))
                     ;; Arme voulue : la secondaire contre un ennemi trop près pour
                     ;; la principale ; la principale sinon, reprise seulement
                     ;; après un moment sans ennemi au contact.
                     (let* ((weapon (aref weapons i))
                            (wanted (cond ((and (>= best-s 0) (< near-s p-min)) 1)
                                          (draw 1)
                                          ((>= best-p 0)
                                           (if (and (= weapon 1)
                                                    (< (aref calms i) return-ticks))
                                               1 0))
                                          ((>= best-s 0) 1)
                                          ((and (= weapon 1) p-returns
                                                (>= (aref calms i) return-ticks))
                                           0)
                                          (t weapon)))
                            (target (if (= wanted 0) best-p best-s)))
                       (declare (type fixnum weapon wanted target))
                       (unless (= wanted weapon)
                         (setf (aref weapons i) wanted
                               (aref switch-timers i)
                               (attack-ready-time (if (= wanted 0) primary secondary))))
                       (setf (aref targets i) target)
                       (if (< target 0)
                           (setf (aref cooldowns i) -1)
                           (progn
                             (incf engaged)
                             (when (and (if (plusp square-depth)
                                            (zerop (square-edge-depth square-depth square-files
                                                                      (aref ranks i)
                                                                      (aref soldier-files i)))
                                            (zerop (aref ranks i)))
                                        (<= (if (= wanted 0) near-p near-s) closed-distance))
                               (incf closed))))))))
      (setf (regiment-engaged regiment) engaged
            (regiment-closed regiment) closed))))

;;; 2. Cible d'un tireur

(defun shot-target (battle regiment i range)
  "Cible du tireur I de REGIMENT, de portée RANGE : un soldat exposé (dans les
deux premiers rangs de son régiment) à portée et devant la formation du tireur,
pris parmi *SHOT-DRAWS* tirés au hasard dans chaque régiment ennemi assez près ;
le plus proche, celui du régiment visé passant devant (*FIRE-INTENT-BONUS*).
Renvoie l'indice et la distance, ou -1. Tire au hasard avec le générateur de la
bataille."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum i) (type single-float range))
  (let* ((soldiers (battle-soldiers battle))
         (rng (battle-rng battle))
         (xs (soldiers-x soldiers)) (ys (soldiers-y soldiers))
         (ranks (soldiers-rank soldiers))
         (xi (aref xs i)) (yi (aref ys i))
         (facing (formation-facing (regiment-formation regiment)))
         (front-x (cos facing)) (front-y (sin facing))
         (cone (the single-float *fire-cos*))
         (intent (intent-regiment regiment))
         (bonus (the single-float *fire-intent-bonus*))
         (draws *shot-draws*)
         (best -1) (best-distance 0f0) (best-score most-positive-single-float))
    (declare (type float-array xs ys) (type fixnum-array ranks)
             (type single-float xi yi facing front-x front-y cone bonus best-distance best-score)
             (type fixnum intent draws best))
    (loop for other across (the vector (battle-regiments battle))
          do (when (and (/= (the fixnum (regiment-side other)) (the fixnum (regiment-side regiment)))
                        (plusp (the fixnum (regiment-alive other)))
                        (not (regiment-routed-p other))
                        ;; Boîte du régiment à portée du tireur.
                        (<= (the single-float (regiment-min-x other)) (+ xi range))
                        (>= (the single-float (regiment-max-x other)) (- xi range))
                        (<= (the single-float (regiment-min-y other)) (+ yi range))
                        (>= (the single-float (regiment-max-y other)) (- yi range)))
               (let* ((start (regiment-start other))
                      ;; Exposés : les deux premiers rangs, en tête de plage.
                      (exposed (max 1 (loop for k of-type fixnum from start
                                              below (the fixnum (regiment-end other))
                                            while (< (aref ranks k) 2)
                                            count t)))
                      (index (regiment-index other)))
                 (declare (type fixnum start exposed index))
                 (loop repeat draws
                       do (let* ((k (+ start (the fixnum (rng-below rng exposed))))
                                 (dx (- (aref xs k) xi))
                                 (dy (- (aref ys k) yi))
                                 (d (sqrt (the (single-float 0f0) (+ (* dx dx) (* dy dy)))))
                                 (score (if (= index intent) (- d bonus) d)))
                            (declare (type fixnum k) (type single-float dx dy d score))
                            (when (and (<= d range) (< score best-score)
                                       ;; Devant sa formation.
                                       (>= (+ (* dx front-x) (* dy front-y)) (* cone d)))
                              (setf best k best-distance d best-score score)))))))
    (values best best-distance)))
