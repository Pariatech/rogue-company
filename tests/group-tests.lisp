(in-package #:rogue-company/tests)

;;; Régiments liés (groups.lisp) : lien, marche en un seul corps, halte.

(def-suite groups :description "Groupes de régiments liés.")
(in-suite groups)

(defun group-battle ()
  "Piques au centre, arquebusiers à 25 m sur leur droite (au sud, front à
l'est), tous rouges ; des rodeleros bleus loin."
  (let ((b (rogue-company::make-battle :seed 1)))
    (rogue-company::add-regiment b (rogue-company::dotation-stats :pikemen) 225 :side 0 :x 0 :y 0)
    (rogue-company::add-regiment b (rogue-company::dotation-stats :arquebusiers) 105 :side 0 :x 0 :y 25)
    (rogue-company::add-regiment b (rogue-company::dotation-stats :rodeleros) 105
                                 :side 1 :x 120 :y 0 :facing pi)
    b))

(test link-takes-places-around-the-common-center
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2))
         (group (rogue-company::link-regiments b rs)))
    (is (eq group (rogue-company::regiment-group (first rs))))
    (is (eq group (rogue-company::regiment-group (second rs))))
    (is (near 0 (rogue-company::group-facing group) 1f-3))
    (destructuring-bind (p1 p2) (rogue-company::group-places group)
      (is (near -12.5 (cdr p1) 0.5) "les piques à gauche du centre")
      (is (near 12.5 (cdr p2) 0.5) "les tireurs à droite"))
    (is (= (rogue-company::regiment-pace (first rs)) (rogue-company::regiment-pace (second rs)))
        "même pas pour tous")))

(test group-turns-as-one-body
  "Le groupe envoyé face au sud : sa disposition tourne avec lui, les tireurs, à
sa droite, passent à l'ouest."
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::link-regiments b rs)
    ;; Le joueur ne choisit que les piques : le groupe suit.
    (rogue-company::command-move b (list (first rs)) 0 100 (/ pi 2))
    (destructuring-bind (pikes shooters) rs
      (let ((o1 (rogue-company::regiment-orders pikes))
            (o2 (rogue-company::regiment-orders shooters)))
        (is (eq :move (first o2)) "les tireurs suivent leurs piques")
        (is (near 12.5 (second o1) 0.5))
        (is (near -12.5 (second o2) 0.5))
        (is (near 100 (third o1) 0.5))
        (is (near (/ pi 2) (rogue-company::group-facing (rogue-company::regiment-group pikes)) 1f-3))))))

(test group-marches-at-the-slowest-pace
  "Les arquebusiers liés à des piques arrivent avec elles."
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::link-regiments b rs)
    (rogue-company::command-move b rs 60 12.5)
    (loop repeat 150 do (rogue-company::battle-tick b))
    (let ((soldiers (rogue-company::battle-soldiers b)))
      (multiple-value-bind (px) (rogue-company::regiment-centroid (first rs) soldiers)
        (multiple-value-bind (sx) (rogue-company::regiment-centroid (second rs) soldiers)
          (is (< (abs (- px sx)) 1.5) "côte à côte en chemin"))))))

(test halt-reforms-the-group
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::link-regiments b rs)
    ;; Les tireurs s'écartent seuls (un ordre hors groupe), puis halte du groupe.
    (rogue-company::order-move (second rs) 0 60 0)
    (rogue-company::command-halt b rs)
    (destructuring-bind (pikes shooters) rs
      (is (near 25 (- (third (rogue-company::regiment-orders shooters))
                      (third (rogue-company::regiment-orders pikes)))
                0.5)
          "chacun reprend sa place"))))

(test unlink-dissolves-a-pair
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::link-regiments b rs)
    (rogue-company::unlink-regiments b (list (first rs)))
    (is (null (rogue-company::regiment-group (first rs))))
    (is (null (rogue-company::regiment-group (second rs))) "seul, il n'a plus de groupe")
    (is (null (rogue-company::battle-groups b)))
    (is (zerop (rogue-company::regiment-pace (second rs))))))

(test link-order-replays
  (let* ((b (group-battle)))
    (rogue-company::player-order b '(:link (0 1)))
    (is (rogue-company::regiment-group (aref (rogue-company::battle-regiments b) 0)))
    (rogue-company::player-order b '(:unlink (0 1)))
    (is (null (rogue-company::battle-groups b)))))

;;; Disposition Tercio

(defun soldier-frame (b regiment group)
  "Positions des soldats de REGIMENT dans le repère du groupe : liste de
(en-avant . vers-la-droite) depuis le centre du groupe."
  (let* ((soldiers (rogue-company::battle-soldiers b))
         (facing (rogue-company::group-facing group))
         (c (cos facing)) (s (sin facing)))
    (multiple-value-bind (cx cy) (rogue-company::group-center group soldiers)
      (loop for i from (rogue-company::regiment-start regiment) below (rogue-company::regiment-end regiment)
            for dx = (- (aref (rogue-company::soldiers-x soldiers) i) cx)
            for dy = (- (aref (rogue-company::soldiers-y soldiers) i) cy)
            collect (cons (+ (* dx c) (* dy s)) (- (* dy c) (* dx s)))))))

(test tercio-splits-one-shooter-regiment-into-two-sleeves
  "Un seul régiment de tireurs lié à des piques : en Tercio, il se divise en deux
manches de part et d'autre des piques, premiers rangs alignés."
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2))
         (group (rogue-company::link-regiments b rs)))
    (is (equal '(:free :tercio :shelter) (rogue-company::disposition-choices group)))
    (rogue-company::player-order b '(:disposition (0 1) :tercio))
    (loop repeat 900 do (rogue-company::battle-tick b))
    (destructuring-bind (pikes shooters) rs
      (is (plusp (rogue-company::formation-gap (rogue-company::regiment-formation shooters))))
      (let* ((pike-pos (soldier-frame b pikes group))
             (shot-pos (soldier-frame b shooters group))
             (pike-left (reduce #'min pike-pos :key #'cdr))
             (pike-right (reduce #'max pike-pos :key #'cdr))
             (pike-front (reduce #'max pike-pos :key #'car))
             (shot-front (reduce #'max shot-pos :key #'car)))
        (is (notany (lambda (p) (< (- pike-left 1) (cdr p) (+ pike-right 1))) shot-pos)
            "aucun tireur devant ou derrière les piques")
        (is (< 40 (count-if (lambda (p) (< (cdr p) pike-left)) shot-pos)) "une manche à gauche")
        (is (< 40 (count-if (lambda (p) (> (cdr p) pike-right)) shot-pos)) "une manche à droite")
        (is (< (abs (- pike-front shot-front)) 1f0) "premiers rangs alignés")))))

(test tercio-puts-two-shooter-regiments-on-each-wing
  (let* ((b (group-battle)))
    (rogue-company::add-regiment b (rogue-company::dotation-stats :arquebusiers) 105 :side 0 :x 0 :y -25)
    (let* ((rs (list (aref (rogue-company::battle-regiments b) 0)
                     (aref (rogue-company::battle-regiments b) 1)
                     (aref (rogue-company::battle-regiments b) 3)))
           (group (rogue-company::link-regiments b rs)))
      (rogue-company::set-group-disposition group :tercio (rogue-company::battle-soldiers b))
      (destructuring-bind (p1 p2 p3) (rogue-company::group-places group)
        (is (near 0 (cdr p1) 0.1) "piques au centre")
        (is (< (* (cdr p2) (cdr p3)) 0) "un régiment de tireurs de chaque côté")
        (is (> (min (abs (cdr p2)) (abs (cdr p3))) 15) "hors du front des piques"))
      (is (every (lambda (r) (zerop (rogue-company::formation-gap (rogue-company::regiment-formation r))))
                 rs)
          "pas de manches"))))

(test free-disposition-restores-the-link-places
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2))
         (group (rogue-company::link-regiments b rs))
         (before (copy-tree (rogue-company::group-places group)))
         (soldiers (rogue-company::battle-soldiers b)))
    (rogue-company::set-group-disposition group :tercio soldiers)
    (rogue-company::set-group-disposition group :free soldiers)
    (is (equal before (rogue-company::group-places group)))
    (is (zerop (rogue-company::formation-gap (rogue-company::regiment-formation (second rs)))))
    (rogue-company::set-group-disposition group :tercio soldiers)
    (rogue-company::unlink-regiments b rs)
    (is (zerop (rogue-company::formation-gap (rogue-company::regiment-formation (second rs))))
        "délié, il referme son front")))

;;; Attaque

(defun attack-battle (enemy &key (distance 140))
  "Tercio rouge (piques et arquebusiers liés) face à ENEMY, bleu, à DISTANCE à
l'est, qui ne bouge pas."
  (let ((b (rogue-company::make-battle :seed 3 :size 400)))
    (rogue-company::add-regiment b (rogue-company::dotation-stats :pikemen) 225 :side 0 :x 0 :y 0)
    (rogue-company::add-regiment b (rogue-company::dotation-stats :arquebusiers) 105 :side 0 :x 0 :y 25)
    (rogue-company::add-regiment b (rogue-company::dotation-stats enemy) 105
                                 :side 1 :x distance :y 0 :facing pi)
    (rogue-company::player-order b '(:link (0 1)))
    (rogue-company::player-order b '(:disposition (0 1) :tercio))
    (loop repeat 450 do (rogue-company::battle-tick b))
    b))

(defun centroid-x (b k)
  (values (rogue-company::regiment-centroid (aref (rogue-company::battle-regiments b) k)
                                            (rogue-company::battle-soldiers b))))

(test ranged-group-attack-stops-in-range-and-fires
  "Un clic d'attaque : le Tercio marche, s'arrête à portée de ses arquebuses et
tire ; il ne va pas au contact."
  (let ((b (attack-battle :rodeleros :distance 110)))
    (rogue-company::player-order b '(:attack (0) 2))
    (let ((start (centroid-x b 0)))
      (loop repeat 2400 do (rogue-company::battle-tick b))
      (let ((group (rogue-company::regiment-group (aref (rogue-company::battle-regiments b) 0)))
            (enemy (aref (rogue-company::battle-regiments b) 2)))
        (is (> (centroid-x b 0) (+ start 20)) "il a avancé")
        (is (rogue-company::group-holding-p group) "arrêté à portée")
        (is (< (rogue-company::regiment-alive enemy) 105) "ses tireurs ont touché")
        (is (zerop (rogue-company::regiment-engaged (aref (rogue-company::battle-regiments b) 0)))
            "pas de mêlée")))))

(test melee-group-attack-closes-with-the-wings-alongside
  "Ctrl + clic : les piques vont au contact, les manches à leur place à côté."
  (let ((b (attack-battle :rodeleros :distance 60)))
    (rogue-company::player-order b '(:attack (0 1) 2 :melee))
    (loop repeat 1200 do (rogue-company::battle-tick b))
    (let* ((regiments (rogue-company::battle-regiments b))
           (pikes (aref regiments 0)))
      (is (eq :attack (first (rogue-company::regiment-orders pikes))))
      (is (plusp (rogue-company::regiment-engaged pikes)) "les piques se battent")
      (is (< (abs (- (centroid-x b 0) (centroid-x b 1))) 6)
          "les arquebusiers ont suivi, à hauteur des piques"))))

(test ctrl-attack-sends-shooters-to-contact
  "Un régiment de tireurs seul : un clic s'arrête à portée, Ctrl va au contact."
  (let ((b (rogue-company::make-battle :seed 2)))
    (rogue-company::add-regiment b (rogue-company::dotation-stats :arquebusiers) 105 :side 0 :x 0 :y 0)
    (rogue-company::add-regiment b (rogue-company::dotation-stats :pikemen) 225
                                 :side 1 :x 60 :y 0 :facing pi)
    (rogue-company::player-order b '(:attack (0) 1 :melee))
    (is (rogue-company::melee-order-p (aref (rogue-company::battle-regiments b) 0)))
    (loop repeat 900 do (rogue-company::battle-tick b))
    (is (> (centroid-x b 0) 30) "il a marché sur l'ennemi")))

;;; Soutien mutuel

(test companions-in-good-order-soften-morale-loss
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::link-regiments b rs)
    (rogue-company::update-support (rogue-company::regiment-group (first rs))
                                   (rogue-company::battle-soldiers b))
    (destructuring-bind (pikes shooters) rs
      (is (near rogue-company::*group-support* (rogue-company::regiment-support pikes) 1f-4))
      (let ((before (rogue-company::regiment-morale pikes)))
        (rogue-company::lose-morale pikes 10)
        (is (near (* 10 (- 1 rogue-company::*group-support*))
                  (- before (rogue-company::regiment-morale pikes)) 1f-3)))
      ;; Le compagnon ébranlé ne soutient plus.
      (setf (rogue-company::regiment-morale shooters) 20.5)
      (rogue-company::update-support (rogue-company::regiment-group pikes)
                                     (rogue-company::battle-soldiers b))
      (is (zerop (rogue-company::regiment-support pikes))))))

(test a-routing-companion-shakes-the-group
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::link-regiments b rs)
    (destructuring-bind (pikes shooters) rs
      (let ((before (rogue-company::regiment-morale pikes)))
        (rogue-company::rout b shooters)
        (is (near rogue-company::*group-rout-shock*
                  (- before (rogue-company::regiment-morale pikes)) 1f-3)
            "soutien encore nul : le choc entier")))))

(test unlinked-regiments-lose-full-morale
  (let* ((b (group-battle))
         (pikes (first (regiments b)))
         (before (rogue-company::regiment-morale pikes)))
    (rogue-company::lose-morale pikes 10)
    (is (near 10 (- before (rogue-company::regiment-morale pikes)) 1f-4))))

(test shelter-puts-the-shooters-behind-the-pikes
  "Abri : les tireurs derrière les piques, manches refermées ; deux régiments de
tireurs, un de chaque côté de l'axe."
  (let* ((b (group-battle)))
    (rogue-company::add-regiment b (rogue-company::dotation-stats :arquebusiers) 105 :side 0 :x 0 :y -25)
    (let* ((regiments (rogue-company::battle-regiments b))
           (rs (list (aref regiments 0) (aref regiments 1) (aref regiments 3)))
           (group (rogue-company::link-regiments b rs))
           (soldiers (rogue-company::battle-soldiers b)))
      (rogue-company::set-group-disposition group :shelter soldiers)
      (destructuring-bind (p1 p2 p3) (rogue-company::group-places group)
        (let ((pike-rear (- (car p1) (rogue-company::dense-half-depth (first rs)))))
          (is (< (car p2) pike-rear) "derrière les piques")
          (is (< (car p3) pike-rear))
          (is (< (* (cdr p2) (cdr p3)) 0) "un de chaque côté")
          (is (< (abs (cdr p2)) 8) "dans l'ombre des piques"))))
    ;; Un seul régiment de tireurs : au milieu, manches refermées.
    (let* ((b (group-battle))
           (rs (subseq (regiments b) 0 2))
           (group (rogue-company::link-regiments b rs)))
      (rogue-company::set-group-disposition group :tercio (rogue-company::battle-soldiers b))
      (rogue-company::set-group-disposition group :shelter (rogue-company::battle-soldiers b))
      (is (zerop (rogue-company::formation-gap (rogue-company::regiment-formation (second rs)))))
      (is (near 0 (cdr (second (rogue-company::group-places group))) 0.01)))))
