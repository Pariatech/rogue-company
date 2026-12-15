(in-package #:rogue-company/tests)

;;; Groupes de régiments (groups.lisp) : grouper, marche et halte en gardant
;;; les positions relatives, au pas du plus lent.

(def-suite groups :description "Groupes de régiments.")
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

(test grouping-takes-places-around-the-common-center
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2))
         (group (rogue-company::group-regiments b rs)))
    (is (eq group (rogue-company::regiment-group (first rs))))
    (is (eq group (rogue-company::regiment-group (second rs))))
    (is (near 0 (rogue-company::group-facing group) 1f-3))
    (destructuring-bind (p1 p2) (rogue-company::group-places group)
      (is (near -12.5 (cdr p1) 0.5) "les piques à gauche du centre")
      (is (near 12.5 (cdr p2) 0.5) "les tireurs à droite"))
    (is (= (rogue-company::regiment-pace (first rs)) (rogue-company::regiment-pace (second rs)))
        "même pas pour tous")))

(test group-turns-as-one-body
  "Le groupe envoyé face au sud : les positions relatives tournent avec lui, les
tireurs, à sa droite, passent à l'ouest."
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::group-regiments b rs)
    ;; Le groupe entier choisi (par sa touche) : il marche en un bloc.
    (rogue-company::command-move b rs 0 100 (/ pi 2))
    (destructuring-bind (pikes shooters) rs
      (let ((o1 (rogue-company::regiment-orders pikes))
            (o2 (rogue-company::regiment-orders shooters)))
        (is (eq :move (first o2)) "les tireurs suivent leurs piques")
        (is (near 12.5 (second o1) 0.5))
        (is (near -12.5 (second o2) 0.5))
        (is (near 100 (third o1) 0.5))
        (is (near (/ pi 2) (rogue-company::group-facing (rogue-company::regiment-group pikes)) 1f-3))))))

(test group-marches-at-the-slowest-pace
  "Les arquebusiers groupés avec des piques arrivent avec elles."
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::group-regiments b rs)
    (rogue-company::command-move b rs 60 12.5)
    (loop repeat 150 do (rogue-company::battle-tick b))
    (let ((soldiers (rogue-company::battle-soldiers b)))
      (multiple-value-bind (px) (rogue-company::regiment-centroid (first rs) soldiers)
        (multiple-value-bind (sx) (rogue-company::regiment-centroid (second rs) soldiers)
          (is (< (abs (- px sx)) 1.5) "côte à côte en chemin"))))))

(test halt-reforms-the-group
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::group-regiments b rs)
    ;; Les tireurs s'écartent seuls (un ordre hors groupe), puis halte du groupe.
    (rogue-company::order-move (second rs) 0 60 0)
    (rogue-company::command-halt b rs)
    (destructuring-bind (pikes shooters) rs
      (is (near 25 (- (third (rogue-company::regiment-orders shooters))
                      (third (rogue-company::regiment-orders pikes)))
                0.5)
          "chacun reprend sa place"))))

(test ungrouping-dissolves-a-pair
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::group-regiments b rs)
    (rogue-company::ungroup-regiments b (list (first rs)))
    (is (null (rogue-company::regiment-group (first rs))))
    (is (null (rogue-company::regiment-group (second rs))) "seul, il n'a plus de groupe")
    (is (null (rogue-company::battle-groups b)))
    (is (zerop (rogue-company::regiment-pace (second rs))))))

(test group-order-replays
  (let* ((b (group-battle)))
    (rogue-company::player-order b '(:link (0 1)))
    (is (rogue-company::regiment-group (aref (rogue-company::battle-regiments b) 0)))
    (rogue-company::player-order b '(:unlink (0 1)))
    (is (null (rogue-company::battle-groups b)))))

(defun centroid-x (b k)
  (values (rogue-company::regiment-centroid (aref (rogue-company::battle-regiments b) k)
                                            (rogue-company::battle-soldiers b))))

;;; Le reste : chacun pour soi

(test a-lone-member-moves-alone
  "Un régiment choisi sans son groupe marche seul, à son pas ; la marche
suivante du groupe entier le remet à sa place."
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::group-regiments b rs)
    (destructuring-bind (pikes shooters) rs
      (rogue-company::command-move b (list shooters) 0 60 0)
      (is (equal '(:move 0.0 60.0 0.0) (rogue-company::regiment-orders shooters)))
      (is (near 0 (third (rogue-company::regiment-orders pikes)) 0.01) "les piques ne bougent pas")
      (is (zerop (rogue-company::regiment-pace shooters)) "à son pas")
      (rogue-company::command-move b rs 50 12.5 0)
      (is (near 25 (- (third (rogue-company::regiment-orders shooters))
                      (third (rogue-company::regiment-orders pikes)))
                0.5)
          "le groupe entier : chacun à sa place")
      (is (= (rogue-company::regiment-pace pikes) (rogue-company::regiment-pace shooters)))
      (is (plusp (rogue-company::regiment-pace shooters)) "au pas du plus lent"))))

(test grouped-regiments-attack-one-by-one
  "Un ordre d'attaque va à chaque régiment choisi, pas au groupe : les tireurs
groupés tirent, les piques non choisies gardent leur ordre."
  (let* ((b (group-battle))
         (rs (regiments b)))
    (rogue-company::player-order b '(:link (0 1)))
    (rogue-company::player-order b '(:attack (1) 2))
    (is (equal '(:attack 2) (rogue-company::regiment-orders (second rs))))
    (is (not (eq :attack (first (rogue-company::regiment-orders (first rs))))))))

(test grouped-regiments-lose-full-morale
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::group-regiments b rs)
    (destructuring-bind (pikes shooters) rs
      (let ((before (rogue-company::regiment-morale pikes)))
        (rogue-company::lose-morale pikes 10)
        (is (near 10 (- before (rogue-company::regiment-morale pikes)) 1f-4) "pas de soutien")
        (setf before (rogue-company::regiment-morale pikes))
        (rogue-company::rout b shooters)
        (is (= before (rogue-company::regiment-morale pikes)) "pas de choc")))))

(test old-disposition-orders-do-nothing
  "Les replays d'avant les groupes simples gardent des ordres :DISPOSITION."
  (let ((b (group-battle)))
    (rogue-company::player-order b '(:link (0 1)))
    (finishes (rogue-company::execute-order b '(:disposition (0 1) :tercio)))
    (is (rogue-company::regiment-group (first (regiments b))))))

;;; Formations prédéfinies

(defun formation-battle ()
  "Piques au centre, un régiment d'arquebusiers à 25 m de chaque côté, des
rodeleros derrière : quatre rouges face à l'est, groupés (0 1 3 4)."
  (let ((b (group-battle)))
    (rogue-company::add-regiment b (rogue-company::dotation-stats :arquebusiers) 105 :side 0 :x 0 :y -25)
    (rogue-company::add-regiment b (rogue-company::dotation-stats :rodeleros) 105 :side 0 :x -30 :y 0)
    (run-ticks b 1)
    (rogue-company::player-order b '(:link (0 1 3 4)))
    b))

(defun place-of (b k)
  (let* ((r (aref (rogue-company::battle-regiments b) k))
         (group (rogue-company::regiment-group r)))
    (nth (position r (rogue-company::group-members group)) (rogue-company::group-places group))))

(defun front-of (b k)
  "Ligne des premiers rangs de la place du régiment K, dans le repère du groupe."
  (+ (car (place-of b k))
     (rogue-company::regiment-half-depth (aref (rogue-company::battle-regiments b) k))))

(test tercio-puts-the-shooters-on-the-flanks
  (let ((b (formation-battle)))
    (rogue-company::player-order b '(:formation (0 1 3 4) :tercio))
    (is (eq :tercio (rogue-company::group-formation
                     (rogue-company::regiment-group (first (regiments b))))))
    (is (near 0 (cdr (place-of b 0)) 0.01) "piques au centre")
    (is (< (cdr (place-of b 3)) 0 (cdr (place-of b 1))) "tireurs de chaque côté, chacun du sien")
    (is (near (front-of b 0) (front-of b 1) 0.01) "premiers rangs alignés")
    (is (near (front-of b 0) (front-of b 3) 0.01))
    (is (< (front-of b 4) (- (front-of b 0) 8)) "les rodeleros derrière")
    (is (eq :move (first (rogue-company::regiment-orders (aref (rogue-company::battle-regiments b) 1))))
        "chacun va à sa nouvelle place")))

(test line-and-column-formations
  (let ((b (formation-battle)))
    (rogue-company::player-order b '(:formation (0 1 3 4) :line))
    ;; Les rodeleros, derrière les piques, sont au milieu avec elles.
    (let ((laterals (mapcar (lambda (k) (cdr (place-of b k))) '(3 0 4 1))))
      (is (< (first laterals) (min (second laterals) (third laterals))
             (max (second laterals) (third laterals)) (fourth laterals))
          "de gauche à droite, dans l'ordre où ils sont")
      (is (every (lambda (k) (near 0 (front-of b k) 0.01)) '(0 1 3 4)) "une seule rangée"))
    (rogue-company::player-order b '(:formation (0 1 3 4) :column))
    (let ((fronts (mapcar (lambda (k) (front-of b k)) '(0 1 3 4))))
      (is (= 4 (length (remove-duplicates fronts :test (lambda (a c) (< (abs (- a c)) 0.5)))))
          "un régiment par rangée")
      (is (every (lambda (k) (near 0 (cdr (place-of b k)) 0.01)) '(0 1 3 4)) "dans l'axe"))))

(test two-lines-keep-the-front-ones-in-front
  (let ((b (formation-battle)))
    (rogue-company::player-order b '(:formation (0 1 3 4) :two-lines))
    (is (> (front-of b 0) (front-of b 4)) "les rodeleros, derrière, en seconde ligne")
    (is (= 2 (length (remove-duplicates (mapcar (lambda (k) (front-of b k)) '(0 1 3 4))
                                        :test (lambda (a c) (< (abs (- a c)) 0.5))))))))

(test free-formation-restores-the-grouping-places
  (let* ((b (formation-battle))
         (before (mapcar (lambda (k) (copy-tree (place-of b k))) '(0 1 3 4))))
    (rogue-company::player-order b '(:formation (0 1 3 4) :tercio))
    (rogue-company::player-order b '(:formation (0 1 3 4) :free))
    (is (equal before (mapcar (lambda (k) (place-of b k)) '(0 1 3 4))))))

(test formation-button-groups-the-selection-first
  (let* ((b (group-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::choose-group-formation b rs :tercio)
    (let ((group (rogue-company::regiment-group (first rs))))
      (is-true group)
      (is (eq :tercio (rogue-company::group-formation group)))
      (is (eq group (rogue-company::selection-group rs))))
    (is (equal '((:link (0 1)) (:formation (0 1) :tercio))
               (map 'list #'cdr (rogue-company::battle-order-log b)))
        "deux ordres au journal")))

(test ranks-change-relayouts-a-formed-group
  "Des piques plus profondes, donc moins larges : en Tercio, les tireurs se
rapprochent d'elles."
  (let ((b (formation-battle)))
    (rogue-company::player-order b '(:formation (0 1 3 4) :tercio))
    (let ((before (cdr (place-of b 1)))
          (ranks (rogue-company::formation-ranks
                  (rogue-company::regiment-formation (first (regiments b))))))
      (rogue-company::player-order b (list :ranks 0 (* 2 ranks)))
      (is (< (cdr (place-of b 1)) (- before 3)))
      (is (near (front-of b 0) (front-of b 1) 0.01) "premiers rangs toujours alignés"))))

(test tercio-alternates-pikes-and-shooters
  "L'armée rouge de la bataille contre l'IA en Tercio : au front, de gauche à
droite, tireurs et piques en alternance ; la cavalerie sur les flancs ; les
rodeleros, hallebardiers et espadonniers en réserve, chacun derrière des piques."
  (let* ((b (rogue-company::make-ai-battle))
         (red '(0 1 2 3 4 5 6 7 8 9 10)))
    (rogue-company::player-order b (list :link red))
    (rogue-company::player-order b (list :formation red :tercio))
    (let ((front (sort (copy-list '(0 1 2 3 4 5)) #'< :key (lambda (k) (cdr (place-of b k))))))
      (is (equal '(3 0 4 1 5 2) front) "~a" front)
      (is (every (lambda (k) (near (front-of b 0) (front-of b k) 0.01)) front) "premiers rangs alignés"))
    (is (< (cdr (place-of b 8)) (cdr (place-of b 3))) "chevau-légers à gauche")
    (is (> (cdr (place-of b 9)) (cdr (place-of b 2))) "lanciers à droite")
    (loop for (reserve pike) in '((6 0) (10 1) (7 2))
          do (is (near (cdr (place-of b pike)) (cdr (place-of b reserve)) 0.01)
                 "~a derrière ~a" reserve pike)
             (is (< (front-of b reserve) (- (front-of b pike) 20))))))

(test ranks-change-moves-nobody
  "Changer les rangs d'un régiment d'un groupe en formation : il se reforme où il
est, personne ne marche ; la marche suivante du groupe prend les nouvelles places."
  (let ((b (formation-battle)))
    (rogue-company::player-order b '(:formation (0 1 3 4) :tercio))
    (run-ticks b 600)
    (let ((orders (mapcar (lambda (k) (copy-list (rogue-company::regiment-orders
                                                   (aref (rogue-company::battle-regiments b) k))))
                          '(0 1 3 4)))
          (ranks (rogue-company::formation-ranks
                  (rogue-company::regiment-formation (first (regiments b))))))
      (rogue-company::player-order b (list :ranks 0 (* 2 ranks)))
      (is (equal orders (mapcar (lambda (k) (rogue-company::regiment-orders
                                             (aref (rogue-company::battle-regiments b) k)))
                                '(0 1 3 4)))
          "aucun nouvel ordre de marche"))))
