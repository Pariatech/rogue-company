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
