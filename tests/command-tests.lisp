(in-package #:rogue-company/tests)

;;; Commandement du joueur : les fonctions d'ordre, sans souris ni fenêtre.

(def-suite command :description "Choix des régiments et ordres du joueur.")
(in-suite command)

(defun command-battle ()
  "Deux régiments rouges (le joueur) côte à côte, un régiment bleu en face."
  (let ((b (rogue-company::make-battle :seed 1)))
    (rogue-company::add-regiment b (rogue-company::dotation-stats :pikemen) 225 :side 0 :x 0 :y -20)
    (rogue-company::add-regiment b (rogue-company::dotation-stats :arquebusiers) 105 :side 0 :x 0 :y 20)
    (rogue-company::add-regiment b (rogue-company::dotation-stats :rodeleros) 105
                                 :side 1 :x 60 :y 0 :facing pi)
    b))

(test pick-a-regiment-by-its-soldiers
  (let* ((b (command-battle))
         (rs (regiments b)))
    (is (eq (first rs) (rogue-company::regiment-at b 0 -20)))
    (is (eq (third rs) (rogue-company::regiment-at b 60 0)) "un ennemi aussi, pour l'attaquer")
    (is (null (rogue-company::regiment-at b 30 60)) "rien dans le vide")))

(test box-selects-only-the-player-regiments
  (let ((b (command-battle)))
    (is (equal '(0 1) (rogue-company::regiments-in-box b -50 -50 100 50)))
    (is (equal '(0) (rogue-company::regiments-in-box b -50 -50 50 0)))))

(test group-move-keeps-relative-places
  "Deux régiments envoyés ensemble gardent leur écart, fronts dans le sens de la
marche."
  (let* ((b (command-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::command-move b rs 0 100)
    (destructuring-bind (pikes shooters) rs
      (let ((o1 (rogue-company::regiment-orders pikes))
            (o2 (rogue-company::regiment-orders shooters)))
        (is (eq :move (first o1)))
        (is (near 40 (- (third o2) (third o1)) 0.5) "écart de 40 m gardé")
        (is (near (/ pi 2) (fourth o1) 1f-3) "front vers le sud, sens de la marche")))))

(test group-move-turns-to-the-chosen-facing
  "Une orientation choisie (glisser du clic droit) tourne les fronts et la
disposition du groupe : deux régiments l'un au nord de l'autre, face à l'est,
envoyés face au sud, se retrouvent côte à côte d'est en ouest."
  (let* ((b (command-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::command-move b rs 100 0 (/ pi 2))
    (destructuring-bind (pikes shooters) rs
      (let ((o1 (rogue-company::regiment-orders pikes))
            (o2 (rogue-company::regiment-orders shooters)))
        (is (near (/ pi 2) (fourth o1) 1f-3))
        (is (near (/ pi 2) (fourth o2) 1f-3))
        (is (near 120 (second o1) 0.5) "les piques, au nord, passent à l'est")
        (is (near 80 (second o2) 0.5) "les tireurs, au sud, passent à l'ouest")
        (is (near 0 (third o1) 0.5))
        (is (near 0 (third o2) 0.5))))))

(test line-puts-regiments-side-by-side
  "Ctrl + clic droit : les régiments choisis côte à côte, centrés sur le point,
dans l'ordre où ils sont de gauche à droite, front dans le sens de la marche."
  (let* ((b (command-battle))
         (rs (subseq (regiments b) 0 2)))
    (rogue-company::execute-order b '(:line (1 0) 50 0 nil))
    (destructuring-bind (pikes shooters) rs
      (let* ((o1 (rogue-company::regiment-orders pikes))
             (o2 (rogue-company::regiment-orders shooters))
             (w1 (rogue-company::regiment-front-width pikes))
             (w2 (rogue-company::regiment-front-width shooters)))
        (is (eq :move (first o1)))
        (is (near 0 (fourth o1) 1f-3) "front vers l'est, sens de la marche")
        (is (near 0 (fourth o2) 1f-3))
        (is (near 50 (second o1) 1f-3))
        (is (near 50 (second o2) 1f-3))
        (is (< (third o1) 0 (third o2)) "les piques, au nord, restent à gauche")
        (is (near rogue-company::*line-gap*
                  (- (third o2) (third o1) (* 0.5 w1) (* 0.5 w2)) 1f-3)
            "un intervalle entre les deux")
        (is (near 0 (+ (- (third o1) (* 0.5 w1)) (+ (third o2) (* 0.5 w2))) 1f-3)
            "ligne centrée sur le point")))))

(test attack-and-halt
  (let* ((b (command-battle))
         (rs (regiments b))
         (pikes (first rs)))
    (rogue-company::command-attack (list pikes) (third rs))
    (is (equal '(:attack 2) (rogue-company::regiment-orders pikes)))
    (rogue-company::command-halt b (list pikes))
    (is (eq :move (first (rogue-company::regiment-orders pikes))))
    (is (near 0 (second (rogue-company::regiment-orders pikes)) 0.5) "arrêté où il est")))

(test drills-cycle-and-reshape
  "E fait passer les piques en carré et en revient ; les tireurs parcourent
leurs exercices, rangs refaits (deux pour la salve)."
  (let* ((b (command-battle))
         (rs (regiments b))
         (pikes (first rs))
         (shooters (second rs)))
    (rogue-company::cycle-drill pikes)
    (is (eq :square (rogue-company::regiment-drill pikes)))
    (rogue-company::cycle-drill pikes)
    (is (null (rogue-company::regiment-drill pikes)))
    (is (eq :at-will (rogue-company::regiment-drill shooters)))
    (rogue-company::cycle-drill shooters)
    (is (eq :volley (rogue-company::regiment-drill shooters)))
    (is (= 2 (rogue-company::formation-ranks (rogue-company::regiment-formation shooters))))
    (run-ticks b 30)
    (is (= 2 (rogue-company::regiment-depth shooters)) "reformé sur deux rangs")
    (is (null (rogue-company::drill-choices (third rs))) "rien pour les rodeleros")))

(test stances-cycle
  (let* ((b (command-battle))
         (rs (regiments b)))
    (rogue-company::cycle-stance (first rs))
    (is (eq :chase (rogue-company::regiment-stance (first rs))))
    (rogue-company::cycle-stance (second rs))
    (is (eq :skirmish (rogue-company::regiment-stance (second rs))) "des tireurs en tirailleurs")))

(test space-taps-toggle-and-holds-peek
  "Espace : un clic bref bascule la pause ; tenu, il suspend la bataille le
temps de la frappe et la rend dans l'état d'avant."
  (let ((scene (make-instance 'rogue-company::battle-scene)))
    (flet ((press (seconds)
             (setf (gethash :key-space rogue-company::*simulated-keys*) 1)
             (loop repeat (max 1 (round seconds 0.05))
                   do (rogue-company::update-space scene 0.05))
             (remhash :key-space rogue-company::*simulated-keys*)
             (rogue-company::update-space scene 0.05)
             (rogue-company::battle-paused-p scene)))
      (is-false (rogue-company::battle-paused-p scene))
      (is-true (press 0.1) "clic bref : en pause")
      (is-false (press 0.1) "clic bref depuis la pause : reprise")
      (setf (gethash :key-space rogue-company::*simulated-keys*) 1)
      (rogue-company::update-space scene 0.05)
      (is-true (rogue-company::battle-paused-p scene) "en pause pendant la frappe")
      (loop repeat 20 do (rogue-company::update-space scene 0.05))
      (remhash :key-space rogue-company::*simulated-keys*)
      (rogue-company::update-space scene 0.05)
      (is-false (rogue-company::battle-paused-p scene) "tenu : la bataille reprend")
      (press 0.1)
      (is-true (press 1.0) "tenu depuis la pause : reste en pause"))))

(test hotkeys-store-and-recall-selections
  "Ctrl + chiffre range la sélection, le chiffre la rappelle ; un régiment n'est
que sur un chiffre, et un mort n'est plus rappelé."
  (let* ((b (command-battle))
         (command (make-instance 'rogue-company::player-command)))
    (setf (rogue-company::command-selection command) '(0 1))
    (rogue-company::assign-hotkey command 1)
    (setf (rogue-company::command-selection command) '(1))
    (rogue-company::assign-hotkey command 2)
    (is (equal '(0) (aref (rogue-company::command-hotkeys command) 1)) "il quitte le 1")
    (is (= 2 (rogue-company::regiment-hotkey command (second (regiments b)))))
    (setf (rogue-company::command-selection command) nil)
    (is (equal '(0) (rogue-company::recall-hotkey command b 1)))
    (is (equal '(0 1) (sort (copy-list (rogue-company::recall-hotkey command b 2 t)) #'<))
        "Maj : ajouté à la sélection")
    (is (null (rogue-company::recall-hotkey command b 3)) "chiffre vide : sélection gardée")
    (is (equal '(0 1) (sort (copy-list (rogue-company::command-selection command)) #'<)))
    (setf (rogue-company::regiment-alive (first (regiments b))) 0)
    (is (null (rogue-company::recall-hotkey command b 1)) "les morts ne reviennent pas")))

(test hotkey-groups-the-selection
  "Ctrl + chiffre groupe la sélection : places prises là, gardées à la marche
suivante même si un régiment s'est écarté entre-temps."
  (let* ((b (command-battle))
         (command (make-instance 'rogue-company::player-command))
         (rs (regiments b)))
    (setf (rogue-company::command-selection command) '(0 1))
    (rogue-company::assign-hotkey command 1)
    (rogue-company::hotkey-group command b 1)
    (let ((group (rogue-company::regiment-group (first rs))))
      (is-true group)
      (is (eq group (rogue-company::regiment-group (second rs))))
      (rogue-company::hotkey-group command b 1)
      (is (eq group (rogue-company::regiment-group (first rs))) "déjà groupés : inchangé"))
    ;; Les arquebusiers s'écartent seuls, puis le groupe marche : ils reprennent
    ;; leur place, à 40 m des piques.
    (rogue-company::order-move (second rs) 0 60 0)
    (loop repeat 300 do (rogue-company::battle-tick b))
    (rogue-company::command-move b (rogue-company::selected-regiments command b) 50 0 0)
    (is (near 40 (- (third (rogue-company::regiment-orders (second rs)))
                    (third (rogue-company::regiment-orders (first rs))))
              0.5))))

;;; Déploiement (deployment.lisp)

(test deploy-zone-is-on-the-player-side
  (let* ((b (rogue-company::make-ai-battle))
         (red (rogue-company::deploy-zone b 0))
         (blue (rogue-company::deploy-zone b 1)))
    (is (<= (third red) (- rogue-company::*deploy-front*)) "les rouges à l'ouest")
    (is (>= (first blue) rogue-company::*deploy-front*) "les bleus à l'est")))

(test deployment-orders-place-the-regiments-at-once
  "Pendant le déploiement, une marche pose aussitôt le régiment, ramené dans la
zone ; le tout se rejoue depuis le journal."
  (let* ((b (rogue-company::make-ai-battle))
         (zone (rogue-company::deploy-zone b 0))
         (pikes (first (regiments b))))
    (rogue-company::player-order b '(:move (0) -40.0 -20.0 0.0))
    (rogue-company::player-order b (rogue-company::deploy-order b zone))
    (multiple-value-bind (x y) (rogue-company::regiment-centroid pikes (rogue-company::battle-soldiers b))
      (is (near -40 x 0.5) "posé, sans marcher")
      (is (near -20 y 0.5)))
    ;; Trop en avant : ramené au bord de la zone.
    (rogue-company::player-order b '(:move (0) 10.0 0.0 0.0))
    (rogue-company::player-order b (rogue-company::deploy-order b zone))
    (is (near (third zone) (rogue-company::regiment-centroid pikes (rogue-company::battle-soldiers b)) 0.5))
    (is (zerop (rogue-company::battle-tick-count b)) "la bataille n'a pas commencé")
    ;; Le replay pose les mêmes régiments avant le premier tick.
    (let ((replay (rogue-company::battle-replay b)))
      (when replay
        (let ((again (rogue-company::replay-start replay)))
          (rogue-company::replay-tick again replay 0)
          (is (near (third zone)
                    (rogue-company::regiment-centroid (aref (rogue-company::battle-regiments again) 0)
                                                      (rogue-company::battle-soldiers again))
                    1.0)))))))

;;; Rangs

(test rank-buttons-change-the-depth
  (let* ((b (command-battle))
         (pikes (first (regiments b)))
         (formation (rogue-company::regiment-formation pikes))
         (before (rogue-company::formation-ranks formation)))
    (rogue-company::press-group-button b (list pikes) :more-ranks)
    (is (= (1+ before) (rogue-company::formation-ranks formation)))
    (is (= (ceiling 225 (1+ before)) (rogue-company::formation-fixed-files formation))
        "moins de files d'autant")
    (rogue-company::press-group-button b (list pikes) :fewer-ranks)
    (rogue-company::press-group-button b (list pikes) :fewer-ranks)
    (is (= (1- before) (rogue-company::formation-ranks formation)))
    (is (equal (list :ranks 0 (1- before)) (cdr (aref (rogue-company::battle-order-log b) 2)))
        "au journal, en nombre de rangs")
    (run-ticks b 300)
    (is (= (1- before) (rogue-company::regiment-depth pikes)) "reformé")))

(test ranks-stay-within-bounds-and-drills
  (let* ((b (command-battle))
         (shooters (second (regiments b)))
         (formation (rogue-company::regiment-formation shooters)))
    (rogue-company::set-regiment-ranks b shooters 1)
    (rogue-company::press-group-button b (list shooters) :fewer-ranks)
    (is (= 1 (rogue-company::formation-ranks formation)) "un rang au moins")
    (rogue-company::set-regiment-drill shooters :volley)
    (let ((ranks (rogue-company::formation-ranks formation)))
      (rogue-company::press-group-button b (list shooters) :more-ranks)
      (is (= ranks (rogue-company::formation-ranks formation)) "la salve fixe ses rangs"))))

;;; Cartes des régiments (cards.lisp)

(test cards-follow-groups-and-select
  "Une carte par régiment du joueur, ceux d'un groupe côte à côte ; un clic
choisit, Ctrl + clic ajoute, Maj + clic prend toutes les cartes depuis la
dernière cliquée."
  (let* ((b (rogue-company::make-ai-battle))
         (command (make-instance 'rogue-company::player-command))
         (camera (rogue-company::make-camera)))
    (rogue-company::player-order b '(:link (0 5)))
    (let ((order (mapcar #'rogue-company::regiment-index (rogue-company::card-regiments b))))
      (is (equal '(0 5 1 2 3 4 6 7 8 9 10) order) "~a" order))
    (let ((first-card nil) (second-card nil))
      (rogue-company::do-cards (regiment x y width height) b
        (cond ((null first-card) (setf first-card (list regiment (+ x 2) (+ y 2))))
              ((null second-card) (setf second-card (list regiment (+ x 2) (+ y 2))))))
      (destructuring-bind (r x y) first-card
        (is (eq r (rogue-company::card-at b x y)))
        (rogue-company::click-card command b camera r nil)
        (is (equal '(0) (rogue-company::command-selection command))))
      (destructuring-bind (r x y) second-card
        (declare (ignore x y))
        (rogue-company::click-card command b camera r :toggle)
        (is (equal '(0 5) (sort (copy-list (rogue-company::command-selection command)) #'<)))))
    ;; Maj : de la dernière carte cliquée sans Maj à celle-ci (ordre des cartes :
    ;; 0 5 1 2 …).
    (rogue-company::click-card command b camera (aref (rogue-company::battle-regiments b) 5))
    (rogue-company::click-card command b camera (aref (rogue-company::battle-regiments b) 2) :range)
    (is (equal '(5 1 2) (rogue-company::command-selection command)))
    (rogue-company::click-card command b camera (aref (rogue-company::battle-regiments b) 0) :range)
    (is (equal '(0 5) (rogue-company::command-selection command)) "vers la gauche aussi")
    (is (null (rogue-company::card-at b 5 5)) "rien hors des cartes")
    (is (string= "Chevau-légers" (rogue-company::short-name (aref (rogue-company::battle-regiments b) 8))))))

(test select-all-takes-the-commandable-regiments
  (let* ((b (rogue-company::make-ai-battle))
         (command (make-instance 'rogue-company::player-command)))
    (setf (rogue-company::regiment-alive (aref (rogue-company::battle-regiments b) 3)) 0)
    (rogue-company::select-all command b)
    (is (equal '(0 1 2 4 5 6 7 8 9 10) (rogue-company::command-selection command))
        "les rouges vivants, pas les bleus")))

(test ctrl-click-in-the-field-adds-like-the-cards
  (let* ((b (command-battle))
         (command (make-instance 'rogue-company::player-command))
         (rs (regiments b)))
    (rogue-company::click-regiment command (first rs) nil)
    (rogue-company::click-regiment command (second rs) t)
    (is (equal '(0 1) (sort (copy-list (rogue-company::command-selection command)) #'<)))
    (rogue-company::click-regiment command nil t)
    (is (= 2 (length (rogue-company::command-selection command))) "Ctrl dans le vide : rien ne change")
    (rogue-company::click-regiment command (first rs) t)
    (is (equal '(1) (rogue-company::command-selection command)) "Ctrl : retiré")
    (rogue-company::click-regiment command (third rs) t)
    (is (equal '(1) (rogue-company::command-selection command)) "Ctrl sur un ennemi : rien ne change")
    (rogue-company::click-regiment command nil nil)
    (is (null (rogue-company::command-selection command)) "dans le vide : plus rien")
    (rogue-company::box-select command '(0) nil)
    (rogue-company::box-select command '(1) t)
    (is (equal '(0 1) (sort (copy-list (rogue-company::command-selection command)) #'<)) "cadre + Ctrl")))

(test grouping-takes-the-first-free-digit
  "G (TOGGLE-GROUP) : le groupe prend le premier chiffre libre ; défait, il le
rend."
  (let* ((b (rogue-company::make-ai-battle))
         (command (make-instance 'rogue-company::player-command))
         (rs (regiments b)))
    (setf (rogue-company::command-selection command) '(6))
    (rogue-company::assign-hotkey command 1)
    (rogue-company::toggle-group b (list (first rs) (second rs)) command)
    (is (equal '(0 1) (sort (copy-list (aref (rogue-company::command-hotkeys command) 2)) #'<))
        "le 1 est pris : le 2")
    (rogue-company::choose-group-formation b (list (third rs) (fourth rs)) :line command)
    (is (equal '(2 3) (sort (copy-list (aref (rogue-company::command-hotkeys command) 3)) #'<))
        "un bouton de formation qui groupe : le 3")
    (rogue-company::toggle-group b (list (first rs) (second rs)) command)
    (is (null (aref (rogue-company::command-hotkeys command) 2)) "défait : le 2 est rendu")
    (is (= 2 (rogue-company::free-hotkey command b)))))
