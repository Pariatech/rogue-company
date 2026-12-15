(in-package #:rogue-company)

;;; Commandement du joueur : il choisit des régiments de son camp
;;; (*PLAYER-SIDE*) à la souris et leur donne des ordres.
;;;
;;; Clic gauche : choisit le régiment sous la souris (Ctrl ou Cmd : l'ajoute ou
;;; le retire, comme sur les cartes) ; dans le vide, vide la sélection (sauf
;;; avec Ctrl). Glisser du clic gauche : cadre de sélection (Ctrl : ajouté). Clic droit : sur un ennemi, l'attaque (à distance pour des
;;; tireurs ; Ctrl : au contact) ; ailleurs, marche vers ce
;;; point, les régiments choisis gardant leurs places relatives. Glisser du clic
;;; droit choisit l'orientation d'arrivée (du point enfoncé vers la souris) ;
;;; sans glisser, front dans le sens de la marche. Ctrl + clic droit : en ligne,
;;; les régiments choisis côte à côte centrés sur ce point (COMMAND-LINE), dans
;;; l'ordre où ils sont de gauche à droite ; glisser choisit aussi le front.
;;; G (ou L) : groupe les régiments choisis, qui prennent le premier chiffre
;;; libre ; une marche ou une halte donnée au groupe entier le replace,
;;; positions relatives gardées (groups.lisp) ; G sur un groupe le défait (il
;;; quitte son chiffre). Ctrl (ou Cmd) + 1 à 9 : la sélection va sur ce
;;; chiffre et, de deux régiments ou plus, en forme un groupe (places prises
;;; là, gardées ensuite) ; 1 à 9 la rappelle (Maj : l'ajoute), deux fois de suite centre la
;;; caméra dessus. Ctrl (ou Cmd) + A : tous les régiments. Une barre de boutons en bas à droite : Rangs - et Rangs +
;;; (un rang de moins ou de plus à chaque régiment choisi), et avec deux
;;; régiments ou plus choisis, Grouper / Dégrouper, et les formations du groupe (Libre,
;;; Ligne, Deux lignes, Tercio, Colonne ; groups.lisp), qui groupent d'abord la
;;; sélection au besoin. T : halte sur place. E : exercice suivant (carré pour les piques, exercices
;;; de tir pour les tireurs). P : posture suivante.
;;;
;;; Les fonctions d'ordre prennent la bataille et des coordonnées du monde, sans
;;; raylib : elles se testent sans fenêtre. Tout ordre du joueur passe par
;;; PLAYER-ORDER, qui l'exécute (EXECUTE-ORDER) et l'inscrit au journal de la
;;; bataille avec son tick (BATTLE-ORDER-LOG) : de quoi revoir la bataille
;;; (replay.lisp).

(defparameter *player-side* 0 "Camp du joueur : 0, les rouges.")

(defparameter *click-slop* 6
  "Au-delà de ce déplacement de la souris, en pixels, un clic devient un glisser.")

(defparameter *pick-radius* 2f0
  "Distance, en mètres, d'un soldat au point cliqué pour choisir son régiment.")

(defparameter *line-gap* 3f0
  "Intervalle, en mètres, entre deux régiments mis en ligne (COMMAND-LINE).")

(defparameter *selection-color* '(255 230 120 255))
(defparameter *move-order-color* '(120 230 120 200))
(defparameter *attack-order-color* '(240 90 80 220))
(defparameter *command-text-size* 18 "Taille nominale du texte du panneau (TEXT-SIZE).")

(defparameter *drill-names*
  '((nil . "en bloc") (:square . "carré") (:at-will . "feu à volonté") (:volley . "salve")
    (:countermarch . "contremarche") (:fire-by-rank . "feu par rang") (:salvo . "salvée")))

(defparameter *stance-names* '((:hold . "tenir") (:chase . "poursuite") (:skirmish . "tirailleurs")))

(defclass player-command ()
  ((selection :initform nil :accessor command-selection
              :documentation "Indices des régiments choisis.")
   (left-press :initform nil :accessor command-left-press
               :documentation "(x . y) à l'écran où le bouton gauche a été enfoncé, ou NIL.")
   (right-press :initform nil :accessor command-right-press)
   (hotkeys :initform (make-array 10 :initial-element nil) :reader command-hotkeys
            :documentation "Chiffre -> indices des régiments qui y sont rangés (Ctrl + chiffre).")
   (last-recall :initform nil :accessor command-last-recall
                :documentation "(chiffre . temps réel) du dernier rappel : un second rappel
du même chiffre peu après centre la caméra.")
   (deploy-zone :initform nil :accessor command-deploy-zone
                :documentation "Zone (x0 y0 x1 y1) pendant le déploiement (deployment.lisp),
NIL en bataille : chaque ordre y pose aussitôt les régiments, et pas d'attaque.")
   (last-card :initform nil :accessor command-last-card
              :documentation "(indice . temps réel) du dernier clic sur une carte (cards.lisp).")
   (card-anchor :initform nil :accessor command-card-anchor
                :documentation "Indice de la dernière carte cliquée sans Maj : départ d'un Maj + clic.")
   (card-text :initform (make-text-buffer) :reader command-card-text
              :documentation "Chiffres des cartes, réécrits sans allouer.")
   (card-names :initform (make-hash-table) :reader command-card-names
               :documentation "Indice -> nom court de la carte du régiment.")
   (panel :initform (make-hash-table) :reader command-panel
          :documentation "Indice -> (clé . texte) : lignes du panneau, refaites quand la clé change."))
  (:documentation "Sélection et saisie des ordres du joueur."))

;;; Choix des régiments

(defun commandable-p (regiment)
  (and (= (regiment-side regiment) *player-side*)
       (plusp (regiment-alive regiment))
       (not (regiment-routed-p regiment))))

(defun regiment-at (battle x y)
  "Régiment vivant dont un soldat est le plus près du point X, Y du monde, à
moins de *PICK-RADIUS*, ou NIL."
  (let ((soldiers (battle-soldiers battle)) (best nil) (best-d *pick-radius*))
    (loop for regiment across (battle-regiments battle)
          when (plusp (regiment-alive regiment))
            do (loop for i from (regiment-start regiment) below (regiment-end regiment)
                     for d = (sqrt (+ (expt (- (aref (soldiers-x soldiers) i) x) 2)
                                      (expt (- (aref (soldiers-y soldiers) i) y) 2)))
                     when (< d best-d) do (setf best regiment best-d d)))
    best))

(defun regiments-in-box (battle x0 y0 x1 y1)
  "Régiments du joueur dont le centre est dans le rectangle X0 Y0 X1 Y1 du monde."
  (let ((soldiers (battle-soldiers battle))
        (left (min x0 x1)) (right (max x0 x1)) (top (min y0 y1)) (bottom (max y0 y1)))
    (loop for regiment across (battle-regiments battle)
          when (and (commandable-p regiment)
                    (multiple-value-bind (x y) (regiment-centroid regiment soldiers)
                      (and (<= left x right) (<= top y bottom))))
            collect (regiment-index regiment))))

(defun selected-regiments (command battle)
  "Régiments choisis encore commandables ; les autres quittent la sélection."
  (let ((regiments (battle-regiments battle)))
    (setf (command-selection command)
          (remove-if-not (lambda (k) (and (< k (length regiments))
                                          (commandable-p (aref regiments k))))
                         (command-selection command)))
    (mapcar (lambda (k) (aref regiments k)) (command-selection command))))

;;; Ordres

(defun move-places (battle regiments x y &optional facing)
  "Places d'une marche de REGIMENTS vers X, Y : liste de (régiment x y front).
Chaque unité (un groupe de régiments, ou un régiment seul, COMMAND-UNITS)
garde sa place par rapport à leur centre commun, qui va en X, Y ; fronts vers
FACING (radians) s'il est donné, la disposition tournant d'autant ; sinon dans
le sens de la marche. Un groupe replace ses régiments à leurs places."
  (when regiments
    (let* ((soldiers (battle-soldiers battle))
           (units (command-units regiments))
           (centers (mapcar (lambda (u) (multiple-value-list (unit-center u soldiers))) units))
           (cx (/ (reduce #'+ centers :key #'first) (length centers)))
           (cy (/ (reduce #'+ centers :key #'second) (length centers)))
           (dx (- x cx)) (dy (- y cy))
           (heading (cond (facing (float facing 1f0))
                          ((> (+ (* dx dx) (* dy dy)) 1f0) (float (atan dy dx) 1f0))))
           ;; Rotation de la disposition : de l'ancien front au nouveau.
           (turn (if (and facing heading)
                     (wrap-angle (- heading (unit-facing (first units))))
                     0f0))
           (c (cos turn)) (s (sin turn)))
      (loop for unit in units
            for (ux uy) in centers
            for ox = (- ux cx) for oy = (- uy cy)
            append (unit-placements unit
                                    (+ x (- (* c ox) (* s oy)))
                                    (+ y (+ (* s ox) (* c oy)))
                                    (or heading (unit-facing unit)))))))

(defun command-move (battle regiments x y &optional facing)
  "Envoie REGIMENTS vers le point X, Y, en gardant la disposition des unités
(MOVE-PLACES) ; un groupe y garde aussi son orientation."
  (let ((places (move-places battle regiments x y facing)))
    (loop for (regiment px py front) in places
          do (order-move regiment px py front))
    (sync-group-facings regiments places)))

(defun sync-group-facings (regiments places)
  "Après un ordre donné régiment par régiment (PLACES : (régiment x y front)),
l'orientation de chaque groupe touché devient le front de ses régiments, et ils
marchent au pas du plus lent."
  (dolist (unit (command-units regiments))
    (when (typep unit 'regiment-group)
      (let ((pace (group-pace (group-members unit))))
        (dolist (regiment (group-members unit))
          (when (member regiment regiments) (setf (regiment-pace regiment) pace))))
      (let ((entry (find-if (lambda (e) (eq (regiment-group (first e)) unit)) places)))
        (when entry (setf (group-facing unit) (fourth entry)))))))

(defun line-facing (battle regiments x y facing)
  "Front d'une mise en ligne de REGIMENTS en X, Y : FACING s'il est donné, sinon
le sens de la marche depuis leur centre commun, ou le front du premier s'ils y
sont déjà."
  (if facing
      (float facing 1f0)
      (let* ((soldiers (battle-soldiers battle))
             (centers (mapcar (lambda (u) (multiple-value-list (unit-center u soldiers)))
                              (command-units regiments)))
             (dx (- x (/ (reduce #'+ centers :key #'first) (length centers))))
             (dy (- y (/ (reduce #'+ centers :key #'second) (length centers)))))
        (if (> (+ (* dx dx) (* dy dy)) 1f0)
            (float (atan dy dx) 1f0)
            (unit-facing (first (command-units regiments)))))))

(defun line-places (battle regiments x y facing)
  "Places d'une mise en ligne : liste de (régiment x y), unités côte à côte le
long du front FACING, centrées sur X, Y, *LINE-GAP* entre deux, rangées de gauche
à droite selon leur position actuelle (elles ne se croisent pas en chemin) ; un
groupe compte pour son étendue et garde sa disposition."
  (let* ((soldiers (battle-soldiers battle))
         (rx (- (sin facing))) (ry (cos facing)) ; vers la droite du front
         (sorted (sort (command-units regiments) #'<
                       :key (lambda (u) (multiple-value-bind (cx cy) (unit-center u soldiers)
                                          (+ (* cx rx) (* cy ry))))))
         (extents (mapcar (lambda (u) (multiple-value-list (unit-lateral-extent u))) sorted))
         (total (+ (reduce #'+ extents :key (lambda (e) (- (second e) (first e))))
                   (* *line-gap* (1- (length sorted)))))
         (offset (* -0.5f0 total)))
    (loop for unit in sorted
          for (left right) in extents
          for center = (- offset left)
          append (loop for (regiment px py) in (unit-placements unit (+ x (* center rx))
                                                                 (+ y (* center ry)) facing)
                       collect (list regiment px py))
          do (incf offset (+ (- right left) *line-gap*)))))

(defun command-line (battle regiments x y &optional facing)
  "Met REGIMENTS en ligne, côte à côte centrés sur X, Y (LINE-PLACES), fronts
vers FACING s'il est donné, sinon dans le sens de la marche."
  (when regiments
    (let ((facing (line-facing battle regiments x y facing)))
      (loop for (regiment px py) in (line-places battle regiments x y facing)
            do (order-move regiment px py facing))
      (dolist (unit (command-units regiments))
        (when (typep unit 'regiment-group)
          (setf (group-facing unit) facing)
          (let ((pace (group-pace (group-members unit))))
            (dolist (regiment (group-members unit))
              (when (member regiment regiments) (setf (regiment-pace regiment) pace)))))))))

(defun command-attack (regiments target &optional melee)
  "Lance chacun de REGIMENTS sur TARGET, groupé ou non. Des tireurs attaquent à
distance, sauf avec MELEE (Ctrl) : au contact."
  (dolist (regiment regiments)
    (order-attack regiment target :melee melee)))

(defun command-halt (battle regiments)
  "Arrête REGIMENTS où ils sont, front inchangé ; un groupe se reforme à ses
places autour de son centre."
  (let ((soldiers (battle-soldiers battle)))
    (dolist (unit (command-units regiments))
      (multiple-value-bind (x y) (unit-center unit soldiers)
        (order-unit-move unit x y (unit-facing unit))))))

(defun drill-choices (regiment)
  "Exercices possibles de REGIMENT, dans l'ordre de E."
  (let ((primary (stats-primary (regiment-stats regiment))))
    (cond ((attack-volley-p primary) '(:at-will :volley :countermarch :fire-by-rank :salvo))
          ((and (eq (attack-kind primary) :melee) (plusp (attack-min-reach primary))
                (not (getf (stats-loadout (regiment-stats regiment)) :mount)))
           '(nil :square))
          (t nil))))

(defparameter *max-ranks* 32 "Rangs d'un régiment au plus (SET-REGIMENT-RANKS).")

(defun max-ranks (regiment)
  (max 1 (min *max-ranks* (regiment-alive regiment))))

(defun ranks-adjustable-p (regiment)
  "Vrai si le joueur peut changer les rangs de REGIMENT : pas aux exercices qui
fixent la profondeur (salve, feu par rang, salvée) ni en carré."
  (not (member (regiment-drill regiment) '(:volley :fire-by-rank :salvo :square))))

(defun set-regiment-ranks (battle regiment ranks)
  "Met REGIMENT sur RANKS rangs (de 1 à MAX-RANKS), files refaites d'autant, puis
reformation sur place. Dans un groupe en formation prédéfinie, les places sont
refaites (RELAYOUT-GROUP), ses largeurs ayant changé, sans que personne ne
bouge : le groupe les prendra à sa prochaine marche."
  (declare (ignore battle))
  (when (ranks-adjustable-p regiment)
    (let ((ranks (max 1 (min (max-ranks regiment) ranks)))
          (formation (regiment-formation regiment)))
      (setf (formation-ranks formation) ranks
            (formation-fixed-files formation) (ceiling (max 1 (regiment-alive regiment)) ranks)
            (regiment-reform-pending-p regiment) t
            (regiment-slots-dirty-p regiment) t)
      (let ((group (regiment-group regiment)))
        (when group (relayout-group group)))))
  regiment)

(defun set-regiment-drill (regiment drill)
  "Passe REGIMENT à l'exercice DRILL : rangs et files refaits comme à sa création
(ADD-REGIMENT), puis reformation."
  (let* ((stats (regiment-stats regiment))
         (formation (regiment-formation regiment))
         (base (stats-ranks stats))
         (ranks (case drill
                  ((:fire-by-rank :salvo) (min base *rank-fire-ranks*))
                  (:volley (min base *volley-ranks*))
                  (t base))))
    (setf (regiment-drill regiment) drill
          (formation-ranks formation) ranks
          (formation-fixed-files formation) (ceiling (max 1 (regiment-alive regiment)) ranks)
          (regiment-reform-pending-p regiment) t
          (regiment-slots-dirty-p regiment) t)
    (set-file-spacing regiment (regiment-base-file-spacing regiment))
    regiment))

(defun next-drill (regiment)
  "Exercice qui suit celui de REGIMENT dans DRILL-CHOICES (E), ou NIL s'il n'en
a pas."
  (let ((choices (drill-choices regiment)))
    (and choices
         (or (second (member (regiment-drill regiment) choices))
             (first choices)))))

(defun cycle-drill (regiment)
  (when (drill-choices regiment)
    (set-regiment-drill regiment (next-drill regiment))))

(defun stance-choices (regiment)
  (cond ((ranged-regiment-p regiment) '(:hold :skirmish))
        (t '(:hold :chase))))

(defun next-stance (regiment)
  (let ((choices (stance-choices regiment)))
    (or (second (member (regiment-stance regiment) choices)) (first choices))))

(defun cycle-stance (regiment)
  (setf (regiment-stance regiment) (next-stance regiment)))

;;; Ordres enregistrés

(defun execute-order (battle spec)
  "Exécute l'ordre SPEC, une liste de données seulement (indices de régiments,
nombres, mots-clés), pour qu'il s'écrive et se relise tel quel :
  (:move indices x y orientation-ou-NIL)  COMMAND-MOVE
  (:line indices x y orientation-ou-NIL)  COMMAND-LINE
  (:attack indices cible [:melee])        COMMAND-ATTACK (Ctrl : :melee)
  (:halt indices)                         COMMAND-HALT
  (:drill indice exercice)                SET-REGIMENT-DRILL
  (:stance indice posture)
  (:place indice x y orientation)         ORDER-MOVE d'un seul régiment (R)
  (:charge camps)                         ORDER-CHARGE (C)
  (:link indices)                         GROUP-REGIMENTS (L, groups.lisp)
  (:unlink indices)                       UNGROUP-REGIMENTS
  (:formation indices formation)          SET-GROUP-FORMATION, groupe du premier
  (:ranks indice rangs)                   SET-REGIMENT-RANKS (boutons Rangs - / +)
  (:deploy indices x0 y0 x1 y1)           DEPLOY-REGIMENTS (déploiement, deployment.lisp)
  (:disposition indices disposition)      ancien ordre (Tercio), sans effet : les
                                          replays d'avant les groupes se relisent"
  (let ((regiments (battle-regiments battle)))
    (flet ((pick (indices) (mapcar (lambda (k) (aref regiments k)) indices)))
      (destructuring-bind (kind &rest args) spec
        (ecase kind
          (:move (destructuring-bind (indices x y facing) args
                   (command-move battle (pick indices) x y facing)))
          (:line (destructuring-bind (indices x y facing) args
                   (command-line battle (pick indices) x y facing)))
          (:attack (destructuring-bind (indices target &optional mode) args
                     (command-attack (pick indices) (aref regiments target) (eq mode :melee))))
          (:halt (command-halt battle (pick (first args))))
          (:drill (destructuring-bind (index drill) args
                    (set-regiment-drill (aref regiments index) drill)))
          (:stance (destructuring-bind (index stance) args
                     (setf (regiment-stance (aref regiments index)) stance)))
          (:place (destructuring-bind (index x y facing) args
                    (order-move (aref regiments index) x y facing)))
          (:charge (order-charge battle :sides (first args)))
          (:link (group-regiments battle (pick (first args))))
          (:unlink (ungroup-regiments battle (pick (first args))))
          (:formation (destructuring-bind (indices formation) args
                        (let ((group (regiment-group (aref regiments (first indices)))))
                          (when (and group (member formation *group-formations*))
                            (set-group-formation group formation (battle-soldiers battle))))))
          (:ranks (destructuring-bind (index ranks) args
                    (set-regiment-ranks battle (aref regiments index) ranks)))
          (:deploy (destructuring-bind (indices x0 y0 x1 y1) args
                     (deploy-regiments battle indices x0 y0 x1 y1)))
          (:disposition nil))))))

(defun player-order (battle spec)
  "Exécute l'ordre SPEC du joueur et l'inscrit au journal de BATTLE, avec le tick
où il prend effet (avant ce tick)."
  (execute-order battle spec)
  (vector-push-extend (cons (battle-tick-count battle) (copy-tree spec))
                      (battle-order-log battle))
  spec)

;;; Saisie

(defun mouse-world (camera)
  (screen->world camera (float (mouse-x) 1f0) (float (mouse-y) 1f0)))

(defun mouse-moved-p (press)
  (and press
       (> (max (abs (- (mouse-x) (car press)))
               (abs (- (mouse-y) (cdr press))))
          *click-slop*)))

;;; Barre de groupe : boutons en bas à droite

(defparameter *group-buttons*
  '((:group "Grouper") (:free "Libre") (:line "Ligne") (:two-lines "Deux lignes")
    (:tercio "Tercio") (:column "Colonne"))
  "Boutons de la barre de groupe : Grouper (ou Dégrouper), puis les formations.")

(defparameter *group-button-text* 16 "Taille nominale du texte des boutons.")

(defun selection-group (regiments)
  "Le groupe que forment exactement REGIMENTS, ou NIL."
  (let ((group (and regiments (regiment-group (first regiments)))))
    (and group
         (every (lambda (r) (eq (regiment-group r) group)) regiments)
         (= (length regiments) (length (group-members group)))
         group)))

(defun toggle-group (battle regiments &optional command)
  "Défait le groupe de REGIMENTS s'ils en forment un (ils quittent leur chiffre),
sinon les groupe (deux au moins) : le groupe prend le premier chiffre libre.
Sans COMMAND, les chiffres ne changent pas."
  (let ((indices (mapcar #'regiment-index regiments))
        (group (regiment-group (first regiments))))
    (cond ((and group (every (lambda (r) (eq (regiment-group r) group)) regiments))
           (player-order battle (list :unlink indices))
           (when command (forget-hotkeys command regiments)))
          ((rest regiments)
           (player-order battle (list :link indices))
           (when command (hotkey-new-group command battle regiments))))))

(defun choose-group-formation (battle regiments formation &optional command)
  "Met REGIMENTS dans la formation FORMATION, après les avoir groupés s'ils ne
forment pas déjà un groupe (qui prend alors le premier chiffre libre)."
  (when (rest regiments)
    (let ((indices (mapcar #'regiment-index regiments)))
      (unless (selection-group regiments)
        (player-order battle (list :link indices))
        (when command (hotkey-new-group command battle regiments)))
      (player-order battle (list :formation indices formation)))))

(defparameter *rank-buttons* '((:fewer-ranks "Rangs -") (:more-ranks "Rangs +"))
  "Boutons des rangs, avant ceux du groupe : un rang de moins ou de plus à chaque
régiment choisi (SET-REGIMENT-RANKS).")

(defun bar-buttons (regiments)
  "Boutons de la barre pour REGIMENTS : les rangs dès un régiment choisi, le
groupe et ses formations dès deux."
  (cond ((rest regiments) (append *rank-buttons* *group-buttons*))
        (regiments *rank-buttons*)))

(defun group-button-label (kind regiments)
  (case kind
    (:group (if (selection-group regiments) "Dégrouper" "Grouper"))
    ((:fewer-ranks :more-ranks) (second (assoc kind *rank-buttons*)))
    (t (second (assoc kind *group-buttons*)))))

(defmacro do-group-buttons ((kind label x y width height) regiments &body body)
  "Exécute BODY pour chaque bouton de la barre (BAR-BUTTONS), de gauche à
droite, avec sa place à l'écran. Rien sans régiment choisi."
  (let ((size (gensym)) (pad (gensym)) (total (gensym)) (regs (gensym)) (entry (gensym))
        (buttons (gensym)))
    `(let* ((,regs ,regiments)
            (,buttons (bar-buttons ,regs)))
       (when ,buttons
         (let* ((,size (text-size *group-button-text*))
                (,pad 10)
                (,height (+ ,size 12))
                (,y (- (cards-top) 8 ,height))
                (,total (loop for ,entry in ,buttons
                              sum (+ (measure-text (group-button-label (first ,entry) ,regs) ,size)
                                     (* 2 ,pad) 6)))
                (,x (- *window-width* 10 ,total)))
           (dolist (,entry ,buttons)
             (let* ((,kind (first ,entry))
                    (,label (group-button-label ,kind ,regs))
                    (,width (+ (measure-text ,label ,size) (* 2 ,pad))))
               ,@body
               (incf ,x (+ ,width 6)))))))))

(defun group-button-at (regiments mx my)
  "Bouton de la barre de groupe sous le point MX, MY de l'écran, ou NIL."
  (do-group-buttons (kind label x y width height) regiments
    (declare (ignorable label))
    (when (and (<= x mx (+ x width)) (<= y my (+ y height)))
      (return-from group-button-at kind)))
  nil)

(defun press-group-button (battle regiments kind &optional command)
  (case kind
    (:group (toggle-group battle regiments command))
    ((:fewer-ranks :more-ranks)
     (dolist (regiment regiments)
       (when (ranks-adjustable-p regiment)
         (let ((ranks (+ (formation-ranks (regiment-formation regiment))
                         (if (eq kind :more-ranks) 1 -1))))
           (when (<= 1 ranks (max-ranks regiment))
             (player-order battle (list :ranks (regiment-index regiment) ranks)))))))
    (t (choose-group-formation battle regiments kind command))))

(defun draw-group-buttons (regiments)
  (let ((group (selection-group regiments))
        (mx (mouse-x)) (my (mouse-y)))
    (do-group-buttons (kind label x y width height) regiments
      (let ((active (and group (eq kind (group-formation group))))
            (hover (and (<= x mx (+ x width)) (<= y my (+ y height)))))
        (draw-rectangle x y width height (cond (active '(150 115 40 230))
                                               (hover '(80 80 90 230))
                                               (t '(30 30 36 210))))
        (draw-text label (+ x 10) (+ y 6) (text-size *group-button-text*)
                   (if active :white :lightgray))))))

(defun ctrl-down-p ()
  (or (key-down-p :key-left-control) (key-down-p :key-right-control)))

;;; Raccourcis de sélection : 1 à 9

(defparameter *hotkey-keys*
  #((:key-zero :key-kp-0) (:key-one :key-kp-1) (:key-two :key-kp-2) (:key-three :key-kp-3)
    (:key-four :key-kp-4) (:key-five :key-kp-5) (:key-six :key-kp-6) (:key-seven :key-kp-7)
    (:key-eight :key-kp-8) (:key-nine :key-kp-9))
  "Touches de chaque chiffre : rangée du haut (même en AZERTY : la touche, pas le
caractère) et pavé numérique.")

(defparameter *hotkey-double-seconds* 0.4
  "Deux rappels du même chiffre en moins de ce temps centrent la caméra.")

(defun store-hotkey (command digit indices)
  "Range les régiments INDICES sur DIGIT (1 à 9), seuls ; vide, le vide. Un
régiment n'est que sur un chiffre : il quitte les autres."
  (let ((hotkeys (command-hotkeys command)))
    (dotimes (k (length hotkeys))
      (setf (aref hotkeys k) (set-difference (aref hotkeys k) indices)))
    (setf (aref hotkeys digit) (copy-list indices))))

(defun assign-hotkey (command digit)
  "Range la sélection de COMMAND sur DIGIT (1 à 9) ; une sélection vide le vide."
  (store-hotkey command digit (command-selection command)))

(defun free-hotkey (command battle)
  "Premier chiffre de 1 à 9 où aucun régiment commandable n'est rangé, ou NIL."
  (loop for digit from 1 to 9
        when (notany (lambda (k) (commandable-p (aref (battle-regiments battle) k)))
                     (aref (command-hotkeys command) digit))
          return digit))

(defun hotkey-new-group (command battle regiments)
  "Un groupe vient de se former de REGIMENTS : il prend le premier chiffre libre
(FREE-HOTKEY), s'il en reste un."
  (let ((digit (free-hotkey command battle)))
    (when digit
      (store-hotkey command digit (mapcar #'regiment-index regiments)))))

(defun forget-hotkeys (command regiments)
  "REGIMENTS quittent leur chiffre (leur groupe est défait)."
  (let ((hotkeys (command-hotkeys command))
        (indices (mapcar #'regiment-index regiments)))
    (dotimes (k (length hotkeys))
      (setf (aref hotkeys k) (set-difference (aref hotkeys k) indices)))))

(defun recall-hotkey (command battle digit &optional add)
  "Choisit les régiments rangés sur DIGIT encore commandables (ADD : les ajoute à
la sélection). Renvoie la nouvelle sélection, ou NIL si DIGIT est vide."
  (let* ((regiments (battle-regiments battle))
         (stored (remove-if-not (lambda (k) (commandable-p (aref regiments k)))
                                (aref (command-hotkeys command) digit))))
    (when stored
      (setf (command-selection command)
            (if add (union (command-selection command) stored) (copy-list stored))))))

(defun regiment-hotkey (command regiment)
  "Chiffre où REGIMENT est rangé, ou NIL."
  (position (regiment-index regiment) (command-hotkeys command) :test #'member))

(defun command-card-name (command regiment)
  "Nom court de la carte de REGIMENT, calculé une fois."
  (let ((names (command-card-names command)))
    (or (gethash (regiment-index regiment) names)
        (setf (gethash (regiment-index regiment) names) (short-name regiment)))))

(defun center-camera-on (camera regiments soldiers)
  (when regiments
    (let ((sx 0f0) (sy 0f0))
      (dolist (regiment regiments)
        (multiple-value-bind (x y) (regiment-centroid regiment soldiers)
          (incf sx x) (incf sy y)))
      (setf (camera-x camera) (/ sx (length regiments))
            (camera-y camera) (/ sy (length regiments))))))

(defun hotkey-group (command battle digit)
  "Groupe les régiments de la sélection de COMMAND, rangée sur DIGIT, s'ils sont
deux ou plus et ne forment pas déjà ce groupe : leurs places sont prises là où
ils sont, et gardées à chaque marche (groups.lisp)."
  (declare (ignore digit))
  (let ((regiments (selected-regiments command battle)))
    (when (rest regiments)
      (let ((group (regiment-group (first regiments))))
        (unless (and group
                     (every (lambda (r) (eq (regiment-group r) group)) regiments)
                     (= (length regiments) (length (group-members group))))
          (player-order battle (list :link (mapcar #'regiment-index regiments))))))))

(defun select-all (command battle)
  "Choisit tous les régiments commandables du joueur."
  (setf (command-selection command)
        (loop for regiment across (battle-regiments battle)
              when (commandable-p regiment) collect (regiment-index regiment))))

(defun update-hotkeys (command battle camera shift)
  "Ctrl (ou Cmd) + chiffre : range la sélection et la groupe (HOTKEY-GROUP) ;
chiffre : la rappelle, deux fois de suite : centre la caméra dessus. Ctrl (ou
Cmd) + A (ou Q, le A de l'AZERTY) : tout choisir."
  (when (and (or (ctrl-down-p) (key-down-p :key-left-super) (key-down-p :key-right-super))
             (or (key-pressed-p :key-a) (key-pressed-p :key-q)))
    (select-all command battle))
  (loop for digit from 1 to 9
        when (some #'key-pressed-p (aref *hotkey-keys* digit))
          do (if (or (ctrl-down-p) (key-down-p :key-left-super) (key-down-p :key-right-super))
                 (progn (assign-hotkey command digit)
                        (hotkey-group command battle digit))
                 (let ((now (/ (get-internal-real-time) (float internal-time-units-per-second)))
                       (last (command-last-recall command)))
                   (when (recall-hotkey command battle digit shift)
                     (if (and last (= (car last) digit)
                              (< (- now (cdr last)) *hotkey-double-seconds*))
                         (progn (center-camera-on camera (selected-regiments command battle)
                                                  (battle-soldiers battle))
                                (setf (command-last-recall command) nil))
                         (setf (command-last-recall command) (cons digit now))))))))

(defun update-command (command battle camera)
  "Lit la souris et les touches de commandement, une fois par image. Pendant le
déploiement, un ordre donné pose aussitôt les régiments (ordre :DEPLOY)."
  (let ((logged (length (battle-order-log battle))))
    (update-command-1 command battle camera)
    (let ((zone (command-deploy-zone command)))
      (when (and zone (> (length (battle-order-log battle)) logged))
        (player-order battle (deploy-order battle zone))))))

(defun toggle-key-down-p ()
  "Ctrl ou Cmd tenu : ajouter à la sélection ou en retirer."
  (or (ctrl-down-p) (key-down-p :key-left-super) (key-down-p :key-right-super)))

(defun click-regiment (command regiment add)
  "Clic gauche sur REGIMENT dans le champ (NIL : dans le vide). Seul, il est
choisi, ou la sélection se vide ; avec ADD (Ctrl ou Cmd), il est ajouté ou
retiré, et le vide ne change rien. Il devient le départ d'un Maj + clic sur
les cartes."
  (cond ((not (and regiment (commandable-p regiment)))
         (unless add (setf (command-selection command) nil)))
        (t
         (let ((k (regiment-index regiment)))
           (setf (command-card-anchor command) k
                 (command-selection command)
                 (cond ((not add) (list k))
                       ((member k (command-selection command)) (remove k (command-selection command)))
                       (t (cons k (command-selection command)))))))))

(defun box-select (command boxed add)
  "Cadre de sélection : les régiments BOXED, ajoutés à la sélection avec ADD."
  (setf (command-selection command)
        (if add (union (command-selection command) boxed) boxed)))

(defun update-command-1 (command battle camera)
  (let ((shift (or (key-down-p :key-left-shift) (key-down-p :key-right-shift)))
        (add (toggle-key-down-p))
        (move (if (ctrl-down-p) :line :move)))
    (update-hotkeys command battle camera shift)
    ;; Bouton gauche : sur la barre de groupe, un bouton ; ailleurs, clic (choix)
    ;; ou glisser (cadre).
    (when (mouse-button-pressed-p :mouse-button-left)
      (let ((button (group-button-at (selected-regiments command battle) (mouse-x) (mouse-y)))
            (card (card-at battle (mouse-x) (mouse-y))))
        (cond (button (press-group-button battle (selected-regiments command battle) button command))
              (card (click-card command battle camera card
                                (cond (shift :range) (add :toggle))))
              (t (setf (command-left-press command) (cons (mouse-x) (mouse-y)))))))
    (when (and (command-left-press command) (mouse-button-released-p :mouse-button-left))
      (let ((press (command-left-press command)))
        (setf (command-left-press command) nil)
        (if (mouse-moved-p press)
            (multiple-value-bind (x0 y0) (screen->world camera (float (car press) 1f0)
                                                        (float (cdr press) 1f0))
              (multiple-value-bind (x1 y1) (mouse-world camera)
                (box-select command (regiments-in-box battle x0 y0 x1 y1) add)))
            (multiple-value-bind (x y) (mouse-world camera)
              (click-regiment command (regiment-at battle x y) add)))))
    ;; Bouton droit : l'ordre, au point enfoncé ; glisser choisit l'orientation.
    (when (raylib:is-mouse-button-pressed :mouse-button-right)
      (setf (command-right-press command) (cons (raylib:get-mouse-x) (raylib:get-mouse-y))))
    (when (and (command-right-press command) (raylib:is-mouse-button-released :mouse-button-right))
      (let ((press (command-right-press command))
            (regiments (selected-regiments command battle)))
        (setf (command-right-press command) nil)
        (when regiments
          (multiple-value-bind (x y) (screen->world camera (float (car press) 1f0)
                                                    (float (cdr press) 1f0))
            (let ((target (regiment-at battle x y)))
              (let ((indices (mapcar #'regiment-index regiments)))
                (cond ((and target (/= (regiment-side target) *player-side*)
                            (command-deploy-zone command))
                       ;; Pas d'attaque pendant le déploiement.
                       nil)
                      ((and target (/= (regiment-side target) *player-side*)
                            (not (regiment-routed-p target)))
                       ;; Ctrl : au contact, même pour des tireurs.
                       (player-order battle (if (eq move :line)
                                                (list :attack indices (regiment-index target) :melee)
                                                (list :attack indices (regiment-index target)))))
                      ((mouse-moved-p press)
                       (multiple-value-bind (mx my) (mouse-world camera)
                         (player-order battle (list move indices x y
                                                    (float (atan (- my y) (- mx x)) 1f0)))))
                      (t (player-order battle (list move indices x y nil))))))))))
    (let ((regiments (selected-regiments command battle)))
      (when (and regiments (key-pressed-p :key-t))
        (player-order battle (list :halt (mapcar #'regiment-index regiments))))
      ;; G (ou L) : groupe les régiments choisis, ou défait leur groupe s'ils en
      ;; forment un.
      (when (and regiments (or (key-pressed-p :key-g) (key-pressed-p :key-l)))
        (toggle-group battle regiments command))
      (when (key-pressed-p :key-e)
        (dolist (regiment regiments)
          (when (drill-choices regiment)
            (player-order battle (list :drill (regiment-index regiment) (next-drill regiment))))))
      (when (key-pressed-p :key-p)
        (dolist (regiment regiments)
          (player-order battle (list :stance (regiment-index regiment) (next-stance regiment))))))))

;;; Dessin

(defun world->screen (camera x y)
  (let ((zoom (camera-zoom camera)))
    (values (round (+ (screen-center-x) (* zoom (- x (camera-x camera)))))
            (round (+ (screen-center-y) (* zoom (- y (camera-y camera))))))))

(defun draw-regiment-outline (regiment soldiers camera color)
  "Contour de REGIMENT : le rectangle de ses soldats dans le repère de son front."
  (let* ((facing (formation-facing (regiment-formation regiment)))
         (fx (cos facing)) (fy (sin facing)))
    (multiple-value-bind (cx cy) (regiment-centroid regiment soldiers)
      (let ((a0 0f0) (a1 0f0) (b0 0f0) (b1 0f0))
        (loop for i from (regiment-start regiment) below (regiment-end regiment)
              for dx = (- (aref (soldiers-x soldiers) i) cx)
              for dy = (- (aref (soldiers-y soldiers) i) cy)
              for along = (+ (* dx fx) (* dy fy))
              for across = (- (* dy fx) (* dx fy))
              do (setf a0 (min a0 along) a1 (max a1 along) b0 (min b0 across) b1 (max b1 across)))
        (let ((pad 1f0))
          (decf a0 pad) (incf a1 pad) (decf b0 pad) (incf b1 pad))
        (flet ((corner (a b)
                 (world->screen camera (+ cx (* a fx) (- (* b fy))) (+ cy (* a fy) (* b fx)))))
          (multiple-value-bind (x1 y1) (corner a0 b0)
            (multiple-value-bind (x2 y2) (corner a1 b0)
              (multiple-value-bind (x3 y3) (corner a1 b1)
                (multiple-value-bind (x4 y4) (corner a0 b1)
                  (draw-line x1 y1 x2 y2 color)
                  (draw-line x2 y2 x3 y3 color)
                  (draw-line x3 y3 x4 y4 color)
                  (draw-line x4 y4 x1 y1 color))))))))))

(defparameter *group-color* '(255 200 90 200) "Contour d'un groupe de régiments.")

(defun draw-group-outline (group soldiers camera)
  "Contour en tirets d'un groupe : le rectangle de tous les soldats de ses
régiments qui tiennent, dans le repère du groupe."
  (multiple-value-bind (cx cy) (group-center group soldiers)
    (when cx
      (let* ((facing (group-facing group)) (fx (cos facing)) (fy (sin facing))
             (a0 0f0) (a1 0f0) (b0 0f0) (b1 0f0))
        (dolist (regiment (group-members group))
          (when (group-active-p regiment)
            (loop for i from (regiment-start regiment) below (regiment-end regiment)
                  for dx = (- (aref (soldiers-x soldiers) i) cx)
                  for dy = (- (aref (soldiers-y soldiers) i) cy)
                  for along = (+ (* dx fx) (* dy fy))
                  for across = (- (* dy fx) (* dx fy))
                  do (setf a0 (min a0 along) a1 (max a1 along)
                           b0 (min b0 across) b1 (max b1 across)))))
        (let ((pad 2.5f0))
          (decf a0 pad) (incf a1 pad) (decf b0 pad) (incf b1 pad))
        (flet ((corner (a b)
                 (world->screen camera (+ cx (* a fx) (- (* b fy))) (+ cy (* a fy) (* b fx)))))
          (let ((corners (list (multiple-value-list (corner a0 b0))
                               (multiple-value-list (corner a1 b0))
                               (multiple-value-list (corner a1 b1))
                               (multiple-value-list (corner a0 b1)))))
            (loop for (p q) on (append corners (list (first corners)))
                  while q
                  do (draw-dashed-line (first p) (second p) (first q) (second q)
                                       *group-color*))))))))

(defun shown-orders (regiment)
  "Ordre de REGIMENT tel qu'on le montre."
  (regiment-orders regiment))

(defun draw-order-line (regiment battle camera)
  "Trait du régiment vers son ordre : le point de marche, ou le régiment attaqué."
  (let ((soldiers (battle-soldiers battle)) (orders (shown-orders regiment)))
    (multiple-value-bind (sx sy) (multiple-value-call #'world->screen camera
                                   (regiment-centroid regiment soldiers))
      (case (first orders)
        (:move
         (multiple-value-bind (tx ty) (world->screen camera (second orders) (third orders))
           (draw-line sx sy tx ty *move-order-color*)))
        (:attack
         (let ((target (aref (battle-regiments battle) (second orders))))
           (when (plusp (regiment-alive target))
             (multiple-value-bind (tx ty) (multiple-value-call #'world->screen camera
                                            (regiment-centroid target soldiers))
               (draw-line sx sy tx ty *attack-order-color*)))))))))

(defparameter *ghost-color* '(120 230 120 160) "Fantôme d'un régiment à sa destination.")
(defparameter *dash-pixels* 10 "Longueur d'un tiret du trajet, en pixels.")

(defun draw-dashed-line (x0 y0 x1 y1 color)
  "Trait en tirets de *DASH-PIXELS*, à l'écran."
  (let* ((dx (- x1 x0)) (dy (- y1 y0))
         (length (sqrt (+ (* dx dx) (* dy dy))))
         (dashes (max 1 (floor length *dash-pixels*))))
    (loop for k from 0 below dashes by 2
          for a = (/ k dashes) for b = (/ (min dashes (1+ k)) dashes)
          do (draw-line (round (+ x0 (* a dx))) (round (+ y0 (* a dy)))
                        (round (+ x0 (* b dx))) (round (+ y0 (* b dy))) color))))

(defun draw-ghost (regiment camera x y facing)
  "Fantôme de REGIMENT en X, Y, front vers FACING : le contour de sa formation
(files et rangs actuels), le front doublé et une flèche vers l'avant."
  (let* ((formation (regiment-formation regiment))
         (files (formation-files formation (max 1 (regiment-alive regiment))))
         (depth (max 1 (regiment-depth regiment)))
         (half-width (* 0.5f0 (+ 1f0 (formation-width formation files))))
         (half-depth (* 0.5f0 (+ 1f0 (* (formation-spacing formation) (1- depth)))))
         (fx (cos facing)) (fy (sin facing)))
    (flet ((corner (a b)
             ;; A vers l'avant, B vers la droite du front.
             (world->screen camera (+ x (* a fx) (- (* b fy))) (+ y (* a fy) (* b fx)))))
      (multiple-value-bind (x1 y1) (corner half-depth (- half-width))
        (multiple-value-bind (x2 y2) (corner half-depth half-width)
          (multiple-value-bind (x3 y3) (corner (- half-depth) half-width)
            (multiple-value-bind (x4 y4) (corner (- half-depth) (- half-width))
              (draw-line x1 y1 x2 y2 *ghost-color*)
              (draw-line x2 y2 x3 y3 *ghost-color*)
              (draw-line x3 y3 x4 y4 *ghost-color*)
              (draw-line x4 y4 x1 y1 *ghost-color*)
              ;; Front doublé, un peu en retrait.
              (multiple-value-bind (x5 y5) (corner (- half-depth 0.6f0) (- half-width))
                (multiple-value-bind (x6 y6) (corner (- half-depth 0.6f0) half-width)
                  (draw-line x5 y5 x6 y6 *ghost-color*)))
              ;; Flèche vers l'avant, du centre au-delà du front.
              (multiple-value-bind (cx cy) (corner 0f0 0f0)
                (multiple-value-bind (tx ty) (corner (+ half-depth 3f0) 0f0)
                  (draw-line cx cy tx ty *ghost-color*)
                  (multiple-value-bind (lx ly) (corner (+ half-depth 1.8f0) -1f0)
                    (draw-line tx ty lx ly *ghost-color*))
                  (multiple-value-bind (rx ry) (corner (+ half-depth 1.8f0) 1f0)
                    (draw-line tx ty rx ry *ghost-color*)))))))))))

(defun draw-orders-preview (battle camera)
  "Ordres en cours de tous les régiments du joueur : trajet en tirets et fantôme
à la destination pour une marche, trajet rouge vers le régiment attaqué."
  (let ((soldiers (battle-soldiers battle)))
    (loop for regiment across (battle-regiments battle)
          when (commandable-p regiment)
            do (let ((orders (shown-orders regiment)))
                 (multiple-value-bind (sx sy) (multiple-value-call #'world->screen camera
                                                (regiment-centroid regiment soldiers))
                   (case (first orders)
                     (:move
                      (destructuring-bind (x y facing) (rest orders)
                        ;; Déjà arrivé (ou ordre de mise en place) : rien à montrer.
                        (when (multiple-value-bind (cx cy) (regiment-centroid regiment soldiers)
                                (> (+ (expt (- x cx) 2) (expt (- y cy) 2)) 9f0))
                          (multiple-value-bind (tx ty) (world->screen camera x y)
                            (draw-dashed-line sx sy tx ty *move-order-color*))
                          (draw-ghost regiment camera x y facing))))
                     (:attack
                      (let ((target (aref (battle-regiments battle) (second orders))))
                        (when (plusp (regiment-alive target))
                          (multiple-value-bind (tx ty) (multiple-value-call #'world->screen camera
                                                         (regiment-centroid target soldiers))
                            (draw-dashed-line sx sy tx ty *attack-order-color*)))))))))))

(defun order-text (regiment battle)
  (let ((orders (shown-orders regiment)))
    (case (first orders)
      (:move "marche")
      (:attack (format nil "attaque ~a~:[ à distance~; au contact~]"
                       (regiment-name (aref (battle-regiments battle) (second orders)))
                       (or (eq (third orders) :melee) (not (ranged-regiment-p regiment)))))
      (:retreat "repli")
      (t "en place"))))

(defun panel-line (command regiment battle)
  "Ligne d'état de REGIMENT, refaite seulement quand ce qu'elle dit change."
  (let* ((key (list (regiment-alive regiment) (round (regiment-morale regiment))
                    (round (* 10 (regiment-disorder regiment)))
                    (shown-orders regiment) (regiment-drill regiment) (regiment-stance regiment)
                    (and (regiment-group regiment) (group-formation (regiment-group regiment)))
                    (formation-ranks (regiment-formation regiment))
                    (regiment-hotkey command regiment)))
         (cached (gethash (regiment-index regiment) (command-panel command))))
    (if (and cached (equal (car cached) key))
        (cdr cached)
        (let ((text (format nil "~@[[~d] ~]~a : ~d/~d, moral ~d~:[~*~;, désordre ~,1f~] - ~d rang~:p - ~a - ~a - ~a~@[ - ~a~]"
                            (regiment-hotkey command regiment)
                            (regiment-name regiment) (regiment-alive regiment)
                            (regiment-capacity regiment) (round (regiment-morale regiment))
                            (plusp (regiment-disorder regiment)) (regiment-disorder regiment)
                            (formation-ranks (regiment-formation regiment))
                            (order-text regiment battle)
                            (or (cdr (assoc (regiment-drill regiment) *drill-names*)) "")
                            (or (cdr (assoc (regiment-stance regiment) *stance-names*)) "")
                            (let ((group (regiment-group regiment)))
                              (and group (if (eq (group-formation group) :free)
                                             "groupé"
                                             (format nil "groupé, ~a"
                                                     (group-formation-name group))))))))
          (setf (gethash (regiment-index regiment) (command-panel command)) (cons key text))
          text))))

(defun group-formation-name (group)
  (second (assoc (group-formation group) *group-buttons*)))

(defun draw-command (command battle camera &optional preview)
  "Sélection, ordres des régiments choisis, cadre en cours et panneau d'état.
Avec PREVIEW (bataille en pause, ou Espace tenu), les ordres en cours de tous
les régiments du joueur (DRAW-ORDERS-PREVIEW)."
  (let ((regiments (selected-regiments command battle))
        (soldiers (battle-soldiers battle)))
    (when preview (draw-orders-preview battle camera))
    (dolist (regiment regiments)
      (draw-regiment-outline regiment soldiers camera *selection-color*)
      (draw-order-line regiment battle camera))
    (dolist (unit (command-units regiments))
      (when (typep unit 'regiment-group)
        (draw-group-outline unit soldiers camera)))
    ;; Cadre de sélection en cours.
    (let ((press (command-left-press command)))
      (when (mouse-moved-p press)
        (let ((x0 (car press)) (y0 (cdr press))
              (x1 (raylib:get-mouse-x)) (y1 (raylib:get-mouse-y)))
          (draw-line x0 y0 x1 y0 *selection-color*)
          (draw-line x1 y0 x1 y1 *selection-color*)
          (draw-line x1 y1 x0 y1 *selection-color*)
          (draw-line x0 y1 x0 y0 *selection-color*))))
    ;; Ordre de marche en cours (bouton droit tenu) : fantôme de chaque régiment
    ;; à sa place d'arrivée, en ligne avec Ctrl ; rien sur un ennemi (attaque).
    (let ((press (command-right-press command)))
      (when (and regiments press)
        (multiple-value-bind (x y) (screen->world camera (float (car press) 1f0)
                                                  (float (cdr press) 1f0))
          (let ((target (regiment-at battle x y))
                (facing (when (mouse-moved-p press)
                          (multiple-value-bind (mx my) (mouse-world camera)
                            (float (atan (- my y) (- mx x)) 1f0)))))
            (unless (and target (/= (regiment-side target) *player-side*)
                         (not (regiment-routed-p target)))
              (if (ctrl-down-p)
                  (let ((front (line-facing battle regiments x y facing)))
                    (loop for (regiment px py) in (line-places battle regiments x y front)
                          do (draw-ghost regiment camera px py front)))
                  (loop for (regiment px py front) in (move-places battle regiments x y facing)
                        do (draw-ghost regiment camera px py front))))))))
    ;; Orientation en cours de choix : flèche du point d'arrivée vers la souris.
    (let ((press (command-right-press command)))
      (when (and regiments (mouse-moved-p press))
        (let* ((x0 (car press)) (y0 (cdr press))
               (x1 (raylib:get-mouse-x)) (y1 (raylib:get-mouse-y))
               (angle (atan (- y1 y0) (- x1 x0)))
               (head 14))
          (draw-line x0 y0 x1 y1 *move-order-color*)
          (dolist (side '(-1 1))
            (let ((a (+ angle pi (* side 0.5))))
              (draw-line x1 y1 (round (+ x1 (* head (cos a)))) (round (+ y1 (* head (sin a))))
                         *move-order-color*))))))
    ;; Panneau : une ligne par régiment choisi, au-dessus de l'aide.
    (when regiments
      (let* ((size (text-size *command-text-size*))
             (line-height (+ size 4))
             (lines (mapcar (lambda (r) (panel-line command r battle)) regiments))
             (shown (subseq lines 0 (min 8 (length lines))))
             (bottom (- (cards-top) 10))
             (top (- bottom (* line-height (length shown)))))
        (draw-rectangle 4 (- top 6) (+ 12 (loop for line in shown maximize (measure-text line size)))
                        (+ 8 (* line-height (length shown))) '(0 0 0 170))
        (loop for line in shown
              for y from top by line-height
              do (draw-text line 10 y size :white))))
    (draw-group-buttons regiments)))
