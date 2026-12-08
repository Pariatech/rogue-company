(in-package #:rogue-company)

;;; Commandement du joueur : il choisit des régiments de son camp
;;; (*PLAYER-SIDE*) à la souris et leur donne des ordres.
;;;
;;; Clic gauche : choisit le régiment sous la souris (Maj : l'ajoute ou le
;;; retire) ; dans le vide, vide la sélection. Glisser du clic gauche : cadre de
;;; sélection. Clic droit : sur un ennemi, l'attaque (à distance pour des
;;; tireurs ; Ctrl : au contact) ; ailleurs, marche vers ce
;;; point, les régiments choisis gardant leurs places relatives. Glisser du clic
;;; droit choisit l'orientation d'arrivée (du point enfoncé vers la souris) ;
;;; sans glisser, front dans le sens de la marche. Ctrl + clic droit : en ligne,
;;; les régiments choisis côte à côte centrés sur ce point (COMMAND-LINE), dans
;;; l'ordre où ils sont de gauche à droite ; glisser choisit aussi le front.
;;; L : lie les régiments choisis en un groupe, qui bouge comme un seul corps
;;; (groups.lisp), ou délie leur groupe ; G : disposition suivante du groupe
;;; (Tercio). T : halte sur place. E : exercice suivant (carré pour les piques, exercices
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
                         ;; Choisir un régiment lié choisit tout son groupe.
                         (let ((indices '()))
                           (dolist (k (command-selection command) (nreverse indices))
                             (dolist (j (if (< k (length regiments))
                                            (linked-indices (aref regiments k))
                                            (list k)))
                               (pushnew j indices))))))
    (mapcar (lambda (k) (aref regiments k)) (command-selection command))))

(defun linked-indices (regiment)
  "Indices des régiments du groupe de REGIMENT, ou le sien seul."
  (let ((group (regiment-group regiment)))
    (if group
        (mapcar #'regiment-index (group-members group))
        (list (regiment-index regiment)))))

;;; Ordres

(defun move-places (battle regiments x y &optional facing)
  "Places d'une marche de REGIMENTS vers X, Y : liste de (régiment x y front).
Chaque unité (un groupe de régiments liés, ou un régiment seul, COMMAND-UNITS)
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
l'orientation de chaque groupe touché devient le front de ses régiments."
  (dolist (unit (command-units regiments))
    (when (typep unit 'regiment-group)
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
          (setf (group-facing unit) facing))))))

(defun command-attack (regiments target &optional melee)
  "Lance REGIMENTS sur TARGET : un groupe en un seul corps (GROUP-ATTACK), un
régiment seul comme avant. Des tireurs attaquent à distance, sauf avec MELEE
(Ctrl) : au contact."
  (dolist (unit (command-units regiments))
    (if (typep unit 'regiment-group)
        (group-attack unit target melee)
        (order-attack unit target :melee melee))))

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
  (:link indices)                         LINK-REGIMENTS (L, groups.lisp)
  (:unlink indices)                       UNLINK-REGIMENTS
  (:disposition indices disposition)      SET-GROUP-DISPOSITION (G), groupe du premier"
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
          (:link (link-regiments battle (pick (first args))))
          (:unlink (unlink-regiments battle (pick (first args))))
          (:disposition (destructuring-bind (indices disposition) args
                          (let ((group (regiment-group (aref regiments (first indices)))))
                            (when group
                              (set-group-disposition group disposition
                                                     (battle-soldiers battle)))))))))))

(defun player-order (battle spec)
  "Exécute l'ordre SPEC du joueur et l'inscrit au journal de BATTLE, avec le tick
où il prend effet (avant ce tick)."
  (execute-order battle spec)
  (vector-push-extend (cons (battle-tick-count battle) (copy-tree spec))
                      (battle-order-log battle))
  spec)

;;; Saisie

(defun mouse-world (camera)
  (screen->world camera (float (raylib:get-mouse-x) 1f0) (float (raylib:get-mouse-y) 1f0)))

(defun mouse-moved-p (press)
  (and press
       (> (max (abs (- (raylib:get-mouse-x) (car press)))
               (abs (- (raylib:get-mouse-y) (cdr press))))
          *click-slop*)))

(defun ctrl-down-p ()
  (or (key-down-p :key-left-control) (key-down-p :key-right-control)))

(defun update-command (command battle camera)
  "Lit la souris et les touches de commandement, une fois par image."
  (let ((shift (or (key-down-p :key-left-shift) (key-down-p :key-right-shift)))
        (move (if (ctrl-down-p) :line :move)))
    ;; Bouton gauche : clic (choix) ou glisser (cadre).
    (when (raylib:is-mouse-button-pressed :mouse-button-left)
      (setf (command-left-press command) (cons (raylib:get-mouse-x) (raylib:get-mouse-y))))
    (when (and (command-left-press command) (raylib:is-mouse-button-released :mouse-button-left))
      (let ((press (command-left-press command)))
        (setf (command-left-press command) nil)
        (if (mouse-moved-p press)
            (multiple-value-bind (x0 y0) (screen->world camera (float (car press) 1f0)
                                                        (float (cdr press) 1f0))
              (multiple-value-bind (x1 y1) (mouse-world camera)
                (let ((boxed (regiments-in-box battle x0 y0 x1 y1)))
                  (setf (command-selection command)
                        (if shift
                            (union (command-selection command) boxed)
                            boxed)))))
            (multiple-value-bind (x y) (mouse-world camera)
              (let ((regiment (regiment-at battle x y)))
                (cond ((not (and regiment (commandable-p regiment)))
                       (unless shift (setf (command-selection command) nil)))
                      (shift
                       (let ((k (regiment-index regiment))
                             (linked (linked-indices regiment)))
                         (setf (command-selection command)
                               (if (member k (command-selection command))
                                   (set-difference (command-selection command) linked)
                                   (append linked (command-selection command))))))
                      (t (setf (command-selection command)
                               (list (regiment-index regiment))))))))))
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
      ;; L : lie les régiments choisis, ou délie leur groupe s'ils en forment un.
      (when (and regiments (key-pressed-p :key-l))
        (let ((indices (mapcar #'regiment-index regiments))
              (group (regiment-group (first regiments))))
          (cond ((and group (every (lambda (r) (eq (regiment-group r) group)) regiments))
                 (player-order battle (list :unlink indices)))
                ((rest regiments)
                 (player-order battle (list :link indices))))))
      ;; G : disposition suivante de chaque groupe choisi (groups.lisp).
      (when (key-pressed-p :key-g)
        (dolist (unit (command-units regiments))
          (when (typep unit 'regiment-group)
            (player-order battle (list :disposition (linked-indices (first (group-members unit)))
                                       (next-disposition unit))))))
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

(defparameter *group-color* '(255 200 90 200) "Contour d'un groupe de régiments liés.")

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
  "Ordre de REGIMENT tel qu'on le montre : l'attaque de son groupe s'il en a une."
  (let ((group (regiment-group regiment)))
    (or (and group (group-active-p regiment) (group-orders group))
        (regiment-orders regiment))))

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
                       (or (eq (third orders) :melee) (not (ranged-regiment-p regiment))
                           (and (regiment-group regiment) (group-orders (regiment-group regiment))
                                (null (group-shooters (regiment-group regiment)))))))
      (:retreat "repli")
      (t "en place"))))

(defun panel-line (command regiment battle)
  "Ligne d'état de REGIMENT, refaite seulement quand ce qu'elle dit change."
  (let* ((key (list (regiment-alive regiment) (round (regiment-morale regiment))
                    (round (* 10 (regiment-disorder regiment)))
                    (shown-orders regiment) (regiment-drill regiment) (regiment-stance regiment)
                    (and (regiment-group regiment) (group-disposition (regiment-group regiment)))
                    (round (* 100 (regiment-support regiment)))))
         (cached (gethash (regiment-index regiment) (command-panel command))))
    (if (and cached (equal (car cached) key))
        (cdr cached)
        (let ((text (format nil "~a : ~d/~d, moral ~d~:[~*~;, désordre ~,1f~] - ~a - ~a - ~a~@[ - ~a~]"
                            (regiment-name regiment) (regiment-alive regiment)
                            (regiment-capacity regiment) (round (regiment-morale regiment))
                            (plusp (regiment-disorder regiment)) (regiment-disorder regiment)
                            (order-text regiment battle)
                            (or (cdr (assoc (regiment-drill regiment) *drill-names*)) "")
                            (or (cdr (assoc (regiment-stance regiment) *stance-names*)) "")
                            (let ((group (regiment-group regiment)))
                              (and group (format nil "~a, soutien ~d %"
                                                 (case (group-disposition group)
                                                   (:tercio "Tercio") (:shelter "abri")
                                                   (t "lié"))
                                                 (round (* 100 (regiment-support regiment)))))))))
          (setf (gethash (regiment-index regiment) (command-panel command)) (cons key text))
          text))))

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
             (bottom (- *window-height* (text-size 16) 20))
             (top (- bottom (* line-height (length shown)))))
        (draw-rectangle 4 (- top 6) (+ 12 (loop for line in shown maximize (measure-text line size)))
                        (+ 8 (* line-height (length shown))) '(0 0 0 170))
        (loop for line in shown
              for y from top by line-height
              do (draw-text line 10 y size :white))))))
