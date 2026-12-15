(in-package #:rogue-company)

;;; Groupes de régiments. Le joueur groupe des régiments (L) : le groupe a un
;;; centre, une orientation et, pour chaque régiment, une place relative (en
;;; avant, vers la droite du front du groupe), prise là où il est au moment de
;;; grouper. Un ordre de marche ou une halte donné au groupe entier (choisi par
;;; sa touche, ou tous ses régiments à la souris) le replace autour de son
;;; centre, tourné avec lui, au pas du plus lent (REGIMENT-PACE, lu par
;;; MOVE-REGIMENT) : les positions relatives sont gardées pendant les
;;; mouvements. Un régiment choisi seul marche seul, à son pas, et garde sa place
;;; dans le groupe pour la marche suivante du groupe. Une formation prédéfinie (Ligne, Deux
;;; lignes, Tercio, Colonne, boutons de command.lisp) refait ces places ; Libre
;;; reprend celles du moment où le groupe s'est formé. Pour le reste, chaque régiment reste seul :
;;; ses stats, son moral, son exercice, son ciblage, ses attaques. Un régiment
;;; mort ou débandé reste dans son groupe, sans compter : le centre du groupe se
;;; déduit de ceux qui tiennent.

(defclass regiment-group ()
  ((members :initarg :members :accessor group-members
            :documentation "Régiments du groupe.")
   (places :initarg :places :accessor group-places
           :documentation "Place de chaque régiment, dans l'ordre de MEMBERS : (en-avant
. vers-la-droite), en mètres, dans le repère du groupe.")
   (facing :initarg :facing :accessor group-facing :type single-float
           :documentation "Orientation du front du groupe, en radians.")
   (free-places :initarg :free-places :accessor group-free-places
                :documentation "PLACES prises quand le groupe s'est formé (formation :FREE).")
   (formation :initform :free :accessor group-formation
              :documentation "Formation du groupe, une de *GROUP-FORMATIONS*."))
  (:documentation "Régiments qui marchent ensemble en gardant leurs places relatives."))

(defun group-active-p (regiment)
  "REGIMENT compte dans son groupe : vivant et pas débandé."
  (and (plusp (regiment-alive regiment)) (not (regiment-routed-p regiment))))

(defun group-point (x y facing place)
  "Point du monde de PLACE (en-avant . vers-la-droite) dans le repère d'origine
X, Y tourné vers FACING."
  (let ((c (cos facing)) (s (sin facing))
        (along (car place)) (across (cdr place)))
    (values (+ x (* along c) (- (* across s)))
            (+ y (* along s) (* across c)))))

(defun group-center (group soldiers)
  "Centre du groupe, déduit de chaque régiment qui tient : son centre, moins sa
place tournée avec le groupe ; leur moyenne. Les régiments à leur place donnent
le centre exact ; NIL si aucun ne tient."
  (let ((facing (group-facing group)) (sx 0f0) (sy 0f0) (n 0))
    (loop for regiment in (group-members group)
          for place in (group-places group)
          when (group-active-p regiment)
            do (multiple-value-bind (rx ry) (regiment-centroid regiment soldiers)
                 (multiple-value-bind (ox oy) (group-point 0f0 0f0 facing place)
                   (incf sx (- rx ox))
                   (incf sy (- ry oy))
                   (incf n))))
    (when (plusp n)
      (values (/ sx n) (/ sy n)))))

(defun group-placements (group x y facing)
  "Places des régiments qui tiennent quand le centre du groupe est en X, Y,
front vers FACING : liste de (régiment x y front)."
  (loop for regiment in (group-members group)
        for place in (group-places group)
        when (group-active-p regiment)
          collect (multiple-value-bind (px py) (group-point x y facing place)
                    (list regiment px py (float facing 1f0)))))

(defun order-group-move (group x y facing)
  "Envoie GROUP en X, Y, front vers FACING : chaque régiment qui tient à sa place,
au pas du plus lent."
  (setf (group-facing group) (float facing 1f0))
  (let ((pace (group-pace (group-members group))))
    (loop for (regiment px py front) in (group-placements group x y facing)
          do (order-move regiment px py front)
             (setf (regiment-pace regiment) pace))))

(defun group-lateral-extent (group)
  "Étendue latérale du groupe, de son centre, en mètres : (values gauche droite),
fronts compris (REGIMENT-FRONT-WIDTH)."
  (let ((left 0f0) (right 0f0))
    (loop for regiment in (group-members group)
          for place in (group-places group)
          when (group-active-p regiment)
            do (let ((half (* 0.5f0 (regiment-front-width regiment))))
                 (setf left (min left (- (cdr place) half))
                       right (max right (+ (cdr place) half)))))
    (values left right)))

(defun regiment-half-depth (regiment)
  "Demi-profondeur de REGIMENT en formation, en mètres : celle de ses rangs voulus
(FORMATION-DENSE-FILES), même avant qu'il se soit reformé."
  (let* ((formation (regiment-formation regiment))
         (alive (max 1 (regiment-alive regiment)))
         (depth (ceiling alive (formation-dense-files formation alive))))
    (* 0.5f0 (max 0 (1- depth)) (formation-spacing formation))))

(defun regiment-front-width (regiment)
  "Largeur du front de REGIMENT en formation, en mètres : celle de ses rangs
voulus, même avant qu'il se soit reformé."
  (let ((formation (regiment-formation regiment)))
    (+ 1f0 (formation-width formation
                            (formation-dense-files formation (max 1 (regiment-alive regiment)))))))

(defun group-shooters (group)
  "Régiments de tireurs du groupe qui tiennent."
  (remove-if-not (lambda (r) (and (group-active-p r) (ranged-regiment-p r)))
                 (group-members group)))

;;; Grouper et dégrouper

(defun group-pace (regiments)
  "Pas de marche du plus lent de REGIMENTS, en m/s."
  (reduce #'min regiments :key (lambda (r) (stats-speed (regiment-stats r)))))

(defun refresh-group-pace (group)
  "Ses régiments qui marchent ensemble (au pas imposé) prennent le pas du plus
lent, après un changement de membres."
  (let ((pace (group-pace (group-members group))))
    (dolist (regiment (group-members group))
      (when (plusp (regiment-pace regiment))
        (setf (regiment-pace regiment) pace)))))

(defun ungroup-regiments (battle regiments)
  "Sort REGIMENTS de leurs groupes ; un groupe qui n'a plus qu'un régiment se
défait."
  (dolist (regiment regiments)
    (let ((group (regiment-group regiment)))
      (when group
        (let ((k (position regiment (group-members group))))
          (setf (group-members group) (remove regiment (group-members group))
                (group-places group) (append (subseq (group-places group) 0 k)
                                             (nthcdr (1+ k) (group-places group)))
                (regiment-group regiment) nil
                (regiment-pace regiment) 0f0))
        (if (rest (group-members group))
            (refresh-group-pace group)
            (progn
              (dolist (rest (group-members group))
                (setf (regiment-group rest) nil (regiment-pace rest) 0f0))
              (setf (battle-groups battle) (remove group (battle-groups battle)))))))))

(defun group-regiments (battle regiments)
  "Groupe REGIMENTS (au moins deux), après les avoir sortis de leurs groupes :
places prises où ils sont, autour de leur centre commun, front du groupe dans
la direction moyenne de leurs fronts. Renvoie le groupe, ou NIL."
  (let ((regiments (remove-duplicates regiments)))
    (ungroup-regiments battle regiments)
    (when (rest regiments)
      (let* ((soldiers (battle-soldiers battle))
             (centers (mapcar (lambda (r) (multiple-value-list (regiment-centroid r soldiers)))
                              regiments))
             (cx (/ (reduce #'+ centers :key #'first) (length centers)))
             (cy (/ (reduce #'+ centers :key #'second) (length centers)))
             (fx (reduce #'+ regiments :key (lambda (r) (cos (formation-facing (regiment-formation r))))))
             (fy (reduce #'+ regiments :key (lambda (r) (sin (formation-facing (regiment-formation r))))))
             (facing (if (> (+ (* fx fx) (* fy fy)) 1f-6)
                         (float (atan fy fx) 1f0)
                         (formation-facing (regiment-formation (first regiments)))))
             (c (cos facing)) (s (sin facing))
             (places (loop for (rx ry) in centers
                           for dx = (- rx cx) for dy = (- ry cy)
                           collect (cons (float (+ (* dx c) (* dy s)) 1f0)
                                         (float (- (* dy c) (* dx s)) 1f0))))
             (group (make-instance 'regiment-group :members regiments :places places
                                                   :free-places (copy-tree places)
                                                   :facing facing)))
        (dolist (regiment regiments)
          (setf (regiment-group regiment) group))
        (refresh-group-pace group)
        (push group (battle-groups battle))
        group))))

;;; Formations prédéfinies. Chacune range les régiments qui tiennent dans le
;;; repère du groupe, premiers rangs alignés par rangée, en gardant l'ordre où
;;; ils sont : de gauche à droite dans une rangée, de l'avant à l'arrière d'une
;;; rangée à l'autre.

(defparameter *group-formations* '(:free :line :two-lines :tercio :column)
  "Formations d'un groupe : Libre (les places du moment où il s'est formé),
Ligne, Deux lignes, Tercio (piques et tireurs en alternance au front,
cavalerie sur les flancs, les autres en réserve derrière), Colonne.")

(defparameter *group-formation-gap* 3f0
  "Intervalle, en mètres, entre deux régiments voisins d'une rangée.")

(defparameter *group-row-gap* 8f0
  "Distance, en mètres, des derniers rangs d'une rangée aux premiers de la suivante.")

(defun group-frame-positions (group soldiers)
  "Régiments du groupe qui tiennent, avec la place où ils sont dans son repère,
autour de leur centre moyen : liste de (régiment en-avant vers-la-droite)."
  (let* ((active (remove-if-not #'group-active-p (group-members group)))
         (centers (mapcar (lambda (r) (multiple-value-list (regiment-centroid r soldiers))) active))
         (n (max 1 (length active)))
         (cx (/ (reduce #'+ centers :key #'first) n))
         (cy (/ (reduce #'+ centers :key #'second) n))
         (c (cos (group-facing group))) (s (sin (group-facing group))))
    (loop for r in active
          for (x y) in centers
          for dx = (- x cx) for dy = (- y cy)
          collect (list r (+ (* dx c) (* dy s)) (- (* dy c) (* dx s))))))

(defun row-places (regiments front)
  "Places de REGIMENTS (de gauche à droite) côte à côte, centrés, premiers rangs
sur la ligne FRONT : (values alist régiment -> place, profondeur de la rangée)."
  (let* ((widths (mapcar #'regiment-front-width regiments))
         (edge (* -0.5f0 (+ (reduce #'+ widths)
                            (* *group-formation-gap* (max 0 (1- (length regiments)))))))
         (depth 0f0))
    (values (loop for r in regiments
                  for w in widths
                  collect (cons r (cons (- front (regiment-half-depth r)) (+ edge (* 0.5f0 w))))
                  do (incf edge (+ w *group-formation-gap*))
                     (setf depth (max depth (+ 1f0 (* 2f0 (regiment-half-depth r))))))
            depth)))

(defun formation-layout (kind positions)
  "Places de la formation KIND (pas :FREE) pour POSITIONS, liste de (régiment
en-avant vers-la-droite) : alist régiment -> (en-avant . vers-la-droite)."
  (flet ((lateral (list) (mapcar #'first (sort (copy-list list) #'< :key #'third)))
         (by-front (list) (sort (copy-list list) #'> :key #'second))
         (rows (rows)
           ;; Rangées l'une derrière l'autre.
           (let ((front 0f0))
             (loop for row in rows
                   when row
                     append (multiple-value-bind (places depth) (row-places row front)
                              (decf front (+ depth *group-row-gap*))
                              places)))))
    (ecase kind
      (:line (rows (list (lateral positions))))
      (:column (rows (mapcar (lambda (p) (list (first p))) (by-front positions))))
      (:two-lines
       (let* ((sorted (by-front positions))
              (half (ceiling (length sorted) 2)))
         (rows (list (lateral (subseq sorted 0 half)) (lateral (subseq sorted half))))))
      (:tercio (tercio-layout positions)))))

(defparameter *tercio-cavalry-gap* 20f0
  "Tercio : intervalle, en mètres, entre la rangée de front et la cavalerie sur
ses flancs.")

(defparameter *tercio-reserve-gap* 20f0
  "Tercio : distance, en mètres, des derniers rangs du front aux premiers de la
réserve.")

(defun split-sides (positions)
  "POSITIONS (régiment en-avant vers-la-droite) partagés en deux moitiés, de
gauche à droite : (values gauche droite), régiments seuls. Le régiment du
milieu d'un nombre impair va du côté où il est."
  (let* ((sorted (sort (copy-list positions) #'< :key #'third))
         (n (length sorted))
         (left (if (and (oddp n) (minusp (third (nth (floor n 2) sorted))))
                   (ceiling n 2)
                   (floor n 2))))
    (values (mapcar #'first (subseq sorted 0 left))
            (mapcar #'first (subseq sorted left)))))

(defun interleave (a b)
  "Éléments de A et B en alternance, en commençant par A ; le reste du plus long à la fin."
  (loop while (or a b)
        when a collect (pop a)
        when b collect (pop b)))

(defun tercio-layout (positions)
  "Tercio : une rangée de front où piques et tireurs alternent (le plus nombreux
aux deux bouts, les tireurs à égalité), dans l'ordre où ils sont de gauche à
droite ; la cavalerie sur ses flancs, à *TERCIO-CAVALRY-GAP* ; les autres en
réserve, à *TERCIO-RESERVE-GAP* derrière, chacun derrière des piques s'il y en
a assez (répartis de gauche à droite), sinon en rangée. Premiers rangs alignés
dans chaque rangée. Sans piques ni tireurs : une ligne."
  (flet ((of-kind (test) (remove-if-not (lambda (p) (funcall test (first p))) positions))
         (lateral (list) (mapcar #'first (sort (copy-list list) #'< :key #'third))))
    (let* ((pikes (of-kind (lambda (r) (eq (regiment-role r) :pikes))))
           (shooters (of-kind #'ranged-regiment-p))
           (cavalry (of-kind (lambda (r) (and (eq (regiment-role r) :cavalry)
                                              (not (ranged-regiment-p r))))))
           (reserve (set-difference positions (append pikes shooters cavalry)))
           (pike-order (lateral pikes))
           (shot-order (lateral shooters))
           (front (if (> (length pike-order) (length shot-order))
                      (interleave pike-order shot-order)
                      (interleave shot-order pike-order))))
      (if (null front)
          (formation-layout :line positions)
          (multiple-value-bind (places depth) (row-places front 0f0)
            (let* ((half (* 0.5f0 (+ (reduce #'+ front :key #'regiment-front-width)
                                     (* *group-formation-gap* (1- (length front))))))
                   (reserve-front (- (+ depth *tercio-reserve-gap*))))
              (flet ((wing (list sign)
                       (let ((edge (+ half *tercio-cavalry-gap*)))
                         (loop for r in list
                               for w = (regiment-front-width r)
                               collect (cons r (cons (- (regiment-half-depth r))
                                                     (* sign (+ edge (* 0.5f0 w)))))
                               do (incf edge (+ w *group-formation-gap*))))))
                (multiple-value-bind (left right) (split-sides cavalry)
                  (append places
                          (wing (reverse left) -1f0)
                          (wing right 1f0)
                          (let ((behind (lateral reserve))
                                (p (length pike-order)))
                            (cond ((null behind) nil)
                                  ((<= (length behind) p)
                                   ;; Chacun derrière des piques, répartis de
                                   ;; gauche à droite.
                                   (loop with r = (length behind)
                                         for regiment in behind
                                         for k from 0
                                         for pike = (nth (if (= r 1)
                                                             (floor p 2)
                                                             (round (* k (1- p)) (1- r)))
                                                         pike-order)
                                         collect (cons regiment
                                                       (cons (- reserve-front
                                                                (regiment-half-depth regiment))
                                                             (cddr (assoc pike places))))))
                                  (t (row-places behind reserve-front)))))))))))))

(defun relayout-group (group)
  "Refait les places de GROUP dans sa formation (pas :FREE) après un changement
de largeur ou de profondeur d'un régiment (ses rangs), dans l'ordre de leurs
places actuelles, sans faire bouger personne : chacun les rejoindra à la
prochaine marche du groupe."
  (let ((kind (group-formation group)))
    (unless (eq kind :free)
      (let* ((positions (loop for r in (group-members group)
                              for place in (group-places group)
                              when (group-active-p r)
                                collect (list r (car place) (cdr place))))
             (layout (and positions (formation-layout kind positions))))
        (when layout
          (setf (group-places group)
                (loop for r in (group-members group)
                      for place in (group-places group)
                      collect (or (cdr (assoc r layout)) place))))))))

(defun set-group-formation (group kind soldiers)
  "Met GROUP dans la formation KIND : nouvelles places, et chaque régiment qui
tient y va, le groupe gardant son centre et son front."
  (let ((positions (group-frame-positions group soldiers)))
    (when positions
      (let* ((layout (unless (eq kind :free) (formation-layout kind positions)))
             (old (group-places group)))
        (setf (group-places group)
              (if (eq kind :free)
                  (copy-tree (group-free-places group))
                  (loop for r in (group-members group)
                        for place in old
                        collect (or (cdr (assoc r layout)) place)))
              (group-formation group) kind)
        ;; Le centre moyen des régiments reste où il est.
        (let* ((active (mapcar #'first positions))
               (n (length active))
               (soldier-centers (mapcar (lambda (r) (multiple-value-list (regiment-centroid r soldiers)))
                                        active))
               (cx (/ (reduce #'+ soldier-centers :key #'first) n))
               (cy (/ (reduce #'+ soldier-centers :key #'second) n))
               (places (mapcar (lambda (r) (nth (position r (group-members group)) (group-places group)))
                               active))
               (pa (/ (reduce #'+ places :key #'car) n))
               (pr (/ (reduce #'+ places :key #'cdr) n)))
          (multiple-value-bind (ox oy) (group-point 0f0 0f0 (group-facing group) (cons pa pr))
            (order-group-move group (- cx ox) (- cy oy) (group-facing group))))))))

;;; Unités de commandement : un groupe, ou un régiment seul. Les marches et la
;;; halte se donnent par unité : un groupe choisi en entier (tous ses régiments
;;; qui tiennent, par sa touche ou à la souris) marche en un bloc ; un régiment
;;; choisi sans tout son groupe marche seul, sa place dans le groupe gardée.

(defun whole-group-p (group regiments)
  "Vrai si REGIMENTS contient tous les régiments de GROUP qui tiennent."
  (every (lambda (r) (or (not (group-active-p r)) (member r regiments)))
         (group-members group)))

(defun command-units (regiments)
  "REGIMENTS rassemblés en unités, dans l'ordre : le groupe d'un régiment dont
tout le groupe est choisi (une fois), le régiment lui-même sinon."
  (let ((units '()))
    (dolist (regiment regiments)
      (let ((group (regiment-group regiment)))
        (pushnew (if (and group (whole-group-p group regiments)) group regiment) units)))
    (nreverse units)))

(defun unit-center (unit soldiers)
  (if (typep unit 'regiment-group)
      (multiple-value-bind (x y) (group-center unit soldiers)
        (if x (values x y) (values 0f0 0f0)))
      (regiment-centroid unit soldiers)))

(defun unit-facing (unit)
  (if (typep unit 'regiment-group)
      (group-facing unit)
      (formation-facing (regiment-formation unit))))

(defun unit-placements (unit x y facing)
  "Liste de (régiment x y front) quand UNIT va en X, Y, front vers FACING."
  (if (typep unit 'regiment-group)
      (group-placements unit x y facing)
      (list (list unit (float x 1f0) (float y 1f0) (float facing 1f0)))))

(defun unit-lateral-extent (unit)
  "(values gauche droite) de UNIT autour de son centre, le long de son front."
  (if (typep unit 'regiment-group)
      (group-lateral-extent unit)
      (let ((half (* 0.5f0 (regiment-front-width unit))))
        (values (- half) half))))

(defun order-unit-move (unit x y facing)
  (if (typep unit 'regiment-group)
      (order-group-move unit x y facing)
      (order-move unit x y facing)))
