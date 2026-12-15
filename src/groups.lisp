(in-package #:rogue-company)

;;; Groupes de régiments. Le joueur groupe des régiments (L) : le groupe a un
;;; centre, une orientation et, pour chaque régiment, une place relative (en
;;; avant, vers la droite du front du groupe), prise là où il est au moment de
;;; grouper. Un ordre de marche ou une halte donné à un régiment du groupe
;;; replace tout le groupe autour de son centre, tourné avec lui, au pas du plus
;;; lent (REGIMENT-PACE, lu par MOVE-REGIMENT) : les positions relatives sont
;;; gardées pendant les mouvements. Pour le reste, chaque régiment reste seul :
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
           :documentation "Orientation du front du groupe, en radians."))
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
  "Envoie GROUP en X, Y, front vers FACING : chaque régiment qui tient à sa place."
  (setf (group-facing group) (float facing 1f0))
  (loop for (regiment px py front) in (group-placements group x y facing)
        do (order-move regiment px py front)))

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

(defun regiment-front-width (regiment)
  "Largeur du front de REGIMENT en formation, en mètres."
  (let ((formation (regiment-formation regiment)))
    (+ 1f0 (formation-width formation (formation-files formation (max 1 (regiment-alive regiment)))))))

(defun group-shooters (group)
  "Régiments de tireurs du groupe qui tiennent."
  (remove-if-not (lambda (r) (and (group-active-p r) (ranged-regiment-p r)))
                 (group-members group)))

;;; Grouper et dégrouper

(defun group-pace (regiments)
  "Pas de marche du plus lent de REGIMENTS, en m/s."
  (reduce #'min regiments :key (lambda (r) (stats-speed (regiment-stats r)))))

(defun refresh-group-pace (group)
  (let ((pace (group-pace (group-members group))))
    (dolist (regiment (group-members group))
      (setf (regiment-pace regiment) pace))))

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
             (group (make-instance
                     'regiment-group
                     :members regiments
                     :places (loop for (rx ry) in centers
                                   for dx = (- rx cx) for dy = (- ry cy)
                                   collect (cons (float (+ (* dx c) (* dy s)) 1f0)
                                                 (float (- (* dy c) (* dx s)) 1f0)))
                     :facing facing)))
        (dolist (regiment regiments)
          (setf (regiment-group regiment) group))
        (refresh-group-pace group)
        (push group (battle-groups battle))
        group))))

;;; Unités de commandement : un groupe, ou un régiment seul. Les marches et la
;;; halte se donnent par unité : un régiment groupé y entraîne tout son groupe.

(defun command-units (regiments)
  "REGIMENTS rassemblés en unités, dans l'ordre : le groupe d'un régiment groupé
(une fois), le régiment lui-même sinon."
  (let ((units '()))
    (dolist (regiment regiments)
      (pushnew (or (regiment-group regiment) regiment) units))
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
