(in-package #:rogue-company)

;;; Régiments liés (plan : section « Régiments liés » du Claude Doc de la
;;; refonte). Le joueur lie des régiments (L) : ils forment un groupe, qui a un
;;; centre, une orientation et, pour chaque régiment, une place relative (en
;;; avant, vers la droite du front du groupe). Chaque régiment garde ses stats,
;;; son moral, son exercice et son ciblage ; le groupe les fait marcher comme
;;; un seul corps : un ordre de marche ou une halte le replace autour du centre
;;; du groupe, tourné avec lui, au pas du plus lent (REGIMENT-PACE, lu par
;;; MOVE-REGIMENT).
;;;
;;; Les places sont prises là où sont les régiments au moment du lien, et
;;; relatives à leur centre commun (disposition :FREE) ; la disposition :TERCIO
;;; (G) les pose : les piques au centre, les tireurs sur les ailes, alignés sur
;;; leur front, le reste derrière (TERCIO-PLACES) ; la disposition :SHELTER
;;; (Abri, G encore) met les tireurs derrière les piques (SHELTER-PLACES). Un seul régiment de tireurs se
;;; divise en deux manches par un écart au milieu de son front (FORMATION-GAP),
;;; où se tiennent les piques. Un régiment mort ou débandé reste dans son groupe, sans
;;; compter : le centre du groupe se déduit de ceux qui tiennent.

(defclass regiment-group ()
  ((members :initarg :members :accessor group-members
            :documentation "Régiments du groupe.")
   (places :initarg :places :accessor group-places
           :documentation "Place de chaque régiment, dans l'ordre de MEMBERS : (en-avant
. vers-la-droite), en mètres, dans le repère du groupe.")
   (facing :initarg :facing :accessor group-facing :type single-float
           :documentation "Orientation du front du groupe, en radians.")
   (disposition :initform :free :accessor group-disposition
                :documentation "Disposition du groupe : :FREE (les places du lien) ou :TERCIO
(TERCIO-PLACES), qu'un ordre de marche ou une halte refait.")
   (orders :initform nil :accessor group-orders
           :documentation "Attaque du groupe : (:attack cible) à distance, (:attack cible
:melee) au contact (UPDATE-GROUPS), ou NIL.")
   (fresh :initform nil :accessor group-fresh-p
          :documentation "Ordre d'attaque tout juste donné : le groupe se reforme et
s'engage au prochain tick.")
   (shelter :initform nil :accessor group-shelter-p
            :documentation "Vrai : à l'attaque au contact, ses tireurs se rangent derrière
le régiment de tête au lieu de garder leur place (SHELTER-PLACE). L'IA le
règle (*AI-TERCIO-SHELTER*).")
   (holding :initform nil :accessor group-holding-p
            :documentation "Attaque à distance : arrêté, ses tireurs à portée.")
   (link-places :initarg :places :accessor group-link-places
                :documentation "Places prises au lien, que la disposition :FREE reprend."))
  (:documentation "Régiments liés qui bougent comme un seul corps."))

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
la disposition refaite d'après ce qu'il reste de chacun (LAYOUT-GROUP)."
  (setf (group-facing group) (float facing 1f0))
  (layout-group group)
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

;;; Dispositions

(defparameter *tercio-gap* 2f0
  "Intervalle, en mètres, entre deux régiments d'un Tercio.")

(defun dense-half-depth (regiment)
  "Demi-profondeur de REGIMENT reformé en rangs pleins, de centre à centre des
rangs extrêmes, en mètres."
  (let* ((formation (regiment-formation regiment))
         (alive (max 1 (regiment-alive regiment)))
         (ranks (ceiling alive (formation-dense-files formation alive))))
    (* 0.5f0 (formation-spacing formation) (float (1- ranks) 1f0))))

(defun tercio-possible-p (group)
  "Le groupe a des piques et des tireurs qui tiennent."
  (let ((roles (mapcar #'regiment-role (remove-if-not #'group-active-p (group-members group)))))
    (and (member :pikes roles) (member :shooters roles) t)))

(defun row-places (regiments front)
  "Places de REGIMENTS côte à côte, centrés sur le côté, *TERCIO-GAP* entre deux,
leurs premiers rangs alignés à FRONT (en avant) : alist régiment -> place."
  (let* ((widths (mapcar #'regiment-front-width regiments))
         (total (+ (reduce #'+ widths) (* *tercio-gap* (max 0 (1- (length regiments))))))
         (offset (* -0.5f0 total)))
    (loop for regiment in regiments
          for width in widths
          collect (cons regiment (cons (- front (dense-half-depth regiment))
                                       (+ offset (* 0.5f0 width))))
          do (incf offset (+ width *tercio-gap*)))))

(defun tercio-places (group)
  "Disposition Tercio des régiments qui tiennent : alist régiment -> place, et
l'écart à ouvrir dans le front de chacun (alist régiment -> mètres). Les piques
au centre, côte à côte, premiers rangs à la ligne 0 ; les tireurs sur les ailes,
le premier à gauche puis en alternant, premiers rangs sur la même ligne ; un
seul régiment de tireurs se divise en deux manches autour des piques. Les
autres derrière les piques."
  (let* ((active (remove-if-not #'group-active-p (group-members group)))
         (pikes (remove :pikes active :key #'regiment-role :test-not #'eq))
         (shooters (remove :shooters active :key #'regiment-role :test-not #'eq))
         (others (set-difference active (append pikes shooters)))
         (places (row-places pikes 0f0))
         (half-line (* 0.5f0 (+ (reduce #'+ (mapcar #'regiment-front-width pikes))
                                (* *tercio-gap* (max 0 (1- (length pikes)))))))
         (gaps '()))
    (if (rest shooters)
        (let ((left half-line) (right half-line))
          (loop for regiment in shooters
                for k from 0
                for width = (regiment-front-width regiment)
                for forward = (- (dense-half-depth regiment))
                do (if (evenp k)
                       (progn (push (cons regiment (cons forward (- (+ left *tercio-gap* (* 0.5f0 width)))))
                                    places)
                              (incf left (+ *tercio-gap* width)))
                       (progn (push (cons regiment (cons forward (+ right *tercio-gap* (* 0.5f0 width))))
                                    places)
                              (incf right (+ *tercio-gap* width))))))
        (let* ((regiment (first shooters))
               (formation (regiment-formation regiment))
               (alive (max 1 (regiment-alive regiment)))
               (files (formation-dense-files formation alive))
               (spacing (formation-lateral-spacing formation))
               ;; La file la plus au centre de chaque manche à *TERCIO-GAP* des
               ;; piques ; le milieu de l'écart sur l'axe du groupe, même avec
               ;; un nombre impair de files.
               (gap (max 0f0 (- (+ (* 2f0 half-line) (* 2f0 *tercio-gap*)) spacing)))
               (shift (* spacing (- (* 0.5f0 files) (floor files 2)))))
          (push (cons regiment gap) gaps)
          (push (cons regiment (cons (- (dense-half-depth regiment)) shift)) places)))
    (when others
      (let ((rear (- (* 2f0 (reduce #'max pikes :key #'dense-half-depth)))))
        (setf places (append places (row-places others (- rear *tercio-gap* 0.5f0))))))
    (values places gaps)))

(defparameter *shelter-gap* 12f0
  "Intervalle, en mètres, entre le dernier rang des piques et les tireurs à
l'abri (SHELTER-PLACES) : assez pour que l'ennemi au contact des piques ne les
atteigne pas. Mesuré (Tercios de l'IA à l'abri à l'assaut contre l'IA sans,
8 graines) : 4 victoires sur 16 à 2 m, 6 à 8 m, 10 à 12 m, 7 à 16 m, 10 à 20 m ;
à 12 m, 7 sur 16 sur 8 autres graines.")

(defun shelter-places (places)
  "PLACES (alist régiment -> place, disposition Tercio) avec les tireurs à l'abri
: derrière tout le reste, du côté de leur aile (un seul régiment de tireurs,
manches refermées, au milieu), à un quart du front des piques de l'axe ; deux
du même côté l'un derrière l'autre."
  (let* ((shooters (remove-if-not (lambda (e) (ranged-regiment-p (car e))) places))
         (rest (set-difference places shooters))
         (pikes (remove-if-not (lambda (e) (eq (regiment-role (car e)) :pikes)) rest))
         (quarter (* 0.25f0 (- (reduce #'max pikes :key (lambda (e) (+ (cddr e) (* 0.5f0 (regiment-front-width (car e))))))
                               (reduce #'min pikes :key (lambda (e) (- (cddr e) (* 0.5f0 (regiment-front-width (car e)))))))))
         (rear (- (reduce #'min rest :key (lambda (e) (- (cadr e) (dense-half-depth (car e)))))
                  *shelter-gap*))
         (backs (list (cons -1 rear) (cons 0 rear) (cons 1 rear))))
    (append rest
            (loop for (regiment . place) in shooters
                  for side = (if (rest shooters) (if (minusp (cdr place)) -1 1) 0)
                  for back = (cdr (assoc side backs))
                  for half = (dense-half-depth regiment)
                  collect (cons regiment (cons (- back half 0.5f0) (* side quarter)))
                  do (setf (cdr (assoc side backs)) (- back (* 2f0 half) 1f0 *tercio-gap*))))))

(defun set-regiment-gap (regiment gap)
  (let ((formation (regiment-formation regiment)))
    (unless (= gap (formation-gap formation))
      (setf (formation-gap formation) (float gap 1f0)
            (regiment-reform-pending-p regiment) t
            (regiment-slots-dirty-p regiment) t))))

(defun layout-group (group)
  "Refait les places du groupe selon sa disposition, et l'écart du front de
chacun de ses régiments."
  (if (and (member (group-disposition group) '(:tercio :shelter)) (tercio-possible-p group))
      (multiple-value-bind (places gaps) (tercio-places group)
        ;; Abri : les tireurs derrière les piques, manches refermées.
        (when (eq (group-disposition group) :shelter)
          (setf places (shelter-places places) gaps '()))
        (setf (group-places group)
              (loop for regiment in (group-members group)
                    for old in (group-places group)
                    collect (or (cdr (assoc regiment places)) old)))
        (dolist (regiment (group-members group))
          (set-regiment-gap regiment (or (cdr (assoc regiment gaps)) 0f0))))
      (progn
        (setf (group-places group) (copy-list (group-link-places group)))
        (dolist (regiment (group-members group))
          (set-regiment-gap regiment 0f0)))))

(defun disposition-choices (group)
  "Dispositions de GROUP, dans l'ordre de G : lié, Tercio, Abri (les tireurs
derrière les piques)."
  (if (tercio-possible-p group) '(:free :tercio :shelter) '(:free)))

(defun next-disposition (group)
  (let ((choices (disposition-choices group)))
    (or (second (member (group-disposition group) choices)) (first choices))))

(defun set-group-disposition (group disposition soldiers)
  "Passe GROUP à DISPOSITION et le reforme sur place : les piques (à défaut le
premier régiment qui tient) restent où elles sont, les autres prennent leurs
places autour d'elles."
  (setf (group-disposition group) disposition)
  (layout-group group)
  (let ((anchor (or (find :pikes (remove-if-not #'group-active-p (group-members group))
                          :key #'regiment-role)
                    (find-if #'group-active-p (group-members group)))))
    (when anchor
      (multiple-value-bind (ax ay) (regiment-centroid anchor soldiers)
        (multiple-value-bind (ox oy)
            (group-point 0f0 0f0 (group-facing group)
                         (nth (position anchor (group-members group)) (group-places group)))
          (order-group-move group (- ax ox) (- ay oy) (group-facing group)))))))

;;; Soutien mutuel
;;;
;;; Un régiment dont les compagnons de groupe tiennent en bon ordre près de lui
;;; perd moins de moral (LOSE-MORALE, morale.lisp) : jusqu'à *GROUP-SUPPORT* de
;;; moins, selon la part de ses compagnons proches et en bon ordre. Un compagnon
;;; qui se débande ébranle les autres (*GROUP-ROUT-SHOCK*).

(defparameter *group-support* 0.25f0
  "Part du moral perdu épargnée à un régiment dont tous les compagnons de groupe
sont proches et en bon ordre.")

(defparameter *support-distance* 50f0
  "Distance maximale, de centre à centre, en mètres, d'un compagnon qui soutient.")

(defparameter *support-morale* 0.5f0
  "Un compagnon soutient tant que son moral dépasse cette part de son moral de départ.")

(defparameter *group-rout-shock* 5f0
  "Moral perdu par chaque régiment d'un groupe quand un compagnon se débande.
Mesuré (piques et arquebusiers en Tercio, chacun chargé par des rodeleros, 12
graines) : 10 victoires du Tercio lié sur 12 à 5 (et à 0), 3 à 10, contre 7
non lié.")

(defun good-order-p (regiment)
  (and (group-active-p regiment)
       (> (regiment-morale regiment)
          (* *support-morale* (stats-morale (regiment-stats regiment))))))

(defun update-support (group soldiers)
  "Soutien de chaque régiment du groupe (REGIMENT-SUPPORT) : *GROUP-SUPPORT* ×
la part de ses compagnons vivants qui sont en bon ordre et à moins de
*SUPPORT-DISTANCE*."
  (let* ((members (group-members group))
         (centers (mapcar (lambda (r) (multiple-value-list (regiment-centroid r soldiers)))
                          members))
         (limit (* *support-distance* *support-distance*)))
    (loop for regiment in members
          for (x y) in centers
          do (let ((companions 0) (supporting 0))
               (loop for other in members
                     for (ox oy) in centers
                     unless (or (eq other regiment) (zerop (regiment-alive other)))
                       do (incf companions)
                          (when (and (good-order-p other)
                                     (<= (+ (expt (- ox x) 2) (expt (- oy y) 2)) limit))
                            (incf supporting)))
               (setf (regiment-support regiment)
                     (if (plusp companions)
                         (* *group-support* (/ (float supporting 1f0) companions))
                         0f0))))))

(defun group-rout-shock (regiment)
  "REGIMENT vient de se débander : ses compagnons de groupe perdent
*GROUP-ROUT-SHOCK* de moral (moins leur soutien)."
  (let ((group (regiment-group regiment)))
    (when group
      (dolist (other (group-members group))
        (when (and (not (eq other regiment)) (group-active-p other))
          (lose-morale other *group-rout-shock*))))))

;;; Lier et délier

(defun group-pace (regiments)
  "Pas de marche du plus lent de REGIMENTS, en m/s."
  (reduce #'min regiments :key (lambda (r) (stats-speed (regiment-stats r)))))

(defun refresh-group-pace (group)
  (let ((pace (group-pace (group-members group))))
    (dolist (regiment (group-members group))
      (setf (regiment-pace regiment) pace))))

(defun unlink-regiments (battle regiments)
  "Sort REGIMENTS de leurs groupes ; un groupe qui n'a plus qu'un régiment se
défait."
  (dolist (regiment regiments)
    (let ((group (regiment-group regiment)))
      (when group
        (let ((k (position regiment (group-members group))))
          (setf (group-members group) (remove regiment (group-members group))
                (group-places group) (append (subseq (group-places group) 0 k)
                                             (nthcdr (1+ k) (group-places group)))
                (group-link-places group) (append (subseq (group-link-places group) 0 k)
                                                  (nthcdr (1+ k) (group-link-places group)))
                (regiment-group regiment) nil
                (regiment-pace regiment) 0f0
                (regiment-support regiment) 0f0)
          (set-regiment-gap regiment 0f0))
        (if (rest (group-members group))
            (refresh-group-pace group)
            (progn
              (dolist (rest (group-members group))
                (setf (regiment-group rest) nil (regiment-pace rest) 0f0
                      (regiment-support rest) 0f0)
                (set-regiment-gap rest 0f0))
              (setf (battle-groups battle) (remove group (battle-groups battle)))))))))

(defun link-regiments (battle regiments)
  "Lie REGIMENTS en un groupe (au moins deux), après les avoir sortis de leurs
groupes : places prises où ils sont, autour de leur centre commun, front du
groupe dans la direction moyenne de leurs fronts. Renvoie le groupe, ou NIL."
  (let ((regiments (remove-duplicates regiments)))
    (unlink-regiments battle regiments)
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

;;; Unités de commandement : un groupe, ou un régiment seul

(defun command-units (regiments)
  "REGIMENTS rassemblés en unités, dans l'ordre : le groupe d'un régiment lié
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
      (progn (setf (group-orders unit) nil)
             (order-group-move unit x y facing))
      (order-move unit x y facing)))

;;; Attaque du groupe
;;;
;;; À distance (un clic sur l'ennemi, pour un groupe qui a des tireurs) : le
;;; groupe marche sur l'ennemi jusqu'à ce que ses tireurs l'aient à portée, puis
;;; s'arrête face à lui ; ses tireurs tirent (sans ordre d'attaque, ils suivent
;;; leur exercice). Au contact (Ctrl + clic, ou un groupe sans tireurs) : le
;;; régiment de tête (les piques, à défaut la mêlée à pied) attaque comme un
;;; régiment seul, et les autres le suivent à leur place, tournés avec lui :
;;; arrêtés quand il s'arrête au contact, les tireurs des ailes tirent. Un
;;; régiment en mêlée, ou qui a reçu une autre attaque (riposte), ne suit plus
;;; jusqu'à ce qu'il en ait fini.

(defun group-shooters (group)
  (remove-if-not (lambda (r) (and (group-active-p r) (ranged-regiment-p r)))
                 (group-members group)))

(defun group-attack (group target &optional melee)
  "Lance GROUP sur le régiment TARGET : à distance s'il a des tireurs, sinon ou
avec MELEE au contact."
  (setf (group-orders group) (if (or melee (null (group-shooters group)))
                                 (list :attack (regiment-index target) :melee)
                                 (list :attack (regiment-index target)))
        (group-fresh-p group) t
        (group-holding-p group) nil))

(defun group-follower-p (regiment)
  "REGIMENT suit son groupe : il tient, n'est pas en mêlée et n'a pas d'autre
ordre qu'une marche."
  (and (group-active-p regiment)
       (member (first (regiment-orders regiment)) '(nil :move))
       (not (regiment-in-melee-p regiment))))

(defun steer-group (group x y facing &optional except)
  "Place les formations des régiments qui suivent GROUP (sauf EXCEPT) autour du
centre X, Y, front vers FACING, sans les reformer."
  (setf (group-facing group) (float facing 1f0))
  (loop for (regiment px py front) in (group-placements group x y facing)
        when (and (not (eq regiment except)) (group-follower-p regiment))
          do (let ((formation (regiment-formation regiment)))
               (setf (formation-x formation) px
                     (formation-y formation) py
                     (formation-facing formation) front
                     (regiment-orders regiment) (list :move px py front)
                     (regiment-holding-p regiment) nil
                     (regiment-slots-dirty-p regiment) t))))

(defun group-anchor (group)
  "Régiment de tête d'une attaque au contact : les piques, à défaut la mêlée à
pied, à défaut le premier qui tient."
  (let ((active (remove-if-not #'group-active-p (group-members group))))
    (or (find :pikes active :key #'regiment-role)
        (find :foot active :key #'regiment-role)
        (find :cavalry active :key #'regiment-role)
        (first active))))

(defun facing-toward (x y tx ty)
  (float (atan (- ty y) (- tx x)) 1f0))

(defun update-group-melee (group enemy)
  (let ((anchor (group-anchor group)))
    (when anchor
      (unless (or (eq (first (regiment-orders anchor)) :attack)
                  (regiment-in-melee-p anchor))
        (order-attack anchor enemy :melee t))
      (let* ((formation (regiment-formation anchor))
             (facing (formation-facing formation))
             (place (nth (position anchor (group-members group)) (group-places group))))
        (multiple-value-bind (ox oy) (group-point 0f0 0f0 facing place)
          (let ((cx (- (formation-x formation) ox)) (cy (- (formation-y formation) oy)))
            (steer-group group cx cy facing anchor)
            (when (and (group-shelter-p group) (eq (group-disposition group) :tercio)
                       (eq (regiment-role anchor) :pikes))
              ;; Les tireurs à l'abri derrière les piques (SHELTER-PLACES),
              ;; leurs manches refermées.
              (dolist (entry (shelter-places
                              (loop for r in (group-members group)
                                    for p in (group-places group)
                                    when (group-active-p r) collect (cons r p))))
                (when (and (ranged-regiment-p (car entry)) (group-follower-p (car entry)))
                  (set-regiment-gap (car entry) 0f0)
                  (multiple-value-bind (px py) (group-point cx cy facing (cdr entry))
                    (let ((f (regiment-formation (car entry))))
                      (setf (formation-x f) px (formation-y f) py (formation-facing f) facing
                            (regiment-orders (car entry)) (list :move px py facing)
                            (regiment-slots-dirty-p (car entry)) t))))))))))))

(defun update-group-ranged (group enemy soldiers)
  (let* ((shooters (group-shooters group))
         (range (reduce #'min shooters
                        :key (lambda (r) (attack-reach (stats-primary (regiment-stats r))))))
         (gap (reduce #'min shooters :key (lambda (r) (fire-distance r enemy soldiers)))))
    (multiple-value-bind (cx cy) (group-center group soldiers)
      (multiple-value-bind (ex ey) (regiment-centroid enemy soldiers)
        (when cx
          (let ((toward (facing-toward cx cy ex ey)))
            (cond ((group-holding-p group)
                   (if (> gap (* *fire-resume* range))
                       (setf (group-holding-p group) nil)
                       ;; Face à l'ennemi, sans bouger son centre.
                       (when (< (cos (- toward (group-facing group))) *fire-turn-cos*)
                         (steer-group group cx cy toward))))
                  ((<= gap (* *fire-distance* range))
                   (setf (group-holding-p group) t)
                   (steer-group group cx cy toward))
                  (t (steer-group group ex ey toward)))))))))

(defun update-groups (battle)
  "Soutien mutuel et attaque de chaque groupe, au tick d'un ordre (l'attaque)
puis tous les *ADVANCE-PERIOD* ticks. L'ennemi détruit ou débandé, l'attaque prend fin là où est le groupe."
  (let ((soldiers (battle-soldiers battle))
        (period (zerop (mod (battle-tick-count battle) *advance-period*))))
    (dolist (group (battle-groups battle))
      (when period (update-support group soldiers))
      (let ((orders (group-orders group)))
        (when (and orders (or period (group-fresh-p group)))
          (let ((enemy (aref (battle-regiments battle) (second orders))))
            (cond ((or (zerop (regiment-alive enemy)) (regiment-routed-p enemy)
                       (notany #'group-active-p (group-members group)))
                   (setf (group-orders group) nil))
                  (t
                   (when (group-fresh-p group)
                     ;; Le groupe se reforme à ses places, tourné vers l'ennemi.
                     (setf (group-fresh-p group) nil)
                     (multiple-value-bind (cx cy) (group-center group soldiers)
                       (when cx
                         (multiple-value-bind (ex ey) (regiment-centroid enemy soldiers)
                           (order-group-move group cx cy (facing-toward cx cy ex ey))))))
                   (if (or (eq (third orders) :melee) (null (group-shooters group)))
                       (update-group-melee group enemy)
                       (update-group-ranged group enemy soldiers))))))))))
