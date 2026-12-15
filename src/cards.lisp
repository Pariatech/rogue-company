(in-package #:rogue-company)

;;; Cartes des régiments : une carte par régiment du joueur, en bas de l'écran,
;;; au-dessus de l'aide. Chacune donne le nom court, l'effectif (vivants / de
;;; départ), le moral en barre, le chiffre où il est rangé (Ctrl + chiffre) et,
;;; d'un liseré de couleur, son groupe ; les régiments d'un groupe sont côte à
;;; côte. Clic : choisir le régiment ; Maj + clic : toutes les cartes depuis la
;;; dernière cliquée jusqu'à celle-ci ; Ctrl (ou Cmd) + clic : l'ajouter ou le
;;; retirer ; double clic : centrer la caméra dessus. Débandé : grisé ; détruit : sombre.
;;; Le dessin n'alloue pas (WRITE-INTEGER-INTO) ; l'ordre des cartes se refait
;;; chaque image, une petite liste.

(defparameter *card-gap* 6 "Intervalle entre deux cartes, en pixels.")

(defparameter *card-double-seconds* 0.4
  "Deux clics sur la même carte en moins de ce temps centrent la caméra.")

(defparameter *group-stripe-colors*
  #((240 200 80 255) (120 210 240 255) (200 140 240 255) (130 230 130 255)
    (250 150 110 255) (240 240 240 255))
  "Couleur du liseré de chaque groupe, dans l'ordre de BATTLE-GROUPS.")

(defun card-unit ()
  "Unité de taille des cartes, en pixels : suit la hauteur de la fenêtre comme le texte."
  (text-size 20))

(defun card-height () (* 7 (card-unit)))

(defun cards-top ()
  "Haut de la rangée de cartes : le panneau et la barre de boutons vont au-dessus."
  (- *window-height* (text-size 16) 20 (card-height)))

(defun card-regiments (battle)
  "Régiments du joueur dans l'ordre des cartes : par indice, les régiments d'un
groupe à la suite du premier d'entre eux."
  (let ((mine (loop for regiment across (battle-regiments battle)
                    when (= (regiment-side regiment) *player-side*) collect regiment)))
    (flet ((key (regiment)
             (let ((group (regiment-group regiment)))
               (if group
                   (reduce #'min (group-members group) :key #'regiment-index)
                   (regiment-index regiment)))))
      (stable-sort mine (lambda (a b)
                          (or (< (key a) (key b))
                              (and (= (key a) (key b))
                                   (< (regiment-index a) (regiment-index b)))))))))

(defmacro do-cards ((regiment x y width height) battle &body body)
  "BODY pour chaque carte, de gauche à droite, avec sa place à l'écran : rangée
centrée, cartes rétrécies si elles ne tiennent pas dans la largeur."
  (let ((regiments (gensym)) (n (gensym)))
    `(let* ((,regiments (card-regiments ,battle))
            (,n (length ,regiments)))
       (when (plusp ,n)
         (let* ((,height (card-height))
                (,width (min (* 9 (card-unit))
                             (floor (- *window-width* 20 (* *card-gap* (1- ,n))) ,n)))
                (,x (- (floor *window-width* 2)
                       (floor (+ (* ,n ,width) (* *card-gap* (1- ,n))) 2)))
                (,y (cards-top)))
           (declare (ignorable ,height))
           (dolist (,regiment ,regiments)
             ,@body
             (incf ,x (+ ,width *card-gap*))))))))

(defun card-at (battle mx my)
  "Régiment de la carte sous le point MX, MY de l'écran, ou NIL."
  (do-cards (regiment x y width height) battle
    (when (and (<= x mx (+ x width)) (<= y my (+ y height)))
      (return-from card-at regiment)))
  nil)

(defun short-name (regiment)
  "Nom du régiment sans son camp : « Piquiers rouges » -> « Piquiers »."
  (let* ((name (regiment-name regiment))
         (space (position #\Space name :from-end t)))
    (if space (subseq name 0 space) name)))

(defun card-range (battle from to)
  "Indices des régiments commandables des cartes de FROM à TO (indices de
régiments), bornes comprises, dans l'ordre des cartes."
  (let* ((cards (card-regiments battle))
         (a (position from cards :key #'regiment-index))
         (b (position to cards :key #'regiment-index)))
    (if (and a b)
        (loop for regiment in (subseq cards (min a b) (1+ (max a b)))
              when (commandable-p regiment) collect (regiment-index regiment))
        (list to))))

(defun click-card (command battle camera regiment &optional mode)
  "Clic sur la carte de REGIMENT. MODE : NIL, le choisir seul ; :RANGE (Maj),
choisir toutes les cartes depuis la dernière cliquée sans Maj ; :TOGGLE (Ctrl
ou Cmd), l'ajouter ou le retirer. Un second clic sur la même carte, peu après,
centre la caméra dessus."
  (let ((k (regiment-index regiment))
        (now (/ (get-internal-real-time) (float internal-time-units-per-second)))
        (last (command-last-card command)))
    (when (commandable-p regiment)
      (setf (command-selection command)
            (case mode
              (:range (card-range battle (or (command-card-anchor command) k) k))
              (:toggle (if (member k (command-selection command))
                           (remove k (command-selection command))
                           (cons k (command-selection command))))
              (t (list k))))
      (unless (eq mode :range)
        (setf (command-card-anchor command) k)))
    (if (and last (= (car last) k) (< (- now (cdr last)) *card-double-seconds*))
        (progn (center-camera-on camera (list regiment) (battle-soldiers battle))
               (setf (command-last-card command) nil))
        (setf (command-last-card command) (cons k now)))))

(defun draw-cards (command battle)
  "Les cartes des régiments du joueur."
  (let ((selection (command-selection command))
        (buffer (command-card-text command))
        (unit (card-unit))
        (name-size (text-size 16))
        (count-size (text-size 28))
        (small (text-size 14)))
    (do-cards (regiment x y width height) battle
      (let* ((dead (zerop (regiment-alive regiment)))
             (routed (regiment-routed-p regiment))
             (selected (member (regiment-index regiment) selection))
             (base (side-color *player-side*))
             (shade (cond (dead 0.25) (routed 0.45) (selected 0.85) (t 0.6))))
        (draw-rectangle x y width height
                        (list (round (* shade (first base))) (round (* shade (second base)))
                              (round (* shade (third base))) 230))
        ;; Liseré du groupe, en haut.
        (let ((group (regiment-group regiment)))
          (when group
            (draw-rectangle x y width (max 3 (floor unit 4))
                            (svref *group-stripe-colors*
                                   (mod (or (position group (battle-groups battle)) 0)
                                        (length *group-stripe-colors*))))))
        (when selected
          (let ((x1 (+ x width -1)) (y1 (+ y height -1)))
            (dolist (d '(0 1))
              (draw-line (+ x d) (+ y d) (- x1 d) (+ y d) *selection-color*)
              (draw-line (- x1 d) (+ y d) (- x1 d) (- y1 d) *selection-color*)
              (draw-line (- x1 d) (- y1 d) (+ x d) (- y1 d) *selection-color*)
              (draw-line (+ x d) (- y1 d) (+ x d) (+ y d) *selection-color*))))
        (let ((pad (max 4 (floor unit 3)))
              (text (if (or dead routed) :gray :white)))
          (draw-text (command-card-name command regiment) (+ x pad) (+ y pad) name-size text)
          ;; Chiffre de rangement, en haut à droite.
          (let ((digit (regiment-hotkey command regiment)))
            (when digit
              (let ((label (write-integer-into digit buffer)))
                (draw-text label (- (+ x width) pad (measure-text label name-size)) (+ y pad)
                           name-size :yellow))))
          ;; Effectif : vivants en grand, de départ en petit.
          (let* ((count-y (+ y pad name-size (floor pad 2)))
                 (alive (write-integer-into (regiment-alive regiment) buffer))
                 (alive-width (measure-text alive count-size)))
            (draw-text alive (+ x pad) count-y count-size text)
            (let ((capacity (write-integer-into (regiment-capacity regiment) buffer)))
              (draw-text "/" (+ x pad alive-width 3) (+ count-y (- count-size small)) small :lightgray)
              (draw-text capacity (+ x pad alive-width 3 (measure-text "/" small) 2)
                         (+ count-y (- count-size small)) small :lightgray)))
          ;; Moral : barre en bas, verte à plein, rouge au plus bas.
          (unless dead
            (let* ((full (max 1f0 (stats-morale (regiment-stats regiment))))
                   (part (max 0f0 (min 1f0 (/ (regiment-morale regiment) full))))
                   (bar-h (max 3 (floor unit 3)))
                   (bar-y (- (+ y height) pad bar-h))
                   (bar-w (- width (* 2 pad))))
              (draw-rectangle (+ x pad) bar-y bar-w bar-h '(20 20 20 200))
              (draw-rectangle (+ x pad) bar-y (round (* part bar-w)) bar-h
                              (list (round (* 255 (- 1 part))) (round (* 200 part)) 60 255)))))))))
