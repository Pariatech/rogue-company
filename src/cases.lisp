(in-package #:rogue-company)

;;; Cases d'un régiment : les places de sa formation. Le rang et la file d'un
;;; soldat (SOLDIERS-RANK, SOLDIERS-FILE) sont les coordonnées de sa case ; la
;;; plage du régiment reste rangée par case, rang puis file.
;;;
;;; Chaque case a une arme attendue, un rectangle d'origine (le rectangle
;;; dessiné d'où elle vient) et peut être dormante. Trois mécanismes placent les
;;; soldats, et lisent tous ces attributs :
;;;   - la gravité (REMOVE-SOLDIER, combat.lisp) : une case vide, non dormante,
;;;     attire le premier soldat de son arme attendue derrière elle dans sa file
;;;     (GRAVITY-SOURCE) ;
;;;   - la reformation (LAYOUT-REGIMENT, regiment.lisp) : rangs pleins, le
;;;     dernier centré, puis RESET-CASES ;
;;;   - les déplacements (MOVE-SOLDIERS) : chaque soldat vers une case, jamais
;;;     deux vers la même ; une case quittée pour un autre rectangle dort.
;;;
;;; Les tableaux des cases sont alloués à l'ajout du régiment (MAKE-REGIMENT-CASES),
;;; assez grands pour toute grille de ses soldats : aucun système n'alloue.

(defun regiment-weapon-key (regiment)
  "Arme principale de la dotation de REGIMENT : l'arme attendue de ses cases."
  (getf (stats-loadout (regiment-stats regiment)) :main))

(defun make-regiment-cases (regiment)
  "Alloue les tableaux des cases et des déplacements de REGIMENT. Une grille de
ses soldats en rangs pleins compte au plus ALIVE + FILES cases, donc moins de
deux fois sa capacité."
  (let ((cases (+ 2 (* 2 (regiment-capacity regiment))))
        (capacity (regiment-capacity regiment)))
    (setf (regiment-case-weapons regiment) (make-array cases :initial-element nil)
          (regiment-case-dormant regiment) (make-array cases :element-type 'bit :initial-element 0)
          (regiment-case-rectangles regiment) (make-array cases :element-type 'fixnum
                                                                :initial-element 0)
          (regiment-case-occupants regiment) (make-array cases :element-type 'fixnum
                                                               :initial-element -1)
          (regiment-moves regiment) (make-array (* 4 (max 1 capacity)) :element-type 'fixnum
                                                                       :initial-element 0))
    regiment))

(defun case-count (regiment)
  (length (regiment-case-weapons regiment)))

(declaim (inline case-index))
(defun case-index (regiment rank file)
  "Numéro de la case (RANK, FILE) de REGIMENT."
  (+ (* rank (regiment-case-files regiment)) file))

(defun soldier-case (regiment soldiers i)
  "Numéro de la case du soldat I."
  (case-index regiment (aref (soldiers-rank soldiers) i) (aref (soldiers-file soldiers) i)))

(defun reset-cases (regiment &optional (weapon (regiment-weapon-key regiment)))
  "Après une reformation : la grille prend les files de la formation, toutes
les cases attendent WEAPON, viennent du rectangle 0 et sont éveillées."
  (setf (regiment-case-files regiment)
        (max 1 (formation-files (regiment-formation regiment) (max 1 (regiment-alive regiment)))))
  (fill (regiment-case-weapons regiment) weapon)
  (fill (regiment-case-dormant regiment) 0)
  (fill (regiment-case-rectangles regiment) 0)
  regiment)

;;; Gravité

(defun gravity-source (regiment soldiers hole)
  "Soldat qui vient combler la case du soldat HOLE (mort, ou parti vers
l'avant) : le premier derrière lui dans sa file dont l'arme principale est
l'arme attendue de la case, ou NIL. Une case dormante n'attire personne. La
plage est rangée par case : tout homme de la file plus loin dans la plage est
derrière."
  (let* ((ranks (soldiers-rank soldiers))
         (files (soldiers-file soldiers))
         (rank (aref ranks hole))
         (file (aref files hole))
         (case (case-index regiment rank file)))
    (when (and (< case (case-count regiment))
               (zerop (sbit (regiment-case-dormant regiment) case)))
      (let ((weapon (svref (regiment-case-weapons regiment) case)))
        (loop for j from (1+ hole) below (regiment-end regiment)
              when (and (= (aref files j) file) (> (aref ranks j) rank)
                        (eq (soldier-weapon-key soldiers j) weapon))
                return j)))))

;;; Déplacements

(defun settle-case (regiment soldiers case)
  "Gravité pour la case CASE, vide et éveillée : le premier soldat derrière elle
dans sa file, de son arme attendue, y avance ; sa case se vide et attire à son
tour. Ne change que les rangs : la plage est à ranger ensuite (SORT-BY-CASE)."
  (let ((ranks (soldiers-rank soldiers))
        (files (soldiers-file soldiers)))
    (loop
      (when (or (= 1 (sbit (regiment-case-dormant regiment) case))
                ;; Déjà comblée, par la gravité d'une autre case de la même action.
                (loop for j from (regiment-start regiment) below (regiment-end regiment)
                      thereis (= case (soldier-case regiment soldiers j))))
        (return))
      (multiple-value-bind (rank file) (floor case (regiment-case-files regiment))
        (let ((weapon (svref (regiment-case-weapons regiment) case))
              (best nil))
          (loop for j from (regiment-start regiment) below (regiment-end regiment)
                do (when (and (= (aref files j) file) (> (aref ranks j) rank)
                              (or (null best) (< (aref ranks j) (aref ranks best)))
                              (eq (soldier-weapon-key soldiers j) weapon))
                     (setf best j)))
          (unless best (return))
          (setf case (soldier-case regiment soldiers best)
                (aref ranks best) rank))))))

(defun exchange-soldiers (soldiers i j)
  "Échange les soldats I et J dans tous les tableaux, rang et file compris :
chacun garde sa case."
  (dolist (slot *soldier-float-arrays*)
    (let ((array (slot-value soldiers slot)))
      (rotatef (aref array i) (aref array j))))
  (dolist (slot *soldier-fixnum-arrays*)
    (let ((array (slot-value soldiers slot)))
      (rotatef (aref array i) (aref array j)))))

(defun sort-by-case (regiment soldiers)
  "Range la plage de REGIMENT par case, rang puis file, en échangeant les
soldats ; le porteur d'étendard est suivi. Peu de soldats sont hors de place
après un déplacement : un tri par insertion suffit."
  (let ((start (regiment-start regiment))
        (end (regiment-end regiment))
        (bearer (regiment-bearer regiment)))
    (flet ((key (i) (soldier-case regiment soldiers i)))
      (loop for i from (1+ start) below end
            do (loop for j downfrom i above start
                     while (> (key (1- j)) (key j))
                     do (exchange-soldiers soldiers (1- j) j)
                        (cond ((= bearer j) (setf bearer (1- j)))
                              ((= bearer (1- j)) (setf bearer j))))))
    (setf (regiment-bearer regiment) bearer)))

(defun set-move (regiment k soldier case)
  "Inscrit le déplacement n° K : SOLDIER vers la case CASE."
  (let ((moves (regiment-moves regiment)))
    (setf (aref moves (* 4 k)) soldier
          (aref moves (+ 1 (* 4 k))) case
          (aref moves (+ 2 (* 4 k))) 1)))

(defun move-soldiers (regiment soldiers count)
  "Applique ensemble les COUNT déplacements inscrits par SET-MOVE. Une case n'a
qu'un occupant et qu'une destination : un déplacement est valide si sa case est
libre, ou quittée par son occupant dans la même action (les cycles sont
permis, d'où la contremarche) ; sinon il est sauté, et son soldat reste, ce qui
peut invalider ceux qui visaient sa case. Une case quittée pour un autre
rectangle s'endort ; la case visée s'éveille. Une case quittée qui reste vide
et éveillée attire par gravité (SETTLE-CASE) : un soldat envoyé au fond de sa
file s'arrête derrière le dernier. Renvoie le nombre de soldats déplacés."
  (let* ((moves (regiment-moves regiment))
         (occupants (regiment-case-occupants regiment))
         (dormant (regiment-case-dormant regiment))
         (rectangles (regiment-case-rectangles regiment))
         (cases (case-count regiment))
         (ranks (soldiers-rank soldiers))
         (files (soldiers-file soldiers))
         (case-files (regiment-case-files regiment))
         (applied 0))
    (flet ((soldier (k) (aref moves (* 4 k)))
           (target (k) (aref moves (+ 1 (* 4 k))))
           (valid-p (k) (= 1 (aref moves (+ 2 (* 4 k)))))
           (invalidate (k) (setf (aref moves (+ 2 (* 4 k))) 0))
           (vacated (k) (aref moves (+ 3 (* 4 k)))))
      (fill occupants -1)
      (loop for i from (regiment-start regiment) below (regiment-end regiment)
            do (setf (aref occupants (soldier-case regiment soldiers i)) i))
      (dotimes (k count)
        (unless (< -1 (target k) cases) (invalidate k)))
      ;; Jusqu'au point fixe : un déplacement sauté laisse son soldat en place.
      (loop
        (let ((changed nil))
          (dotimes (k count)
            (when (and (valid-p k)
                       (or
                        ;; Une case déjà visée par un déplacement précédent.
                        (loop for earlier below k
                              thereis (and (valid-p earlier) (= (target earlier) (target k))))
                        ;; Une case occupée par un soldat qui reste.
                        (let ((occupant (aref occupants (target k))))
                          (and (>= occupant 0) (/= occupant (soldier k))
                               (loop for other below count
                                     never (and (valid-p other) (= (soldier other) occupant)))))))
              (invalidate k)
              (setf changed t)))
          (unless changed (return))))
      ;; Dormance, avec les cases de départ d'avant le déplacement. VACATED :
      ;; la case de départ si elle reste vide, sinon -1.
      (dotimes (k count)
        (when (valid-p k)
          (let ((from (soldier-case regiment soldiers (soldier k))))
            (setf (aref moves (+ 3 (* 4 k)))
                  (if (and (/= from (target k))
                           (loop for other below count
                                 never (and (valid-p other) (= (target other) from))))
                      from
                      -1))
            (when (and (>= (vacated k) 0)
                       (/= (aref rectangles from) (aref rectangles (target k))))
              (setf (sbit dormant from) 1))
            (setf (sbit dormant (target k)) 0))))
      (dotimes (k count)
        (when (valid-p k)
          (multiple-value-bind (rank file) (floor (target k) case-files)
            (unless (and (= rank (aref ranks (soldier k))) (= file (aref files (soldier k))))
              (incf applied))
            (setf (aref ranks (soldier k)) rank
                  (aref files (soldier k)) file))))
      ;; Les cases laissées vides et éveillées attirent leur file.
      (dotimes (k count)
        (when (and (valid-p k) (>= (vacated k) 0))
          (settle-case regiment soldiers (vacated k)))))
    (when (plusp applied)
      (sort-by-case regiment soldiers)
      (setf (regiment-slots-dirty-p regiment) t))
    applied))
