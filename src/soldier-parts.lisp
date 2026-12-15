(in-package #:rogue-company)

;;; Soldats en morceaux : un corps, une tête, deux mains et deux pieds séparés,
;;; dessinés par scripts/draw-parts.lisp (surimpressions part-* de l'atlas),
;;; que le jeu place et anime lui-même. Remplace le sprite du soldat quand
;;; *SOLDIER-STYLE* vaut :PARTS (touche V dans la bataille).
;;;
;;; Chaque morceau a une position dans le repère du soldat : vers l'avant, vers
;;; sa droite, et en hauteur, en mètres. Elle se projette à l'écran selon son
;;; orientation réelle (pas seulement 8 directions) : le sol en vue de dessus,
;;; la hauteur vers le haut de l'écran. Seuls le corps et la tête ont une image
;;; par direction ; les mains et les pieds sont les mêmes vus de partout.
;;;
;;; Les mains tiennent la pique dessinée (dressée ou croisée, poussée par le
;;; coup) ou la hampe du porteur d'étendard. Ordre de dessin d'un soldat : les
;;; pieds, ce qui est derrière son corps (plus loin de l'écran), le corps, la
;;; tête, puis ce qui est devant.

(defparameter *part-body-height* 0.55f0 "Centre du corps au-dessus du sol, en mètres.")
(defparameter *part-head-height* 1.19f0 "Centre de la tête au-dessus du sol, en mètres.")
(defparameter *part-foot-height* 0.06f0 "Centre d'un pied au-dessus du sol, en mètres.")
(defparameter *part-foot-side* 0.11f0 "Écart de chaque pied à l'axe du soldat, en mètres.")
(defparameter *part-stride* 0.13f0 "Avance d'un pied en marche, de part et d'autre, en mètres.")
(defparameter *part-foot-lift* 0.07f0 "Hauteur d'un pied levé en marche, en mètres.")
(defparameter *part-bob* 0.05f0 "Rebond du corps et de la tête en marche, en mètres.")
(defparameter *part-hand-height* 0.5f0 "Mains vides, au repos, en mètres du sol.")
(defparameter *part-hand-side* 0.36f0 "Mains vides : écart à l'axe, en mètres.")
(defparameter *part-hand-swing* 0.1f0 "Mains vides : balancement en marche, en mètres.")
(defparameter *part-pike-side* 0.14f0
  "Pique croisée : décalage de son axe vers la droite du soldat, en mètres.")
(defparameter *part-pike-rear-hand* -0.15f0
  "Pique croisée : main arrière, depuis le point de prise de la pique, en mètres.")
(defparameter *part-pike-front-hand* 0.35f0
  "Pique croisée : main avant, depuis le point de prise de la pique, en mètres.")
(defparameter *part-hand-thrust* 0.5f0
  "Part du coup de pique suivie par les mains : la pique glisse entre elles.")
(defparameter *part-upright-side* 0.26f0
  "Pique dressée et hampe du porteur : à droite du soldat, en mètres.")
(defparameter *part-upright-forward* 0.05f0
  "Pique dressée et hampe du porteur : pied en avant du soldat, en mètres.")
(defparameter *part-upright-low-hand* 0.5f0 "Pique dressée : main basse, en mètres du sol.")
(defparameter *part-upright-high-hand* 0.8f0 "Pique dressée : main haute, en mètres du sol.")
(defparameter *bearer-pole-height* 3.5f0
  "Hampe du porteur, en mètres : assez haute pour que le drapeau, agrandi
(*FLAG-ENLARGEMENT*), flotte au-dessus des têtes.")
(defparameter *bearer-pole-lean* 0.15f0 "Hampe du porteur : avance du sommet, en mètres.")
(defparameter *finial-color* '(232 190 64))
;;; Épée et rondache : l'épée est un trait (lame d'acier, garde dorée) tenu par
;;; la main droite, la rondache un morceau tenu par la main gauche. Une pose
;;; est un tableau de 6 nombres : la main (avant, droite, hauteur), puis la
;;; direction de la lame dans le même repère.

(defun pose (&rest values)
  (make-array 6 :element-type 'single-float
                :initial-contents (mapcar (lambda (v) (float v 1f0)) values)))

(defparameter *sword-length* 0.8f0 "Lame de l'épée, en mètres.")
(defparameter *dagger-length* 0.3f0 "Lame de la dague des piquiers, en mètres.")
;;; Lance : couchée sous le bras droit en garde et à la charge, poussée par le
;;; coup ; dressée au repos. Le fer est celui de la pique (*PIKE-HEAD*).
(defparameter *lance-length* 3.2f0 "Lance, de bout en bout, en mètres.")
(defparameter *lance-behind* 0.8f0 "Lance couchée : longueur derrière la main, en mètres.")
(defparameter *lance-height* 0.75f0 "Lance couchée : hauteur au-dessus du cavalier haussé, en mètres.")
(defparameter *lance-side* 0.22f0 "Lance couchée : à droite de l'axe du cavalier, en mètres.")
(defparameter *greatsword-length* 1.3f0 "Lame de l'espadon, en mètres.")
(defparameter *greatsword-grip* 0.16f0
  "Espadon : la main gauche tient la poignée à cette distance sous la droite, en mètres.")
(defparameter *sword-guard* 0.07f0 "Demi-largeur de la garde, en mètres.")
(defparameter *sword-guard-color* '(196 150 64))
(defparameter *sword-strike-seconds* 0.45f0
  "Durée d'un coup d'épée : armer, frapper, revenir en garde.")
(defparameter *sword-rest* (pose 0.12 0.3 0.5 0.2 0.05 1.0)
  "Épée au repos : portée droite, le long du corps.")
(defparameter *sword-guard-pose* (pose 0.32 0.24 0.75 0.9 -0.15 0.45)
  "Épée en garde, pointe vers l'ennemi.")
(defparameter *sword-raised* (pose 0.15 0.28 1.05 -0.3 0.1 1.0)
  "Coup d'épée armé, lame levée en arrière.")
(defparameter *sword-cut* (pose 0.5 0.05 0.6 0.75 -0.35 -0.55)
  "Fin du coup, lame abattue en avant.")
;;; Hallebarde : hampe tenue à deux mains sur la droite, fer au bout (pointe,
;;; hache vers l'avant, bec vers l'arrière). Une pose de hallebarde : la main
;;; avant (avant, droite, hauteur), puis l'angle de la hampe au-dessus de
;;; l'horizontale, vers l'avant (les deux dernières valeurs ne servent pas).

(defparameter *halberd-length* 2.5f0 "Hallebarde, de bout en bout, en mètres.")
(defparameter *halberd-head* 0.4f0 "Fer de la hallebarde (pointe et hache), en mètres.")
(defparameter *halberd-grip* 0.85f0 "Du pied de la hampe à la main avant, en mètres.")
(defparameter *halberd-hand-gap* 0.45f0 "Écart des deux mains sur la hampe, en mètres.")
(defparameter *halberd-axe* 0.22f0 "Largeur de la hache, en mètres.")
(defparameter *halberd-strike-seconds* 0.6f0
  "Durée d'un coup de hallebarde : lever, abattre, revenir en garde.")
(defparameter *halberd-rest* (pose 0.1 0.25 0.9 1.47 0 0) "Hallebarde au repos, dressée.")
(defparameter *halberd-guard* (pose 0.35 0.22 1.0 0.9 0 0) "Hallebarde en garde, fer haut vers l'ennemi.")
(defparameter *halberd-raised* (pose 0.2 0.22 1.15 1.75 0 0) "Coup armé, fer levé en arrière.")
(defparameter *halberd-cut* (pose 0.5 0.15 0.85 -0.1 0 0) "Fin du coup, fer abattu en avant.")

;;; Arquebuse : crosse de bois, canon d'acier. Une pose d'arquebuse : la crosse
;;; (avant, droite, hauteur), puis la bouche du canon, dans le repère du soldat.

(defparameter *gun-rest* (pose 0.28 0.18 0.8 -0.5 0.3 1.65)
  "Arquebuse au repos, sur l'épaule, inclinée vers l'arrière.")
(defparameter *gun-aim* (pose 0.05 0.18 1.0 1.15 0.12 1.08)
  "Arquebuse en joue, à l'épaule, canon vers l'ennemi.")
(defparameter *gun-stock* 0.7f0
  "Part de l'arquebuse en bois, depuis la crosse : le fût court sous presque tout
le canon, seule la bouche est d'acier.")
(defparameter *gun-load* (pose 0.35 0.2 0.02 0.45 0.12 1.18)
  "Arquebuse posée pour la recharger : crosse à terre devant le pied droit,
canon dressé ; la main gauche tient le canon, la droite bourre la charge.")
(defparameter *gun-hold-seconds* 0.4f0 "Arquebuse gardée en joue après le coup.")
(defparameter *gun-lower-seconds* 0.4f0
  "Passage de la joue à la pose de rechargement, et de celle-ci à la joue (ou à
l'épaule) à la fin du rechargement.")
(defparameter *gun-ram-seconds* 1f0 "Un aller-retour de la baguette.")
(defparameter *gun-ram-stroke* 0.25f0
  "Course de la main qui bourre, au-dessus de la bouche, en part de l'arquebuse.")
(defvar *gun-pose-scratch* (make-array 6 :element-type 'single-float :initial-element 0f0)
  "Pose d'arquebuse interpolée du soldat en cours de dessin.")
(defparameter *gun-recoil* 0.12f0 "Recul de l'arquebuse au coup, en mètres.")
(defparameter *gun-flash-seconds* 0.15f0 "Durée de l'éclair à la bouche du canon.")
(defparameter *gun-smoke-seconds* 1.2f0 "Durée de la fumée d'un coup.")
(defparameter *gun-smoke-size* 0.9f0 "Taille finale d'une bouffée de fumée, en mètres.")
(defparameter *gun-smoke-rise* 1.2f0 "Montée de la fumée, en mètres.")

(defparameter *shield-rest* (pose 0.12 -0.3 0.62 0 0 0)
  "Rondache au repos, au bout du bras gauche (seules les trois premières valeurs servent).")
(defparameter *stun-recoil* 0.2f0
  "Pas en arrière, en mètres, d'un soldat étourdi (dessin seulement).")

(defparameter *stun-recoil-ticks* 6f0
  "Ticks d'étourdissement restants sous lesquels le soldat revient de son pas en
arrière.")

(defparameter *shield-guard* (pose 0.38 -0.18 0.78 0 0 0)
  "Rondache en garde, devant le corps.")
(defparameter *shield-facing-threshold* 0.4f0
  "Sinus de l'orientation au-delà duquel on voit la rondache de face (vers
l'écran) ou de dos ; entre les deux, de profil.")

;;; Cheval : corps, encolure et tête en un morceau par direction (part-horse,
;;; dessiné par scripts/draw-parts.lisp, le centre de son image à
;;; *HORSE-ANCHOR* au-dessus du sol), jambes tracées ici : de la hanche au
;;; genou, puis au sabot, au trot (diagonales ensemble). Le cavalier est un
;;; soldat en morceaux haussé de *HORSE-SEAT*, pieds aux étriers.

(defparameter *horse-anchor* 1.25f0 "Hauteur du centre de l'image du cheval, en mètres (comme draw-parts).")
(defparameter *horse-hip-forward* 0.52f0 "Épaules et hanches : avance (±) depuis le centre, en mètres.")
(defparameter *horse-hip-side* 0.13f0 "Jambes : écart à l'axe du cheval, en mètres.")
(defparameter *horse-hip-height* 1.05f0 "Haut des jambes, en mètres.")
(defparameter *horse-knee-height* 0.5f0 "Genou, en mètres.")
(defparameter *horse-stride* 0.32f0 "Avance d'un sabot au trot, de part et d'autre, en mètres.")
(defparameter *horse-lift* 0.18f0 "Hauteur d'un sabot levé, en mètres.")
(defparameter *horse-leg-width* 0.1f0 "Épaisseur d'une jambe, en mètres.")
(defparameter *horse-gait* 1.6f0 "Cadence du trot, en part de celle de la marche à pied.")
(defparameter *horse-bob* 0.06f0 "Rebond du cheval au trot, en mètres.")
(defparameter *horse-leg-color* '(122 74 42) "Jambe, du haut au genou.")
(defparameter *horse-shank-color* '(56 40 34) "Jambe, du genou au sabot.")
(defparameter *horse-dead-tilt* 0.35f0
  "Cheval mort : il bascule d'un demi-tour moins cet angle, en radians, et reste
les jambes en l'air, de biais.")
(defparameter *horse-lying-height* 0.45f0
  "Cheval mort, couché sur le flanc : hauteur du centre de son image, en mètres.")
(defparameter *rider-foot-side* 0.33f0 "Étriers : écart à l'axe, en mètres.")
(defparameter *rider-foot-height* -0.42f0
  "Étriers : hauteur sous le bas du corps du cavalier haussé, en mètres.")

;;; Arme en main : au changement d'arme, le soldat garde l'ancienne en main
;;; jusqu'à la fin de l'animation du coup qu'il vient d'en porter.

(defun shown-weapon (stats current switch-timer strike-age previous-anim)
  "Arme à dessiner (0 principale, 1 secondaire) pour un soldat qui tient CURRENT
depuis que sa minuterie de changement (SWITCH-TIMER, ticks restants) a démarré :
l'ancienne si son dernier coup, vieux de STRIKE-AGE ticks, lui a été porté avant
le changement et que son animation (PREVIOUS-ANIM ticks) n'est pas finie."
  (declare (type fixnum current switch-timer) (type single-float strike-age previous-anim))
  (if (plusp switch-timer)
      (let* ((attack (if (zerop current) (stats-primary stats) (stats-secondary stats)))
             (since-switch (float (- (attack-ready-time attack) switch-timer) 1f0)))
        (if (and (< since-switch strike-age) (< strike-age previous-anim))
            (- 1 current)
            current))
      current))

(defparameter *part-depth-squash* 0.5f0
  "Vue de trois quarts : part de la profondeur au sol (vers le haut ou le bas de
l'écran) que gardent les décalages du corps (mains, pieds, épée, rondache,
pique dressée). Sans elle, la main gauche d'un soldat tourné vers l'ouest
tombe de toute la largeur de l'épaule. Les piques croisées et les positions des
soldats gardent toute la profondeur : leur pointe doit atteindre l'ennemi.")

(defparameter *part-cull-margin* 6f0
  "Marge hors écran, en mètres, sous laquelle un soldat se dessine encore : une
pique croisée dépasse de lui.")

(defparameter *voxel-bearer-pole* '(0.089f0 0.344f0 3.5f0 0.25f0)
  "Hampe du porte-enseigne de voxelite (models/porte-enseigne.vxl) au repos :
sommet en avant, à droite de l'axe du soldat et en hauteur, puis longueur de la
pointe dorée, en mètres (blocs × 0,0625).")

(defparameter *voxel-height-scale* (cos (/ (float pi 1f0) 6f0))
  "Hauteur à l'écran d'un mètre vertical d'une planche de voxelite : la caméra
de l'export regarde de 30° au-dessus de l'horizon (cos 30°).")

(defparameter *voxel-muzzles*
  (make-array 9 :element-type 'single-float
                :initial-contents '(1.11f0 0.12f0 1.356f0 1.078f0 0.12f0 1.156f0 1.187f0 0.244f0 1.254f0))
  "Bouche du canon de l'arquebusier de voxelite (models/arquebusier.vxl) en joue
debout, à genoux, courbé : en avant, à droite de l'axe du soldat et en hauteur,
en mètres (blocs × 0,0625), mesurée dans le modèle.")

(defun voxel-bearer-p (regiment atlas)
  "Vrai si le porteur de REGIMENT se dessine avec une planche de porte-enseigne
(piquiers, ou arquebusiers et mousquetaires : même hampe)."
  (and *voxel-soldiers*
       (not (getf (stats-loadout (regiment-stats regiment)) :mount))
       (case (regiment-weapon-look regiment)
         (1 (and (atlas-sheet atlas :porte-enseigne) (atlas-sheet atlas :piquier)))
         (4 (and (atlas-sheet atlas :porte-enseigne-arquebusier) (atlas-sheet atlas :arquebusier)))
         (t nil))))

(defun bearer-finial-length (voxel)
  "Longueur de la pointe dorée de la hampe, en mètres : le drapeau pend dessous."
  (if voxel (fourth *voxel-bearer-pole*) *finial-length*))

(defun bearer-pole-top (x y facing zoom &optional voxel)
  "Sommet de la hampe d'un porteur dessiné en morceaux (ou, VOXEL vrai, avec la
planche du porte-enseigne), à l'écran, pour un porteur au sol en X, Y (écran)
regardant vers FACING."
  (let* ((c (cos facing)) (s (sin facing))
         (f (if voxel (first *voxel-bearer-pole*) (+ *part-upright-forward* *bearer-pole-lean*)))
         (r (if voxel (second *voxel-bearer-pole*) *part-upright-side*))
         (h (if voxel (* *voxel-height-scale* (third *voxel-bearer-pole*)) *bearer-pole-height*)))
    (values (+ x (* zoom (- (* f c) (* r s))))
            (+ y (* zoom (- (* *part-depth-squash* (+ (* f s) (* r c))) h))))))

;;; Quads du lot des morceaux. Ces macros lisent dans la portée de l'appel :
;;; SCALE (pixels d'écran par pixel de sprite), CELL-U, CELL-V, TEXEL-U,
;;; TEXEL-V (atlas), HALF-LINE, SOLID-U et SOLID-V (traits unis).

(defmacro part-quad (row column w h x y flip red green blue)
  "Morceau de W × H pixels de sprite, case COLUMN de la rangée ROW de l'atlas,
centré en X, Y à l'écran, sur des pixels entiers."
  `(let* ((pw (* scale ,w)) (ph (* scale ,h))
          (left (fround (- ,x (* 0.5f0 pw))))
          (top (fround (- ,y (* 0.5f0 ph))))
          (right (+ left pw)) (bottom (+ top ph))
          (ua (* cell-u (float ,column 1f0)))
          (ub (+ ua (* texel-u ,w)))
          (u0 (if ,flip ub ua)) (u1 (if ,flip ua ub))
          (v0 (* cell-v (float ,row 1f0)))
          (v1 (+ v0 (* texel-v ,h))))
     (declare (type single-float pw ph left top right bottom ua ub u0 u1 v0 v1))
     (rlgl:color-4ub ,red ,green ,blue 255)
     (rlgl::texcoord-2f u0 v0) (rlgl:vertex-2f left top)
     (rlgl::texcoord-2f u0 v1) (rlgl:vertex-2f left bottom)
     (rlgl::texcoord-2f u1 v1) (rlgl:vertex-2f right bottom)
     (rlgl::texcoord-2f u1 v0) (rlgl:vertex-2f right top)))

(defparameter *voxel-soldiers* t
  "Dessine les piquiers avec la planche de voxelite (:piquier de l'atlas) au
lieu des morceaux ; B bascule en bataille.")

(defparameter *voxel-frames-per-second* 12f0
  "Images par seconde des planches de voxelite (voxelite : une image sur deux
d'un clip à 24 images par seconde).")

(defmacro voxel-quad (frames base anchor-x anchor-y mask-dy x y shade red green blue)
  "Image d'une planche de voxelite : la case dont les 6 entiers commencent à
BASE dans FRAMES, son ancre (ANCHOR-X, ANCHOR-Y dans la case) au point X, Y de
l'écran, assombrie à SHADE ; puis son masque, MASK-DY pixels plus bas dans
l'atlas, teint de RED GREEN BLUE."
  `(let ((w (aref ,frames (+ ,base 2))))
     (when (plusp w)
       (let* ((ax (float (aref ,frames ,base) 1f0))
              (ay (float (aref ,frames (+ ,base 1)) 1f0))
              (wf (float w 1f0))
              (hf (float (aref ,frames (+ ,base 3)) 1f0))
              (left (fround (- ,x (* scale (float (- ,anchor-x (aref ,frames (+ ,base 4))) 1f0)))))
              (top (fround (- ,y (* scale (float (- ,anchor-y (aref ,frames (+ ,base 5))) 1f0)))))
              (right (+ left (* scale wf))) (bottom (+ top (* scale hf)))
              (u0 (* texel-u ax)) (u1 (* texel-u (+ ax wf)))
              (v0 (* texel-v ay)) (v1 (* texel-v (+ ay hf)))
              (dv (* texel-v (float ,mask-dy 1f0))))
         (declare (type single-float ax ay wf hf left top right bottom u0 u1 v0 v1 dv))
         (rlgl:color-4ub ,shade ,shade ,shade 255)
         (rlgl::texcoord-2f u0 v0) (rlgl:vertex-2f left top)
         (rlgl::texcoord-2f u0 v1) (rlgl:vertex-2f left bottom)
         (rlgl::texcoord-2f u1 v1) (rlgl:vertex-2f right bottom)
         (rlgl::texcoord-2f u1 v0) (rlgl:vertex-2f right top)
         (rlgl:color-4ub ,red ,green ,blue 255)
         (rlgl::texcoord-2f u0 (+ v0 dv)) (rlgl:vertex-2f left top)
         (rlgl::texcoord-2f u0 (+ v1 dv)) (rlgl:vertex-2f left bottom)
         (rlgl::texcoord-2f u1 (+ v1 dv)) (rlgl:vertex-2f right bottom)
         (rlgl::texcoord-2f u1 (+ v0 dv)) (rlgl:vertex-2f right top)))))

(defmacro gun-shot-quads ()
  "Coup de feu : éclair à la bouche du canon (BX, BY à l'écran), puis fumée qui
monte, grossit et s'efface, selon SHOT-AGE (ticks, négatif : rien). Lit dans la
portée de l'appel ZOOM, C, FLASH-TICKS, SMOKE-TICKS, SMOKE-SIZE, SMOKE-RISE,
SOLID-U et SOLID-V."
  `(when (>= shot-age 0f0)
     (when (< shot-age flash-ticks)
       (let ((f (* 0.08f0 zoom)))
         (solid-quad (- bx f) by bx (- by f) (+ bx f) by bx (+ by f) 255 230 120)))
     (let* ((u (/ shot-age smoke-ticks))
            (half (* 0.5f0 zoom smoke-size (+ 0.3f0 (* 0.7f0 u))))
            (px (+ bx (* zoom 0.15f0 u c)))
            (py (- by (* zoom smoke-rise u))))
       (declare (type single-float u half px py))
       (rlgl:color-4ub 215 215 210 (floor (* 170f0 (- 1f0 u))))
       (rlgl::texcoord-2f solid-u solid-v)
       (rlgl:vertex-2f (- px half) (- py half))
       (rlgl:vertex-2f (- px half) (+ py half))
       (rlgl:vertex-2f (+ px half) (+ py half))
       (rlgl:vertex-2f (+ px half) (- py half)))))

(defmacro voxel-row (facing)
  "Rangée d'une planche de voxelite (16 directions) pour un soldat regardant vers
FACING : rangée 0 vers le bas de l'écran (pi/2), rangée 4 vers l'est (0)."
  `(mod (the fixnum (round (- (* 0.5f0 (float pi 1f0)) ,facing) (/ (float pi 1f0) 8f0))) 16))

(defmacro turned-part-quad (row column w h x y flip angle-cos angle-sin red green blue)
  "Comme PART-QUAD, tourné autour de son centre (cosinus et sinus de l'angle,
dans le sens des aiguilles d'une montre à l'écran)."
  `(let* ((hw (* 0.5f0 scale ,w)) (hh (* 0.5f0 scale ,h))
          (ca ,angle-cos) (sa ,angle-sin) (x ,x) (y ,y)
          (ua (* cell-u (float ,column 1f0)))
          (ub (+ ua (* texel-u ,w)))
          (u0 (if ,flip ub ua)) (u1 (if ,flip ua ub))
          (v0 (* cell-v (float ,row 1f0)))
          (v1 (+ v0 (* texel-v ,h))))
     (declare (type single-float hw hh ca sa x y ua ub u0 u1 v0 v1))
     (rlgl:color-4ub ,red ,green ,blue 255)
     (macrolet ((corner (dx dy)
                  `(rlgl:vertex-2f (fround (+ x (- (* ,dx ca) (* ,dy sa))))
                                   (fround (+ y (+ (* ,dx sa) (* ,dy ca)))))))
       (rlgl::texcoord-2f u0 v0) (corner (- hw) (- hh))
       (rlgl::texcoord-2f u0 v1) (corner (- hw) hh)
       (rlgl::texcoord-2f u1 v1) (corner hw hh)
       (rlgl::texcoord-2f u1 v0) (corner hw (- hh)))))

(defmacro line-quad (x0 y0 x1 y1 red green blue)
  "Trait de couleur unie, de l'épaisseur d'une pique."
  `(let* ((ex (- ,x1 ,x0)) (ey (- ,y1 ,y0))
          (length (sqrt (+ (* ex ex) (* ey ey))))
          (nx (if (plusp length) (* half-line (/ (- ey) length)) 0f0))
          (ny (if (plusp length) (* half-line (/ ex length)) 0f0)))
     (declare (type single-float ex ey length nx ny))
     (rlgl:color-4ub ,red ,green ,blue 255)
     (rlgl::texcoord-2f solid-u solid-v)
     (rlgl:vertex-2f (- ,x0 nx) (- ,y0 ny))
     (rlgl:vertex-2f (+ ,x0 nx) (+ ,y0 ny))
     (rlgl:vertex-2f (+ ,x1 nx) (+ ,y1 ny))
     (rlgl:vertex-2f (- ,x1 nx) (- ,y1 ny))))

(defmacro solid-quad (x0 y0 x1 y1 x2 y2 x3 y3 red green blue)
  "Quadrilatère de couleur unie, sommets dans l'ordre du contour."
  `(progn
     (rlgl:color-4ub ,red ,green ,blue 255)
     (rlgl::texcoord-2f solid-u solid-v)
     (rlgl:vertex-2f ,x0 ,y0)
     (rlgl:vertex-2f ,x1 ,y1)
     (rlgl:vertex-2f ,x2 ,y2)
     (rlgl:vertex-2f ,x3 ,y3)))

(defun draw-soldier-parts (battle alpha camera atlas)
  (declare (optimize (speed 3) (safety 1))
           (type single-float alpha))
  (multiple-value-bind (body-row body-frames body-w body-h) (atlas-overlay atlas :part-body)
    (declare (ignore body-frames))
    (multiple-value-bind (head-row head-frames head-w head-h) (atlas-overlay atlas :part-head)
      (declare (ignore head-frames))
      (multiple-value-bind (hand-row hand-frames hand-w hand-h) (atlas-overlay atlas :part-hand)
        (declare (ignore hand-frames))
        (multiple-value-bind (foot-row foot-frames foot-w foot-h) (atlas-overlay atlas :part-foot)
          (declare (ignore foot-frames))
          (multiple-value-bind (solid-row) (atlas-overlay atlas :solid)
            (multiple-value-bind (shield-row shield-frames shield-w shield-h)
                (atlas-overlay atlas :part-shield)
              (declare (ignore shield-frames))
              (multiple-value-bind (horse-row horse-frames horse-w horse-h)
                  (atlas-overlay atlas :part-horse)
                (declare (ignore horse-frames))
                (unless (and body-row head-row hand-row foot-row solid-row shield-row horse-row)
                  (error "Morceaux absents de l'atlas : lancer scripts/draw-parts.lisp puis build-atlas."))
                (draw-parts-batch battle alpha camera atlas
                                  body-row (float body-w 1f0) (float body-h 1f0)
                                  head-row (float head-w 1f0) (float head-h 1f0)
                                  hand-row (float hand-w 1f0) (float hand-h 1f0)
                                  foot-row (float foot-w 1f0) (float foot-h 1f0)
                                  solid-row
                                  shield-row (float shield-w 1f0) (float shield-h 1f0)
                                  horse-row (float horse-w 1f0) (float horse-h 1f0))))))))))


(defvar *first-tick-grid* nil
  "Grille spatiale propre au dessin, pour une bataille au tick 0 (DRAWING-GRID).")

(defun drawing-grid (battle)
  "Grille qui donne l'ordre de dessin des soldats : celle de la bataille, ou, au
tick 0, avant que le premier tick ne l'ait construite, une grille à part. La
grille de la bataille n'est jamais remplie hors d'un tick : le tick suivant
lit celle du tick précédent (LOOSEN-FORMATION), et la simulation dessinée doit
rester celle d'un banc d'essai sans fenêtre."
  (let ((grid (battle-grid battle))
        (soldiers (battle-soldiers battle)))
    (if (or (plusp (grid-size grid)) (plusp (battle-tick-count battle)))
        grid
        (let ((size (* (grid-columns grid) (grid-cell-size grid))))
          (unless (and *first-tick-grid*
                       (= (grid-columns *first-tick-grid*) (grid-columns grid)))
            (setf *first-tick-grid* (make-spatial-grid :size size)))
          (ensure-grid-capacity *first-tick-grid* (soldiers-capacity soldiers))
          (rebuild-grid *first-tick-grid* soldiers)
          *first-tick-grid*))))

(defun draw-parts-batch (battle alpha camera atlas
                         body-row body-w body-h head-row head-w head-h
                         hand-row hand-w hand-h foot-row foot-w foot-h solid-row
                         shield-row shield-w shield-h horse-row horse-w horse-h)
  (declare (optimize (speed 3) (safety 1))
           (type single-float alpha body-w body-h head-w head-h hand-w hand-h foot-w foot-h
                 shield-w shield-h horse-w horse-h)
           (type fixnum body-row head-row hand-row foot-row solid-row shield-row horse-row))
  (let* ((soldiers (battle-soldiers battle))
         (atlas-w (float (the fixnum (atlas-width atlas)) 1f0))
         (atlas-h (float (the fixnum (atlas-height atlas)) 1f0))
         (cell (float (the fixnum (atlas-cell atlas)) 1f0))
         (cell-u (/ cell atlas-w)) (cell-v (/ cell atlas-h))
         (texel-u (/ 1f0 atlas-w)) (texel-v (/ 1f0 atlas-h))
         (solid-u (/ 2f0 atlas-w))
         (solid-v (/ (+ 2f0 (* cell (float solid-row 1f0))) atlas-h))
         (grid (drawing-grid battle))
         (count (grid-size grid))
         (order (grid-sorted grid))
         (xs (soldiers-x soldiers)) (ys (soldiers-y soldiers))
         (prev-xs (soldiers-prev-x soldiers)) (prev-ys (soldiers-prev-y soldiers))
         (facings (soldiers-facing soldiers)) (prev-facings (soldiers-prev-facing soldiers))
         (strike-ticks (soldiers-strike-tick soldiers))
         (soldier-ranks (soldiers-rank soldiers))
         (stuns (soldiers-stun soldiers))
         (marches (soldiers-march soldiers))
         (reloads (soldiers-reload soldiers))
         (recoil-distance (the single-float *stun-recoil*))
         (soldier-regiments (soldiers-regiment soldiers))
         (regiments (battle-regiments battle))
         (bearers (update-bearers battle))
         (lowered-ends *lowered-ends*)
         (regiment-weapons *regiment-weapons*)
         (regiment-shields *regiment-shields*)
         (regiment-mounts *regiment-mounts*)
         (regiment-square-depths *regiment-square-depths*)
         (regiment-square-files *regiment-square-files*)
         (soldier-files (soldiers-file soldiers))
         (horse-anchor (the single-float *horse-anchor*))
         (horse-seat (the single-float *horse-seat*))
         (horse-hip-forward (the single-float *horse-hip-forward*))
         (horse-hip-side (the single-float *horse-hip-side*))
         (horse-hip-height (the single-float *horse-hip-height*))
         (horse-knee-height (the single-float *horse-knee-height*))
         (horse-stride (the single-float *horse-stride*))
         (horse-lift (the single-float *horse-lift*))
         (horse-leg-half (* 0.5f0 (the single-float *horse-leg-width*)))
         (horse-gait (the single-float *horse-gait*))
         (horse-bob (the single-float *horse-bob*))
         (rider-foot-side (the single-float *rider-foot-side*))
         (rider-foot-height (the single-float *rider-foot-height*))
         (leg-color *horse-leg-color*) (shank-color *horse-shank-color*)
         (leg-r (first leg-color)) (leg-g (second leg-color)) (leg-b (third leg-color))
         (shank-r (first shank-color)) (shank-g (second shank-color)) (shank-b (third shank-color))
         (regiment-guards *regiment-guards*)
         (regiment-crouch *regiment-crouch*)
         (regiment-stoop *regiment-stoop*)
         (regiment-aim-ranks *regiment-aim-ranks*)
         (crouch-height (the single-float *crouch-height*))
         (soldier-weapons (soldiers-weapon soldiers))
         (switch-timers (soldiers-switch-timer soldiers))
         (loadouts (battle-loadouts battle))
         (soldier-loadouts (soldiers-loadout soldiers))
         (tick (battle-tick-count battle))
         (zoom (camera-zoom camera))
         (scale (the single-float (camera-sprite-scale camera)))
         (width (float (the fixnum *window-width*) 1f0))
         (height (float (the fixnum *window-height*) 1f0))
         (origin-x (- (* 0.5f0 width) (* zoom (the single-float (camera-x camera)))))
         (origin-y (- (* 0.5f0 height) (* zoom (the single-float (camera-y camera)))))
         (margin (* zoom (the single-float *part-cull-margin*)))
         (squash (the single-float *part-depth-squash*))
         (strips *direction-strips*)
         (mirrored *direction-mirrored*)
         (eighth (/ (float pi 1f0) 4f0))
         (two-pi (* 2f0 (float pi 1f0)))
         (pi-f (float pi 1f0))
         (threshold2 (expt (the single-float *walk-threshold*) 2))
         ;; Cycle de marche : deux pas par cycle de 8 images de marche.
         (walk-cycles (let ((cycles (* (/ (the single-float *walk-frames-per-second*) 8f0)
                                       (/ (+ (float (the fixnum tick) 1f0) alpha)
                                          (float +ticks-per-second+ 1f0)))))
                        (- cycles (ffloor cycles))))
         (body-height (the single-float *part-body-height*))
         (head-height (the single-float *part-head-height*))
         (foot-height (the single-float *part-foot-height*))
         (foot-side (the single-float *part-foot-side*))
         (stride (the single-float *part-stride*))
         (foot-lift (the single-float *part-foot-lift*))
         (bob-height (the single-float *part-bob*))
         (hand-height (the single-float *part-hand-height*))
         (hand-side (the single-float *part-hand-side*))
         (hand-swing (the single-float *part-hand-swing*))
         (pikes (and *draw-pikes* t))
         (pike-length (the single-float *pike-length*))
         (pike-head (the single-float *pike-head*))
         (pike-lean (the single-float *pike-lean*))
         (pike-hand (the single-float *pike-hand-height*))
         (pike-rise (the single-float *pike-rank-rise*))
         (pike-behind (the single-float *pike-behind*))
         (pike-thrust (the single-float *pike-thrust*))
         (thrust-ticks (* (the single-float *pike-thrust-seconds*) (float +ticks-per-second+ 1f0)))
         (pike-side (the single-float *part-pike-side*))
         (rear-hand (the single-float *part-pike-rear-hand*))
         (front-hand (the single-float *part-pike-front-hand*))
         (hand-thrust (the single-float *part-hand-thrust*))
         (upright-side (the single-float *part-upright-side*))
         (upright-forward (the single-float *part-upright-forward*))
         (low-hand (the single-float *part-upright-low-hand*))
         (high-hand (the single-float *part-upright-high-hand*))
         (pole-height (the single-float *bearer-pole-height*))
         (pole-lean (the single-float *bearer-pole-lean*))
         (finial (the single-float *finial-length*))
         (half-line (* 0.5f0 scale (the single-float *pike-width*)))
         (sword-length (the single-float *sword-length*))
         (dagger-length (the single-float *dagger-length*))
         (greatsword-length (the single-float *greatsword-length*))
         (greatsword-grip (the single-float *greatsword-grip*))
         (sword-guard (the single-float *sword-guard*))
         (strike-ticks-sword (* (the single-float *sword-strike-seconds*)
                                (float +ticks-per-second+ 1f0)))
         (sword-rest *sword-rest*) (sword-guard-pose *sword-guard-pose*)
         (sword-raised *sword-raised*) (sword-cut *sword-cut*)
         (shield-rest *shield-rest*) (shield-guard *shield-guard*)
         (halberd-length (the single-float *halberd-length*))
         (halberd-head (the single-float *halberd-head*))
         (halberd-grip (the single-float *halberd-grip*))
         (halberd-gap (the single-float *halberd-hand-gap*))
         (halberd-axe (the single-float *halberd-axe*))
         (strike-ticks-halberd (* (the single-float *halberd-strike-seconds*)
                                  (float +ticks-per-second+ 1f0)))
         (gun-rest *gun-rest*) (gun-aim *gun-aim*) (gun-load *gun-load*)
         (gun-pose *gun-pose-scratch*)
         (gun-hold (* (the single-float *gun-hold-seconds*) (float +ticks-per-second+ 1f0)))
         (gun-lower (* (the single-float *gun-lower-seconds*) (float +ticks-per-second+ 1f0)))
         (gun-ram (* (the single-float *gun-ram-seconds*) (float +ticks-per-second+ 1f0)))
         (gun-ram-stroke (the single-float *gun-ram-stroke*))
         (gun-stock (the single-float *gun-stock*))
         (gun-recoil (the single-float *gun-recoil*))
         (flash-ticks (* (the single-float *gun-flash-seconds*) (float +ticks-per-second+ 1f0)))
         (smoke-ticks (* (the single-float *gun-smoke-seconds*) (float +ticks-per-second+ 1f0)))
         (smoke-size (the single-float *gun-smoke-size*))
         (smoke-rise (the single-float *gun-smoke-rise*))
         (halberd-rest *halberd-rest*) (halberd-guard *halberd-guard*)
         (halberd-raised *halberd-raised*) (halberd-cut *halberd-cut*)
         (shield-threshold (the single-float *shield-facing-threshold*))
         (piquier (atlas-sheet atlas :piquier))
         (voxel-on (and piquier *voxel-soldiers* t))
         (vx-frames (if piquier (voxel-sheet-frames piquier) (make-array 0 :element-type 'fixnum)))
         (vx-rows (if piquier (voxel-sheet-rows piquier) 16))
         (vx-anchor-x (if piquier (voxel-sheet-anchor-x piquier) 0))
         (vx-anchor-y (if piquier (voxel-sheet-anchor-y piquier) 0))
         (vx-mask-dy (if piquier (voxel-sheet-mask-dy piquier) 0))
         ;; Ticks par image de planche.
         (vx-ticks (/ (float +ticks-per-second+ 1f0) (the single-float *voxel-frames-per-second*)))
         (vx-clips (if piquier (voxel-sheet-clips piquier)
                       (make-array +voxel-clip-slots+ :element-type 'fixnum :initial-element 0)))
         ;; Porte-enseigne des piquiers : sa planche, ou les morceaux sans elle.
         (porte (atlas-sheet atlas :porte-enseigne))
         (pe-frames (if porte (voxel-sheet-frames porte) vx-frames))
         (pe-rows (if porte (voxel-sheet-rows porte) vx-rows))
         (pe-anchor-x (if porte (voxel-sheet-anchor-x porte) vx-anchor-x))
         (pe-anchor-y (if porte (voxel-sheet-anchor-y porte) vx-anchor-y))
         (pe-mask-dy (if porte (voxel-sheet-mask-dy porte) vx-mask-dy))
         (pe-clips (if porte (voxel-sheet-clips porte) vx-clips))
         ;; Arquebusiers et mousquetaires : leur planche, ou les morceaux sans elle.
         (arquebusier (and *voxel-soldiers* (atlas-sheet atlas :arquebusier)))
         (aq-frames (if arquebusier (voxel-sheet-frames arquebusier) vx-frames))
         (aq-rows (if arquebusier (voxel-sheet-rows arquebusier) vx-rows))
         (aq-anchor-x (if arquebusier (voxel-sheet-anchor-x arquebusier) vx-anchor-x))
         (aq-anchor-y (if arquebusier (voxel-sheet-anchor-y arquebusier) vx-anchor-y))
         (aq-mask-dy (if arquebusier (voxel-sheet-mask-dy arquebusier) vx-mask-dy))
         (aq-clips (if arquebusier (voxel-sheet-clips arquebusier) vx-clips))
         ;; Porte-enseigne des arquebusiers : sa planche, ou les morceaux sans elle.
         (porte-aq (atlas-sheet atlas :porte-enseigne-arquebusier))
         (pa-frames (if porte-aq (voxel-sheet-frames porte-aq) vx-frames))
         (pa-rows (if porte-aq (voxel-sheet-rows porte-aq) vx-rows))
         (pa-anchor-x (if porte-aq (voxel-sheet-anchor-x porte-aq) vx-anchor-x))
         (pa-anchor-y (if porte-aq (voxel-sheet-anchor-y porte-aq) vx-anchor-y))
         (pa-mask-dy (if porte-aq (voxel-sheet-mask-dy porte-aq) vx-mask-dy))
         (pa-clips (if porte-aq (voxel-sheet-clips porte-aq) vx-clips))
         (muzzles *voxel-muzzles*)
         (voxel-height-scale (the single-float *voxel-height-scale*))
         ;; Images de planche écoulées depuis le début de la bataille.
         (vx-clock (* (the single-float *voxel-frames-per-second*)
                      (/ (+ (float (the fixnum tick) 1f0) alpha) (float +ticks-per-second+ 1f0))))
         (wood *pike-wood*) (steel *pike-steel*) (gold *finial-color*)
         (brass *sword-guard-color*)
         (wood-r (first wood)) (wood-g (second wood)) (wood-b (third wood))
         (steel-r (first steel)) (steel-g (second steel)) (steel-b (third steel))
         (gold-r (first gold)) (gold-g (second gold)) (gold-b (third gold))
         (brass-r (first brass)) (brass-g (second brass)) (brass-b (third brass)))
    (declare (type (simple-array fixnum (*)) vx-frames) (type (simple-array fixnum (64)) vx-clips)
             (type fixnum vx-rows vx-anchor-x vx-anchor-y vx-mask-dy)
             (type single-float vx-clock vx-ticks)
             (type (simple-array fixnum (*)) pe-frames) (type (simple-array fixnum (64)) pe-clips)
             (type fixnum pe-rows pe-anchor-x pe-anchor-y pe-mask-dy)
             (type (simple-array fixnum (*)) aq-frames) (type (simple-array fixnum (64)) aq-clips)
             (type fixnum aq-rows aq-anchor-x aq-anchor-y aq-mask-dy)
             (type (simple-array fixnum (*)) pa-frames) (type (simple-array fixnum (64)) pa-clips)
             (type fixnum pa-rows pa-anchor-x pa-anchor-y pa-mask-dy)
             (type (simple-array single-float (9)) muzzles) (type single-float voxel-height-scale))
    (declare (type fixnum count tick)
             (type single-float recoil-distance)
             (type fixnum-array order strike-ticks soldier-ranks stuns marches reloads soldier-regiments bearers lowered-ends
                   regiment-weapons regiment-shields regiment-mounts
                   regiment-square-depths regiment-square-files soldier-files
                   regiment-guards regiment-crouch regiment-stoop regiment-aim-ranks soldier-weapons
                   switch-timers soldier-loadouts)
             (type vector loadouts)
             (type single-float crouch-height horse-anchor horse-seat horse-hip-forward
                   horse-hip-side horse-hip-height horse-knee-height horse-stride horse-lift
                   horse-leg-half horse-gait horse-bob rider-foot-side rider-foot-height)
             (type (integer 0 255) leg-r leg-g leg-b shank-r shank-g shank-b)
             (type (simple-array single-float (6)) sword-rest sword-guard-pose sword-raised
                   sword-cut shield-rest shield-guard halberd-rest halberd-guard
                   halberd-raised halberd-cut gun-rest gun-aim gun-load gun-pose)
             (type single-float gun-hold gun-lower gun-ram gun-ram-stroke)
             (type single-float gun-stock gun-recoil flash-ticks smoke-ticks smoke-size smoke-rise)
             (type single-float halberd-length halberd-head halberd-grip halberd-gap
                   halberd-axe strike-ticks-halberd)
             (type single-float sword-length dagger-length greatsword-length greatsword-grip
                   sword-guard strike-ticks-sword
                   shield-threshold)
             (type (integer 0 255) brass-r brass-g brass-b)
             (type float-array xs ys prev-xs prev-ys facings prev-facings)
             (type simple-vector strips mirrored)
             (type vector regiments)
             (type single-float cell cell-u cell-v texel-u texel-v solid-u solid-v zoom scale
                   width height origin-x origin-y margin squash eighth two-pi pi-f threshold2 walk-cycles
                   body-height head-height foot-height foot-side stride foot-lift bob-height
                   hand-height hand-side hand-swing pike-length pike-head pike-lean pike-hand
                   pike-rise pike-behind pike-thrust thrust-ticks pike-side rear-hand front-hand
                   hand-thrust upright-side upright-forward low-hand high-hand pole-height
                   pole-lean finial half-line)
             (type (integer 0 255) wood-r wood-g wood-b steel-r steel-g steel-b
                   gold-r gold-g gold-b))
    (rlgl:set-texture (raylib:texture-id (atlas-texture atlas)))
    (rlgl:begin 7)                      ; RL_QUADS
    (dotimes (k count)
      (let* ((i (aref order k))
             (px (aref prev-xs i)) (py (aref prev-ys i))
             (dx (- (aref xs i) px)) (dy (- (aref ys i) py))
             ;; Point du sol sous le soldat, à l'écran.
             (sx (+ origin-x (* zoom (+ px (* alpha dx)))))
             (sy (+ origin-y (* zoom (+ py (* alpha dy))))))
        (declare (type fixnum i) (type single-float px py dx dy sx sy))
        (when (and (< (- margin) sx (+ width margin)) (< (- margin) sy (+ height margin)))
          (let* ((pf (aref prev-facings i))
                 (facing (+ pf (* alpha (wrap-angle (- (aref facings i) pf)))))
                 (c (cos facing)) (s (sin facing))
                 ;; Étourdi par un coup : un pas en arrière, garde baissée.
                 (stunned (plusp (aref stuns i)))
                 (recoil (if stunned
                             (* zoom recoil-distance
                                (min 1f0 (/ (float (aref stuns i) 1f0)
                                        (the single-float *stun-recoil-ticks*))))
                             0f0))
                 (sx (- sx (* recoil c)))
                 (sy (- sy (* recoil squash s)))
                 ;; Cavalier : le cheval part du sol, le cavalier de la selle.
                 (mounted (= 1 (aref regiment-mounts (aref soldier-regiments i))))
                 (ground-sy sy)
                 (sy (if mounted (- sy (* zoom horse-seat)) sy))
                 (direction (mod (the fixnum (round facing eighth)) 8))
                 (frame (the fixnum (svref strips direction)))
                 (mirror (eql 1 (svref mirrored direction)))
                 (regiment-index (aref soldier-regiments i))
                 (bearer (= i (aref bearers regiment-index)))
                 (moving (> (+ (* dx dx) (* dy dy)) threshold2))
                 ;; Phase de marche, décalée par soldat pour casser le pas.
                 (phase (if moving
                            (* two-pi (+ walk-cycles (* 0.375f0 (float (logand i 7) 1f0))))
                            0f0))
                 (swing (sin phase))
                 (lift (cos phase))
                 ;; Accroupi après sa salve (feu par rang) : corps, tête et mains
                 ;; plus bas, les pieds restent au sol.
                 (rank (aref soldier-ranks i))
                 ;; Courbé (salvée) : à mi-hauteur.
                 (bob (- (if moving (* bob-height (abs lift)) 0f0)
                         (cond ((< rank (aref regiment-crouch regiment-index)) crouch-height)
                               ((= rank (aref regiment-stoop regiment-index))
                                (* 0.5f0 crouch-height))
                               (t 0f0))))
                 (color (side-color (regiment-side (aref regiments regiment-index))))
                 (team-r (first color)) (team-g (second color)) (team-b (third color))
                 ;; Mains et perche (pique ou hampe) : extrémités A (pied) et B
                 ;; (pointe), point C où commence le fer ou la pointe dorée, et
                 ;; point de prise M. La partie A-M et la partie M-B passent
                 ;; chacune derrière ou devant le corps.
                 (hand1-x 0f0) (hand1-y 0f0) (hand1-depth 0f0)
                 (hand2-x 0f0) (hand2-y 0f0) (hand2-depth 0f0)
                 (pole nil)
                 (ax 0f0) (ay 0f0) (mx 0f0) (my 0f0) (cx 0f0) (cy 0f0) (bx 0f0) (by 0f0)
                 (rear-behind nil) (front-behind nil)
                 (weapon (aref regiment-weapons regiment-index))
                 ;; Arme en main, l'ancienne jusqu'à la fin de l'animation de
                 ;; son dernier coup (SHOWN-WEAPON).
                 (hand (shown-weapon (soldier-stats loadouts soldier-loadouts i)
                                     (aref soldier-weapons i) (aref switch-timers i)
                                     (+ alpha (float (min 1000000 (- tick (aref strike-ticks i))) 1f0))
                                     (if (zerop (aref soldier-weapons i))
                                         strike-ticks-sword
                                         (case weapon
                                           ((1 6) thrust-ticks)
                                           (3 strike-ticks-halberd)
                                           (5 strike-ticks-sword)
                                           (t 0f0)))))
                 ;; Lame tenue par la main droite (HAND2) : poignée H, pointe T,
                 ;; garde de G1 à G2. Rondache tenue par la main gauche (HAND1).
                 (blade nil)
                 (hilt-x 0f0) (hilt-y 0f0) (tip-x 0f0) (tip-y 0f0)
                 (guard1-x 0f0) (guard1-y 0f0) (guard2-x 0f0) (guard2-y 0f0)
                 ;; Hache de la hallebarde : contour P1 E1 E2 P2, bec de P3 à K.
                 (axe nil)
                 ;; Âge du dernier coup de feu, en ticks, ou négatif : éclair et fumée.
                 (shot-age -1f0)
                 (p1x 0f0) (p1y 0f0) (e1x 0f0) (e1y 0f0) (e2x 0f0) (e2y 0f0)
                 (p2x 0f0) (p2y 0f0) (p3x 0f0) (p3y 0f0) (kx 0f0) (ky 0f0)
                 (shield (and (= 1 (aref regiment-shields regiment-index)) (not bearer)))
                 (shield-frame (cond ((> s shield-threshold) 0)
                                     ((< s (- shield-threshold)) 2)
                                     (t 1))))
            (declare (type single-float pf facing c s recoil sx sy phase swing lift bob
                           hand1-x hand1-y hand1-depth hand2-x hand2-y hand2-depth
                           ax ay mx my cx cy bx by hilt-x hilt-y tip-x tip-y
                           guard1-x guard1-y guard2-x guard2-y
                           p1x p1y e1x e1y e2x e2y p2x p2y p3x p3y kx ky shot-age)
                     (type fixnum direction frame regiment-index weapon hand shield-frame)
                     (type (integer 0 255) team-r team-g team-b))
            (if (or (and voxel-on (= weapon 1) (not mounted) (or (not bearer) porte))
                    (and arquebusier (= weapon 4) (not mounted) (or (not bearer) porte-aq)))
                ;; Piquier ou arquebusier de voxelite, ou leur porte-enseigne :
                ;; une image de la planche selon son état.
                (let* ((gun (= weapon 4))
                       (clips (cond ((and bearer gun) pa-clips) (bearer pe-clips) (gun aq-clips) (t vx-clips)))
                       ;; Tireur : debout (0), à genoux (1) ou courbé (2).
                       (posture (cond ((< rank (aref regiment-crouch regiment-index)) 1)
                                      ((= rank (aref regiment-stoop regiment-index)) 2)
                                      (t 0)))
                       (edge-rank (let ((depth (aref regiment-square-depths regiment-index)))
                                    (if (plusp depth)
                                        (square-edge-depth depth
                                                           (aref regiment-square-files regiment-index)
                                                           (aref soldier-ranks i) (aref soldier-files i))
                                        (aref soldier-ranks i))))
                       (age (+ alpha (float (min 1000000 (- tick (aref strike-ticks i))) 1f0)))
                       ;; Clips en boucle : décalés par soldat.
                       (looped (+ (the fixnum (floor vx-clock)) (* 5 (logand i 15))))
                       (clip 0) (frame 0))
                  (declare (type (simple-array fixnum (64)) clips)
                           (type fixnum edge-rank looped clip frame posture) (type single-float age))
                  (macrolet ((play (id amount)
                               ;; Image AMOUNT (de 0 à 1) du clip ID.
                               `(let ((count (aref clips (1+ (* 2 ,id)))))
                                  (setf clip ,id
                                        frame (min (1- count)
                                                   (max 0 (the fixnum (floor (* ,amount (float count 1f0)))))))))
                             (cycle (id)
                               `(setf clip ,id frame (mod looped (max 1 (aref clips (1+ (* 2 ,id))))))))
                    (cond (stunned
                           ;; Rejeté par le coup (image 3), il revient en garde
                           ;; à la fin de l'étourdissement.
                           (let ((count (aref clips (1+ (* 2 +clip-etourdi+)))))
                             (setf clip +clip-etourdi+
                                   frame (max (min 3 (1- count))
                                              (- count 1 (the fixnum
                                                              (floor (/ (float (aref stuns i) 1f0) vx-ticks))))))))
                          ;; Le porte-enseigne ne frappe pas.
                          ((and bearer moving)
                           (play +clip-marche+ (- (/ phase two-pi) (ffloor (/ phase two-pi)))))
                          (bearer (cycle +clip-repos+))
                          ((= 1 hand)
                           (if (< age strike-ticks-sword)
                               (play +clip-attaque-epee+ (/ age strike-ticks-sword))
                               (cycle +clip-garde-epee+)))
                          (gun
                           ;; Comme les morceaux : à l'épaule en marche ; en joue
                           ;; (en garde, dans un rang qui tire) ou à l'épaule,
                           ;; chargé ; après le coup, abaisser, recharger, puis
                           ;; relever quand il est presque rechargé.
                           (let ((guard (and (= 1 (aref regiment-guards regiment-index))
                                             (< rank (aref regiment-aim-ranks regiment-index))))
                                 (left (float (aref reloads i) 1f0)))
                             (declare (type single-float left))
                             (when (< age smoke-ticks) (setf shot-age age))
                             (cond ((or moving (plusp (aref marches i)))
                                    (if moving
                                        (play +clip-marche+ (- (/ phase two-pi) (ffloor (/ phase two-pi))))
                                        (cycle +clip-repos+)))
                                   ((not (plusp left))
                                    (if guard
                                        (cycle (case posture (1 +clip-joue-genou+) (2 +clip-joue-courbe+) (t +clip-joue+)))
                                        (cycle +clip-repos+)))
                                   ((< age gun-hold)
                                    (play (case posture (1 +clip-tir-genou+) (2 +clip-tir-courbe+) (t +clip-tir+))
                                          (/ age gun-hold)))
                                   ((< age (+ gun-hold gun-lower))
                                    (play +clip-abaisse+ (/ (- age gun-hold) gun-lower)))
                                   ((< left gun-lower)
                                    (play (if guard +clip-releve+ +clip-epaule+) (- 1f0 (/ left gun-lower))))
                                   (t (cycle +clip-recharge+)))))
                          ((< edge-rank (aref lowered-ends regiment-index))
                           (cond ((< age thrust-ticks)
                                  (play +clip-attaque-pique+ (/ age thrust-ticks)))
                                 ;; Avance sur l'ennemi en présentant la pique.
                                 (moving
                                  (play +clip-marche-pique+ (- (/ phase two-pi) (ffloor (/ phase two-pi)))))
                                 (t (cycle +clip-garde-pique+))))
                          (moving
                           (play +clip-marche+ (- (/ phase two-pi) (ffloor (/ phase two-pi)))))
                          (t (cycle +clip-repos+))))
                  (let ((base (* 6 (+ (* (+ (aref clips (* 2 clip)) frame)
                                         (cond ((and bearer gun) pa-rows) (bearer pe-rows) (gun aq-rows) (t vx-rows)))
                                      (voxel-row facing)))))
                    (declare (type fixnum base))
                    (cond ((and bearer gun)
                           (voxel-quad pa-frames base pa-anchor-x pa-anchor-y pa-mask-dy sx sy 255
                                       team-r team-g team-b))
                          (bearer
                           (voxel-quad pe-frames base pe-anchor-x pe-anchor-y pe-mask-dy sx sy 255
                                       team-r team-g team-b))
                          (gun
                           (voxel-quad aq-frames base aq-anchor-x aq-anchor-y aq-mask-dy sx sy 255
                                       team-r team-g team-b)
                           ;; Éclair et fumée à la bouche du canon en joue.
                           (when (>= shot-age 0f0)
                             (let* ((k (* 3 posture))
                                    (f (aref muzzles k)) (r (aref muzzles (+ k 1))) (h (aref muzzles (+ k 2))))
                               (declare (type fixnum k) (type single-float f r h))
                               (setf bx (+ sx (* zoom (- (* f c) (* r s))))
                                     by (+ sy (* zoom (- (* squash (+ (* f s) (* r c))) (* voxel-height-scale h)))))
                               (gun-shot-quads))))
                          (t
                           (voxel-quad vx-frames base vx-anchor-x vx-anchor-y vx-mask-dy sx sy 255
                                       team-r team-g team-b)))))
            (macrolet ((project (f r h)
                         ;; Écran x, écran y et profondeur (vers l'écran) d'un point
                         ;; du repère du soldat, profondeur écrasée (*PART-DEPTH-SQUASH*).
                         `(let ((ground-x (- (* ,f c) (* ,r s)))
                                (ground-y (+ (* ,f s) (* ,r c))))
                            (values (+ sx (* zoom ground-x))
                                    (- (+ sy (* zoom squash ground-y)) (* zoom ,h))
                                    ground-y)))
                       (project-flat (f r h)
                         ;; Comme PROJECT, avec toute la profondeur : pique croisée.
                         `(let ((ground-x (- (* ,f c) (* ,r s)))
                                (ground-y (+ (* ,f s) (* ,r c))))
                            (values (+ sx (* zoom ground-x))
                                    (- (+ sy (* zoom ground-y)) (* zoom ,h))
                                    ground-y)))
                       (hand (x y) `(part-quad hand-row 0 hand-w hand-h ,x ,y nil 255 255 255))
                       (blade-part (behind)
                         ;; La lame et la garde, du côté BEHIND du corps.
                         `(when (and blade (eq (< hand2-depth 0f0) ,behind))
                            (line-quad hilt-x hilt-y tip-x tip-y steel-r steel-g steel-b)
                            (line-quad guard1-x guard1-y guard2-x guard2-y brass-r brass-g brass-b)))
                       (shield-part (behind)
                         `(when (and shield (eq (< hand1-depth 0f0) ,behind))
                            (part-quad shield-row shield-frame shield-w shield-h hand1-x hand1-y
                                       nil 255 255 255)
                            (part-quad (1+ shield-row) shield-frame shield-w shield-h
                                       hand1-x hand1-y nil team-r team-g team-b)))
                       (pole-part (behind)
                         ;; Les parties de la perche du côté BEHIND du corps.
                         `(when pole
                            (when (eq rear-behind ,behind)
                              (line-quad ax ay mx my wood-r wood-g wood-b))
                            (when (eq front-behind ,behind)
                              (line-quad mx my cx cy wood-r wood-g wood-b)
                              (if bearer
                                  (line-quad cx cy bx by gold-r gold-g gold-b)
                                  (line-quad cx cy bx by steel-r steel-g steel-b))
                              (when axe
                                (solid-quad p1x p1y e1x e1y e2x e2y p2x p2y
                                            steel-r steel-g steel-b)
                                (line-quad p3x p3y kx ky steel-r steel-g steel-b))))))
              ;; Mains et perche.
              (macrolet ((upright (forward lean top-height)
                           ;; Perche dressée à droite du soldat, mains à deux hauteurs.
                           `(let* ((forward ,forward) (lean ,lean) (top-height ,top-height)
                                   (q (- 1f0 (/ (if bearer finial pike-head) top-height))))
                              (declare (type single-float forward lean top-height q))
                              (setf pole t)
                              (multiple-value-setq (ax ay) (project forward upright-side 0f0))
                              (multiple-value-setq (bx by)
                                (project (+ forward lean) upright-side top-height))
                              (setf cx (+ ax (* q (- bx ax))) cy (+ ay (* q (- by ay))))
                              (multiple-value-setq (hand1-x hand1-y hand1-depth)
                                (project (+ forward (* lean (/ low-hand top-height)))
                                         upright-side low-hand))
                              (multiple-value-setq (hand2-x hand2-y hand2-depth)
                                (project (+ forward (* lean (/ high-hand top-height)))
                                         upright-side high-hand))
                              (setf mx hand1-x my hand1-y
                                    rear-behind (< hand1-depth 0f0)
                                    front-behind rear-behind))))
                (macrolet ((hold-blade (from to amount length)
                             ;; Main droite et lame entre les poses FROM et TO.
                             `(let* ((from ,from) (to ,to) (amount ,amount) (length ,length))
                                (declare (type (simple-array single-float (6)) from to)
                                         (type single-float amount length))
                                (macrolet ((at (k) `(+ (aref from ,k)
                                                       (* amount (- (aref to ,k) (aref from ,k))))))
                                  (let* ((hf (at 0)) (hr (at 1)) (hh (+ (at 2) bob))
                                         (df (at 3)) (dr (at 4)) (dh (at 5))
                                         (norm (/ length (max 0.001f0 (sqrt (+ (* df df) (* dr dr)
                                                                                (* dh dh)))))))
                                    (declare (type single-float hf hr hh df dr dh norm))
                                    (setf blade t)
                                    (multiple-value-setq (hand2-x hand2-y hand2-depth)
                                      (project hf hr hh))
                                    (setf hilt-x hand2-x hilt-y hand2-y)
                                    (multiple-value-setq (tip-x tip-y)
                                      (project (+ hf (* df norm)) (+ hr (* dr norm))
                                               (+ hh (* dh norm))))
                                    (multiple-value-setq (guard1-x guard1-y)
                                      (project hf (- hr sword-guard) hh))
                                    (multiple-value-setq (guard2-x guard2-y)
                                      (project hf (+ hr sword-guard) hh))))))
                           (strike-blade (guard length)
                             ;; Coup en trois temps après STRIKE-TICK : armer, frapper,
                             ;; revenir. Sinon, en garde (GUARD) ou au repos.
                             `(let* ((age (+ alpha (float (min 1000000 (- tick (aref strike-ticks i)))
                                                          1f0)))
                                     (u (/ age strike-ticks-sword)))
                                (declare (type single-float age u))
                                (cond ((not ,guard) (hold-blade sword-rest sword-rest 0f0 ,length))
                                      ((< u 0.3f0) (hold-blade sword-guard-pose sword-raised
                                                               (/ u 0.3f0) ,length))
                                      ((< u 0.55f0) (hold-blade sword-raised sword-cut
                                                                (/ (- u 0.3f0) 0.25f0) ,length))
                                      ((< u 1f0) (hold-blade sword-cut sword-guard-pose
                                                             (/ (- u 0.55f0) 0.45f0) ,length))
                                      (t (hold-blade sword-guard-pose sword-guard-pose 0f0
                                                     ,length))))))
                (cond (bearer
                       (upright upright-forward pole-lean pole-height))
                      ((and pikes (= weapon 1) (= 1 hand))
                       ;; Piquier à la dague : pique dressée de la main gauche,
                       ;; dague en garde dans la droite.
                       (upright upright-forward pike-lean
                                (sqrt (- (* pike-length pike-length) (* pike-lean pike-lean))))
                       (strike-blade t dagger-length))
                      ((= weapon 2)
                       (strike-blade (and (not stunned) (= 1 (aref regiment-guards regiment-index)))
                                     sword-length)
                       (let ((pose (if (and (not stunned) (= 1 (aref regiment-guards regiment-index)))
                                       shield-guard
                                       shield-rest)))
                         (declare (type (simple-array single-float (6)) pose))
                         (if shield
                             (multiple-value-setq (hand1-x hand1-y hand1-depth)
                               (project (aref pose 0) (aref pose 1) (+ (aref pose 2) bob)))
                             (multiple-value-setq (hand1-x hand1-y hand1-depth)
                               (project (* (- hand-swing) swing) (- hand-side)
                                        (+ hand-height bob))))))
                      ((and (= weapon 5) (zerop hand))
                       ;; Espadon à deux mains : la main gauche sous la droite,
                       ;; sur la poignée, dans le prolongement de la lame.
                       (strike-blade (and (not stunned) (= 1 (aref regiment-guards regiment-index)))
                                     greatsword-length)
                       (let ((k (/ greatsword-grip greatsword-length)))
                         (declare (type single-float k))
                         (setf hand1-x (- hand2-x (* k (- tip-x hand2-x)))
                               hand1-y (- hand2-y (* k (- tip-y hand2-y)))
                               hand1-depth hand2-depth)))
                      ((= weapon 5)
                       ;; Espadonnier à la dague, trop près pour l'espadon.
                       (strike-blade t dagger-length)
                       (multiple-value-setq (hand1-x hand1-y hand1-depth)
                         (project (* (- hand-swing) swing) (- hand-side) (+ hand-height bob))))
                      ((and (= weapon 4) (= 1 hand))
                       ;; Tireur à l'épée, au contact.
                       (strike-blade t sword-length)
                       (multiple-value-setq (hand1-x hand1-y hand1-depth)
                         (project (* (- hand-swing) swing) (- hand-side) (+ hand-height bob))))
                      ((= weapon 4)
                       ;; Arquebuse : sur l'épaule au repos ou en marche, en joue
                       ;; en garde. Après le coup (recul), posée crosse à terre le
                       ;; temps du rechargement, la main droite bourre ; relevée en
                       ;; joue (ou sur l'épaule) quand elle est presque rechargée.
                       (let* ((steady (and (not stunned) (zerop (aref marches i)) (not moving)))
                              ;; En joue : en garde, et dans un rang qui peut tirer.
                              (guard (and (= 1 (aref regiment-guards regiment-index))
                                          (< rank (aref regiment-aim-ranks regiment-index))))
                              (ready-pose (if guard gun-aim gun-rest))
                              (left (float (aref reloads i) 1f0))
                              (age (+ alpha (float (min 1000000 (- tick (aref strike-ticks i))) 1f0)))
                              (from gun-rest) (to gun-rest) (amount 0f0)
                              ;; Part de la pose de rechargement, pour les mains.
                              (load 0f0)
                              (kick 0f0)
                              (depth 0f0))
                         (declare (type (simple-array single-float (6)) ready-pose from to)
                                  (type single-float left age amount load kick depth))
                         (cond ((not steady))
                               ((not (plusp left)) (setf from ready-pose to ready-pose))
                               ((< age gun-hold)
                                (setf from gun-aim to gun-aim
                                      kick (* gun-recoil (max 0f0 (- 1f0 (/ age 6f0))))))
                               ((< age (+ gun-hold gun-lower))
                                (setf from gun-aim to gun-load
                                      amount (/ (- age gun-hold) gun-lower) load amount))
                               ((< left gun-lower)
                                (setf from ready-pose to gun-load
                                      amount (/ left gun-lower) load amount))
                               (t (setf from gun-load to gun-load load 1f0)))
                         (dotimes (k 6)
                           (setf (aref gun-pose k)
                                 (+ (aref from k) (* amount (- (aref to k) (aref from k))))))
                         (when (< age smoke-ticks) (setf shot-age age))
                         (setf pole t)
                         (let ((pose gun-pose)
                               (aimed (and steady (or (plusp load) (eq from gun-aim)))))
                           (declare (type (simple-array single-float (6)) pose))
                           (macrolet ((along (u)
                                        ;; Point de l'arquebuse à la part U depuis la crosse.
                                        `(project (- (+ (aref pose 0) (* ,u (- (aref pose 3) (aref pose 0))))
                                                     kick)
                                                  (+ (aref pose 1) (* ,u (- (aref pose 4) (aref pose 1))))
                                                  (+ (aref pose 2) bob (* ,u kick)
                                                     (* ,u (- (aref pose 5) (aref pose 2)))))))
                             (multiple-value-setq (ax ay depth) (along 0f0))
                             (setf rear-behind (< depth 0f0))
                             ;; Main droite : à la crosse, ou au-dessus de la bouche,
                             ;; la baguette en main, quand l'arme est posée.
                             (multiple-value-setq (hand2-x hand2-y hand2-depth)
                               (along (+ 0.15f0
                                         (* load (+ 0.85f0
                                                    (* gun-ram-stroke
                                                       (- 0.5f0 (* 0.5f0 (cos (* two-pi (/ age gun-ram)))))))))))
                             (setf mx hand2-x my hand2-y)
                             (multiple-value-setq (cx cy) (along gun-stock))
                             (multiple-value-setq (bx by depth) (along 1f0))
                             (setf front-behind (< depth 0f0))
                             (if aimed
                                 (multiple-value-setq (hand1-x hand1-y hand1-depth)
                                   (along (+ 0.5f0 (* 0.1f0 load))))
                                 (multiple-value-setq (hand1-x hand1-y hand1-depth)
                                   (project (* (- hand-swing) swing) (- hand-side)
                                            (+ hand-height bob))))))))
                      ((= weapon 3)
                       ;; Hallebarde : dressée au repos, en garde sous un ordre
                       ;; d'attaque, coup de haut en bas en trois temps.
                       (macrolet ((hold-halberd (from to amount)
                                    `(let* ((from ,from) (to ,to) (amount ,amount))
                                       (declare (type (simple-array single-float (6)) from to)
                                                (type single-float amount))
                                       (macrolet ((at (k) `(+ (aref from ,k)
                                                              (* amount (- (aref to ,k)
                                                                           (aref from ,k))))))
                                         (let* ((hf (at 0)) (hr (at 1)) (hh (+ (at 2) bob))
                                                (angle (at 3))
                                                (df (cos angle)) (dh (sin angle))
                                                ;; Pied de la hampe.
                                                (bf (- hf (* halberd-grip df)))
                                                (bh (- hh (* halberd-grip dh)))
                                                (low (- halberd-length halberd-head))
                                                (high (- halberd-length (* 0.45f0 halberd-head)))
                                                (depth 0f0))
                                           (declare (type single-float hf hr hh angle df dh bf bh
                                                          low high depth))
                                           (macrolet ((along (d &optional (out 0f0))
                                                        ;; Point de la hampe à D du pied, décalé
                                                        ;; de OUT vers l'avant du fer.
                                                        `(project (+ bf (* ,d df) (* ,out dh)) hr
                                                                  (- (+ bh (* ,d dh)) (* ,out df)))))
                                             (setf pole t axe t)
                                             (multiple-value-setq (ax ay depth) (along 0f0))
                                             (setf rear-behind (< depth 0f0))
                                             (multiple-value-setq (hand1-x hand1-y hand1-depth)
                                               (along (- halberd-grip halberd-gap)))
                                             (multiple-value-setq (hand2-x hand2-y hand2-depth)
                                               (along halberd-grip))
                                             (setf mx hand1-x my hand1-y)
                                             (multiple-value-setq (cx cy) (along low))
                                             (multiple-value-setq (bx by depth) (along halberd-length))
                                             (setf front-behind (< depth 0f0))
                                             (multiple-value-setq (p1x p1y) (along high))
                                             (multiple-value-setq (e1x e1y)
                                               (along (+ high 0.04f0) halberd-axe))
                                             (multiple-value-setq (e2x e2y)
                                               (along (- low 0.06f0) halberd-axe))
                                             (multiple-value-setq (p2x p2y) (along low))
                                             (multiple-value-setq (p3x p3y)
                                               (along (* 0.5f0 (+ low high))))
                                             (multiple-value-setq (kx ky)
                                               (along (* 0.5f0 (+ low high))
                                                      (* -0.6f0 halberd-axe)))))))))
                         (let* ((guard (and (not stunned)
                                            (= 1 (aref regiment-guards regiment-index))))
                                (age (+ alpha (float (min 1000000 (- tick (aref strike-ticks i)))
                                                     1f0)))
                                (u (/ age strike-ticks-halberd)))
                           (declare (type single-float age u))
                           (cond ((not guard) (hold-halberd halberd-rest halberd-rest 0f0))
                                 ((< u 0.35f0) (hold-halberd halberd-guard halberd-raised
                                                             (/ u 0.35f0)))
                                 ((< u 0.6f0) (hold-halberd halberd-raised halberd-cut
                                                            (/ (- u 0.35f0) 0.25f0)))
                                 ((< u 1f0) (hold-halberd halberd-cut halberd-guard
                                                          (/ (- u 0.6f0) 0.4f0)))
                                 (t (hold-halberd halberd-guard halberd-guard 0f0))))))
                      ((and pikes (= weapon 1)
                            (< (let ((depth (aref regiment-square-depths regiment-index)))
                                 (if (plusp depth)
                                     (square-edge-depth depth
                                                        (aref regiment-square-files regiment-index)
                                                        (aref soldier-ranks i) (aref soldier-files i))
                                     (aref soldier-ranks i)))
                               (aref lowered-ends regiment-index)))
                       ;; Pique croisée, à hauteur d'épaule selon le rang (en carré,
                       ;; le rang depuis le bord) ; le coup la pousse en avant, les
                       ;; mains en suivent une part.
                       (let* ((rank (let ((depth (aref regiment-square-depths regiment-index)))
                                      (if (plusp depth)
                                          (square-edge-depth depth
                                                             (aref regiment-square-files regiment-index)
                                                             (aref soldier-ranks i)
                                                             (aref soldier-files i))
                                          (aref soldier-ranks i))))
                              (h (+ pike-hand (* pike-rise (float rank 1f0))))
                              (age (+ alpha (float (min 1000000 (- tick (aref strike-ticks i))) 1f0)))
                              (thrust (if (< age thrust-ticks)
                                          (* pike-thrust (sin (* pi-f (/ age thrust-ticks))))
                                          0f0))
                              (grip (* hand-thrust thrust))
                              (butt (- thrust pike-behind))
                              (depth 0f0))
                         (declare (type fixnum rank) (type single-float h age thrust grip butt depth))
                         (setf pole t)
                         (multiple-value-setq (ax ay depth) (project-flat butt pike-side h))
                         (setf rear-behind (< depth 0f0))
                         (multiple-value-setq (mx my) (project-flat thrust pike-side h))
                         (multiple-value-setq (cx cy) (project-flat (+ butt (- pike-length pike-head))
                                                               pike-side h))
                         (multiple-value-setq (bx by depth) (project-flat (+ butt pike-length) pike-side h))
                         (setf front-behind (< depth 0f0))
                         (multiple-value-setq (hand1-x hand1-y hand1-depth)
                           (project-flat (+ grip rear-hand) pike-side h))
                         (multiple-value-setq (hand2-x hand2-y hand2-depth)
                           (project-flat (+ grip front-hand) pike-side h))))
                      ((and pikes (= weapon 1))
                       (upright upright-forward pike-lean
                                (sqrt (- (* pike-length pike-length) (* pike-lean pike-lean)))))
                      ((and (= weapon 6) (zerop hand)
                            (not stunned) (= 1 (aref regiment-guards regiment-index)))
                       ;; Lance couchée sous le bras droit ; le coup la pousse en
                       ;; avant, la main avec. La gauche tient les rênes.
                       (let* ((length (the single-float *lance-length*))
                              (behind (the single-float *lance-behind*))
                              (side (the single-float *lance-side*))
                              (h (+ (the single-float *lance-height*) bob))
                              (age (+ alpha (float (min 1000000 (- tick (aref strike-ticks i))) 1f0)))
                              (thrust (if (< age thrust-ticks)
                                          (* pike-thrust (sin (* pi-f (/ age thrust-ticks))))
                                          0f0))
                              (butt (- thrust behind))
                              (depth 0f0))
                         (declare (type single-float length behind side h age thrust butt depth))
                         (setf pole t)
                         (multiple-value-setq (ax ay depth) (project-flat butt side h))
                         (setf rear-behind (< depth 0f0))
                         (multiple-value-setq (mx my) (project-flat thrust side h))
                         (multiple-value-setq (cx cy) (project-flat (+ butt (- length pike-head)) side h))
                         (multiple-value-setq (bx by depth) (project-flat (+ butt length) side h))
                         (setf front-behind (< depth 0f0))
                         (multiple-value-setq (hand2-x hand2-y hand2-depth)
                           (project-flat thrust side h))
                         (multiple-value-setq (hand1-x hand1-y hand1-depth)
                           (project 0.3f0 -0.1f0 (+ hand-height bob)))))
                      ((and (= weapon 6) (zerop hand))
                       ;; Lance dressée au repos.
                       (let ((length (the single-float *lance-length*)))
                         (declare (type single-float length))
                         (upright upright-forward pike-lean
                                  (sqrt (- (* length length) (* pike-lean pike-lean))))))
                      ((= weapon 6)
                       ;; Lancier à l'épée, trop près pour la lance.
                       (strike-blade t sword-length)
                       (multiple-value-setq (hand1-x hand1-y hand1-depth)
                         (project 0.3f0 -0.1f0 (+ hand-height bob))))
                      (t
                       (multiple-value-setq (hand1-x hand1-y hand1-depth)
                         (project (* (- hand-swing) swing) (- hand-side) (+ hand-height bob)))
                       (multiple-value-setq (hand2-x hand2-y hand2-depth)
                         (project (* hand-swing swing) hand-side (+ hand-height bob))))))
              (when mounted
                  ;; Cheval : jambes, pied du cavalier du côté caché, corps du
                  ;; cheval et son tapis teint, puis l'autre pied.
                  (let* ((gait (* two-pi (+ (* horse-gait walk-cycles)
                                            (* 0.375f0 (float (logand i 7) 1f0)))))
                         (gait-swing (if moving (sin gait) 0f0))
                         (gait-lift (if moving (cos gait) 0f0))
                         (horse-up (if moving (* horse-bob (abs gait-lift)) 0f0)))
                    (declare (type single-float gait gait-swing gait-lift horse-up))
                    (macrolet ((ground (f r h)
                                 ;; Comme PROJECT, depuis le sol sous le cheval.
                                 `(let ((ground-x (- (* ,f c) (* ,r s)))
                                        (ground-y (+ (* ,f s) (* ,r c))))
                                    (values (+ sx (* zoom ground-x))
                                            (- (+ ground-sy (* zoom squash ground-y)) (* zoom ,h))
                                            ground-y)))
                               (thick (x0 y0 x1 y1 half red green blue)
                                 `(let* ((ex (- ,x1 ,x0)) (ey (- ,y1 ,y0))
                                         (length (sqrt (+ (* ex ex) (* ey ey))))
                                         (w (* zoom ,half))
                                         (nx (if (plusp length) (* w (/ (- ey) length)) 0f0))
                                         (ny (if (plusp length) (* w (/ ex length)) 0f0)))
                                    (declare (type single-float ex ey length w nx ny))
                                    (solid-quad (- ,x0 nx) (- ,y0 ny) (+ ,x0 nx) (+ ,y0 ny)
                                                (+ ,x1 nx) (+ ,y1 ny) (- ,x1 nx) (- ,y1 ny)
                                                ,red ,green ,blue)))
                               (leg (forward side sign)
                                 ;; Jambe à l'avance FORWARD, du côté SIDE ; SIGN
                                 ;; choisit la diagonale.
                                 `(let* ((step (* ,sign horse-stride gait-swing))
                                         (up (* horse-lift (max 0f0 (* ,sign gait-lift)))))
                                    (declare (type single-float step up))
                                    (multiple-value-bind (hx hy)
                                        (ground ,forward ,side (+ horse-hip-height horse-up))
                                      (declare (type single-float hx hy))
                                      (multiple-value-bind (kx ky)
                                          (ground (+ ,forward (* 0.5f0 step)) ,side
                                                  (+ horse-knee-height up))
                                        (declare (type single-float kx ky))
                                        (multiple-value-bind (fx fy)
                                            (ground (+ ,forward step) ,side up)
                                          (declare (type single-float fx fy))
                                          (thick hx hy kx ky horse-leg-half leg-r leg-g leg-b)
                                          (thick kx ky fx fy (* 0.75f0 horse-leg-half)
                                                 shank-r shank-g shank-b)))))))
                      (leg horse-hip-forward (- horse-hip-side) 1f0)
                      (leg horse-hip-forward horse-hip-side -1f0)
                      (leg (- horse-hip-forward) (- horse-hip-side) -1f0)
                      (leg (- horse-hip-forward) horse-hip-side 1f0)
                      (multiple-value-bind (left-x left-y left-depth)
                          (project 0.05f0 (- rider-foot-side) (+ foot-height rider-foot-height bob))
                        (declare (type single-float left-x left-y left-depth))
                        (multiple-value-bind (right-x right-y right-depth)
                            (project 0.05f0 rider-foot-side (+ foot-height rider-foot-height bob))
                          (declare (type single-float right-x right-y right-depth))
                          (if (< left-depth right-depth)
                              (part-quad foot-row 0 foot-w foot-h left-x left-y nil 255 255 255)
                              (part-quad foot-row 0 foot-w foot-h right-x right-y nil 255 255 255))
                          (multiple-value-bind (hx hy) (ground 0f0 0f0 (+ horse-anchor horse-up))
                            (declare (type single-float hx hy))
                            (part-quad horse-row frame horse-w horse-h hx hy mirror 255 255 255)
                            (part-quad (1+ horse-row) frame horse-w horse-h hx hy mirror
                                       team-r team-g team-b))
                          (if (< left-depth right-depth)
                              (part-quad foot-row 0 foot-w foot-h right-x right-y nil 255 255 255)
                              (part-quad foot-row 0 foot-w foot-h left-x left-y nil 255 255 255)))))))
              ;; Pieds, le plus éloigné d'abord.
              (unless mounted
                (multiple-value-bind (left-x left-y left-depth)
                    (project (* stride swing) (- foot-side)
                             (+ foot-height (* foot-lift (max 0f0 lift))))
                  (declare (type single-float left-x left-y left-depth))
                  (multiple-value-bind (right-x right-y right-depth)
                      (project (* (- stride) swing) foot-side
                               (+ foot-height (* foot-lift (max 0f0 (- lift)))))
                    (declare (type single-float right-x right-y right-depth))
                    (if (< left-depth right-depth)
                        (progn (part-quad foot-row 0 foot-w foot-h left-x left-y nil 255 255 255)
                               (part-quad foot-row 0 foot-w foot-h right-x right-y nil 255 255 255))
                        (progn (part-quad foot-row 0 foot-w foot-h right-x right-y nil 255 255 255)
                               (part-quad foot-row 0 foot-w foot-h left-x left-y nil 255 255 255))))))
              ;; Derrière le corps.
              (pole-part t)
              (blade-part t)
              (when (< hand1-depth 0f0) (hand hand1-x hand1-y))
              (when (< hand2-depth 0f0) (hand hand2-x hand2-y))
              (shield-part t)
              ;; Corps et son masque, puis la tête.
              (let ((body-y (- sy (* zoom (+ body-height bob))))
                    (head-y (- sy (* zoom (+ head-height bob)))))
                (declare (type single-float body-y head-y))
                (part-quad body-row frame body-w body-h sx body-y mirror 255 255 255)
                (part-quad (1+ body-row) frame body-w body-h sx body-y mirror team-r team-g team-b)
                (part-quad head-row frame head-w head-h sx head-y mirror 255 255 255))
              ;; Devant le corps.
              (pole-part nil)
              (blade-part nil)
              (when (>= hand1-depth 0f0) (hand hand1-x hand1-y))
              (when (>= hand2-depth 0f0) (hand hand2-x hand2-y))
              (shield-part nil)
              ;; Coup de feu : éclair à la bouche du canon, puis fumée.
              (gun-shot-quads))))))))
    (rlgl:end)
    (rlgl:set-texture 0)))

;;; Morts : chaque mort du journal (deaths.lisp) bascule vers l'arrière autour
;;; de ses pieds en *DEATH-FALL-SECONDS*, puis reste couché, assombri. Son corps
;;; et sa tête tournent d'un quart de tour à l'écran ; ses mains tombent en
;;; s'écartant ; sa pique s'abat au sol. Les morts se dessinent avant les
;;; vivants, qui passent par-dessus. Les écarts (direction de chute, mains,
;;; pique) viennent d'un hachage du numéro du mort : le dessin ne tire rien au
;;; hasard et ne touche pas au générateur de la bataille.

(defparameter *death-fall-seconds* 0.45f0 "Durée de la chute d'un mort, en secondes.")
(defparameter *death-fall-spread* 0.6f0
  "Écart de la direction de chute autour de l'arrière du soldat, en radians.")
(defparameter *corpse-shade* 165 "Luminosité d'un mort couché, sur 255.")
(defparameter *corpse-height* 0.1f0
  "Hauteur du corps et de la tête d'un mort couché, en mètres.")
(defparameter *corpse-hand-drop* 0.04f0 "Hauteur des mains d'un mort, en mètres.")
(defparameter *corpse-hand-scatter* 0.3f0
  "Les mains d'un mort roulent jusqu'à cette distance, en mètres.")

(declaim (inline death-jitter))
(defun death-jitter (serial salt)
  "Nombre dans [0, 1) tiré du numéro SERIAL d'un mort et de SALT, toujours le même."
  (declare (type fixnum serial salt) (optimize (speed 3) (safety 0)))
  (let* ((x (logand (+ (* (logand serial #xfffff) 7919) (* salt 104729)) #xfffff))
         (h (logand (* x 2654435761) #xffffffff)))
    (declare (type (unsigned-byte 20) x) (type (unsigned-byte 32) h))
    (/ (float (ldb (byte 16 16) h) 1f0) 65536f0)))

(defun draw-corpses (battle alpha camera atlas)
  (multiple-value-bind (body-row body-frames body-w body-h) (atlas-overlay atlas :part-body)
    (declare (ignore body-frames))
    (multiple-value-bind (head-row head-frames head-w head-h) (atlas-overlay atlas :part-head)
      (declare (ignore head-frames))
      (multiple-value-bind (hand-row hand-frames hand-w hand-h) (atlas-overlay atlas :part-hand)
        (declare (ignore hand-frames))
        (multiple-value-bind (foot-row foot-frames foot-w foot-h) (atlas-overlay atlas :part-foot)
          (declare (ignore foot-frames))
          (multiple-value-bind (solid-row) (atlas-overlay atlas :solid)
            (multiple-value-bind (shield-row shield-frames shield-w shield-h)
                (atlas-overlay atlas :part-shield)
              (declare (ignore shield-frames))
              (multiple-value-bind (horse-row horse-frames horse-w horse-h)
                  (atlas-overlay atlas :part-horse)
                (declare (ignore horse-frames))
                (when (and body-row head-row hand-row foot-row solid-row shield-row horse-row)
                  (update-bearers battle)
                  (draw-corpses-batch battle alpha camera atlas
                                      body-row (float body-w 1f0) (float body-h 1f0)
                                      head-row (float head-w 1f0) (float head-h 1f0)
                                      hand-row (float hand-w 1f0) (float hand-h 1f0)
                                      foot-row (float foot-w 1f0) (float foot-h 1f0)
                                      solid-row
                                      shield-row (float shield-w 1f0) (float shield-h 1f0)
                                      horse-row (float horse-w 1f0) (float horse-h 1f0)))))))))))

(defun draw-corpses-batch (battle alpha camera atlas
                           body-row body-w body-h head-row head-w head-h
                           hand-row hand-w hand-h foot-row foot-w foot-h solid-row
                           shield-row shield-w shield-h horse-row horse-w horse-h)
  "Dessine les morts. Les tampons par régiment (*REGIMENT-WEAPONS*,
*REGIMENT-SHIELDS*) doivent être à jour : voir UPDATE-BEARERS."
  (declare (optimize (speed 3) (safety 1))
           (type single-float alpha body-w body-h head-w head-h hand-w hand-h foot-w foot-h
                 shield-w shield-h horse-w horse-h)
           (type fixnum body-row head-row hand-row foot-row solid-row shield-row horse-row))
  (let* ((log (battle-deaths battle))
         (regiment-mounts *regiment-mounts*)
         (horse-anchor (the single-float *horse-anchor*))
         (horse-lying (the single-float *horse-lying-height*))
         (horse-hip (the single-float *horse-hip-forward*))
         (horse-leg-half (* 0.5f0 (the single-float *horse-leg-width*)))
         (horse-leg-color *horse-leg-color*) (horse-shank-color *horse-shank-color*)
         (total (death-count log))
         (capacity (death-log-capacity log))
         (n (min total capacity))
         (oldest (if (> total capacity) (mod total capacity) 0))
         (xs (death-x log)) (ys (death-y log)) (facings (death-facing log))
         (sides (death-side log)) (ticks (death-tick log)) (ranks (death-rank log))
         (death-regiments (death-regiment log))
         (regiment-weapons *regiment-weapons*)
         (regiment-shields *regiment-shields*)
         (known-regiments (length (battle-regiments battle)))
         (sword-length (the single-float *sword-length*))
         (sword-guard (the single-float *sword-guard*))
         (brass *sword-guard-color*)
         (now (+ (float (the fixnum (battle-tick-count battle)) 1f0) alpha))
         (fall-ticks (* (the single-float *death-fall-seconds*) (float +ticks-per-second+ 1f0)))
         (atlas-w (float (the fixnum (atlas-width atlas)) 1f0))
         (atlas-h (float (the fixnum (atlas-height atlas)) 1f0))
         (cell (float (the fixnum (atlas-cell atlas)) 1f0))
         (cell-u (/ cell atlas-w)) (cell-v (/ cell atlas-h))
         (texel-u (/ 1f0 atlas-w)) (texel-v (/ 1f0 atlas-h))
         (solid-u (/ 2f0 atlas-w))
         (solid-v (/ (+ 2f0 (* cell (float solid-row 1f0))) atlas-h))
         (zoom (camera-zoom camera))
         (scale (the single-float (camera-sprite-scale camera)))
         (width (float (the fixnum *window-width*) 1f0))
         (height (float (the fixnum *window-height*) 1f0))
         (origin-x (- (* 0.5f0 width) (* zoom (the single-float (camera-x camera)))))
         (origin-y (- (* 0.5f0 height) (* zoom (the single-float (camera-y camera)))))
         (margin (* zoom (the single-float *part-cull-margin*)))
         (strips *direction-strips*)
         (mirrored *direction-mirrored*)
         (eighth (/ (float pi 1f0) 4f0))
         (pi-f (float pi 1f0))
         (half-pi (* 0.5f0 (float pi 1f0)))
         (spread (the single-float *death-fall-spread*))
         (squash (the single-float *part-depth-squash*))
         (corpse-shade (the fixnum *corpse-shade*))
         (lying (the single-float *corpse-height*))
         (hand-drop (the single-float *corpse-hand-drop*))
         (hand-scatter (the single-float *corpse-hand-scatter*))
         (body-height (the single-float *part-body-height*))
         (head-height (the single-float *part-head-height*))
         (foot-height (the single-float *part-foot-height*))
         (foot-side (the single-float *part-foot-side*))
         (hand-height (the single-float *part-hand-height*))
         (hand-side (the single-float *part-hand-side*))
         (pikes (and *draw-pikes* t))
         (lowered-ranks (the fixnum *pike-lowered-ranks*))
         (pike-length (the single-float *pike-length*))
         (pike-head (the single-float *pike-head*))
         (pike-hand (the single-float *pike-hand-height*))
         (pike-rise (the single-float *pike-rank-rise*))
         (pike-behind (the single-float *pike-behind*))
         (pike-side (the single-float *part-pike-side*))
         (upright-side (the single-float *part-upright-side*))
         ;; Pique dressée : inclinaison de départ, depuis la verticale.
         (upright-tilt (asin (min 1f0 (/ (the single-float *pike-lean*) pike-length))))
         (head-fraction (- 1f0 (/ pike-head pike-length)))
         (halberd-length (the single-float *halberd-length*))
         (halberd-head (the single-float *halberd-head*))
         (half-line (* 0.5f0 scale (the single-float *pike-width*)))
         (wood *pike-wood*) (steel *pike-steel*)
         (piquier (atlas-sheet atlas :piquier))
         (voxel-on (and piquier *voxel-soldiers* t))
         (vx-frames (if piquier (voxel-sheet-frames piquier) (make-array 0 :element-type 'fixnum)))
         (vx-rows (if piquier (voxel-sheet-rows piquier) 16))
         (vx-anchor-x (if piquier (voxel-sheet-anchor-x piquier) 0))
         (vx-anchor-y (if piquier (voxel-sheet-anchor-y piquier) 0))
         (vx-mask-dy (if piquier (voxel-sheet-mask-dy piquier) 0))
         ;; Ticks par image de planche.
         (vx-ticks (/ (float +ticks-per-second+ 1f0) (the single-float *voxel-frames-per-second*)))
         (vx-first (if piquier (aref (voxel-sheet-clips piquier) (* 2 +clip-mort+)) 0))
         (vx-count (if piquier (aref (voxel-sheet-clips piquier) (1+ (* 2 +clip-mort+))) 0))
         ;; Arquebusier : sa planche, ou les morceaux sans elle.
         (arquebusier (and *voxel-soldiers* (atlas-sheet atlas :arquebusier)))
         (aq-frames (if arquebusier (voxel-sheet-frames arquebusier) vx-frames))
         (aq-rows (if arquebusier (voxel-sheet-rows arquebusier) vx-rows))
         (aq-anchor-x (if arquebusier (voxel-sheet-anchor-x arquebusier) 0))
         (aq-anchor-y (if arquebusier (voxel-sheet-anchor-y arquebusier) 0))
         (aq-mask-dy (if arquebusier (voxel-sheet-mask-dy arquebusier) 0))
         (aq-first (if arquebusier (aref (voxel-sheet-clips arquebusier) (* 2 +clip-mort+)) 0))
         (aq-count (if arquebusier (aref (voxel-sheet-clips arquebusier) (1+ (* 2 +clip-mort+))) 0)))
    (declare (type (simple-array fixnum (*)) vx-frames aq-frames)
             (type fixnum vx-rows vx-anchor-x vx-anchor-y vx-mask-dy vx-first vx-count)
             (type fixnum aq-rows aq-anchor-x aq-anchor-y aq-mask-dy aq-first aq-count)
             (type single-float vx-ticks))
    (declare (type fixnum total capacity n oldest corpse-shade lowered-ranks)
             (type float-array xs ys facings)
             (type fixnum-array sides ticks ranks death-regiments regiment-weapons regiment-shields
                   regiment-mounts)
             (type single-float horse-anchor horse-lying horse-hip horse-leg-half)
             (type fixnum known-regiments)
             (type single-float sword-length sword-guard)
             (type simple-vector strips mirrored)
             (type single-float now fall-ticks cell cell-u cell-v texel-u texel-v solid-u solid-v
                   zoom scale width height origin-x origin-y margin eighth pi-f half-pi spread squash
                   lying hand-drop hand-scatter body-height head-height foot-height foot-side
                   hand-height hand-side pike-length pike-head pike-hand pike-rise pike-behind
                   pike-side upright-side upright-tilt head-fraction half-line))
    (when (plusp n)
      (rlgl:set-texture (raylib:texture-id (atlas-texture atlas)))
      (rlgl:begin 7)                    ; RL_QUADS
      (dotimes (k n)
        (let* ((slot (mod (+ oldest k) capacity))
               (serial (+ (- total n) k))
               (sx (+ origin-x (* zoom (aref xs slot))))
               (sy (+ origin-y (* zoom (aref ys slot)))))
          (declare (type fixnum slot serial) (type single-float sx sy))
          (when (and (< (- margin) sx (+ width margin)) (< (- margin) sy (+ height margin)))
            (let* ((facing (aref facings slot))
                   (c (cos facing)) (s (sin facing))
                   (direction (mod (the fixnum (round facing eighth)) 8))
                   (frame (the fixnum (svref strips direction)))
                   (mirror (eql 1 (svref mirrored direction)))
                   (progress (max 0f0 (min 1f0 (/ (- now (float (aref ticks slot) 1f0)) fall-ticks))))
                   ;; Chute accélérée : l'angle depuis la verticale va de 0 à un quart de tour.
                   (fall (* progress progress))
                   (tilt (* fall half-pi))
                   ;; Couché : un quart de tour exact, sans trigonométrie.
                   (settled (>= progress 1f0))
                   (sin-tilt (if settled 1f0 (sin tilt)))
                   (cos-tilt (if settled 0f0 (cos tilt)))
                   (fall-angle (+ facing pi-f (* spread (- (* 2f0 (death-jitter serial 1)) 1f0))))
                   (gdx (cos fall-angle)) (gdy (sin fall-angle))
                   ;; À l'écran, le corps tourne vers le côté où il tombe.
                   (turn (if (>= gdx 0f0) tilt (- tilt)))
                   (turn-cos (if settled 0f0 (cos turn)))
                   (turn-sin (cond ((not settled) (sin turn)) ((>= gdx 0f0) 1f0) (t -1f0)))
                   (light (the fixnum (round (- 255f0 (* (float (- 255 corpse-shade) 1f0) progress)))))
                   (color (side-color (aref sides slot)))
                   (team-r (floor (* (the fixnum (first color)) light) 255))
                   (team-g (floor (* (the fixnum (second color)) light) 255))
                   (team-b (floor (* (the fixnum (third color)) light) 255))
                   (regiment (aref death-regiments slot))
                   (weapon (if (< regiment known-regiments) (aref regiment-weapons regiment) 0))
                   (shield (and (< regiment known-regiments)
                                (= 1 (aref regiment-shields regiment)))))
              (declare (type single-float facing c s progress fall tilt sin-tilt cos-tilt
                             fall-angle gdx gdy turn turn-cos turn-sin)
                       (type fixnum direction frame light team-r team-g team-b regiment weapon))
              (if (and (not (= 1 (aref regiment-mounts regiment)))
                       (or (and voxel-on (= weapon 1) (plusp vx-count))
                           (and (= weapon 4) (plusp aq-count))))
                  ;; Piquier ou arquebusier de voxelite : le clip mort, puis sa
                  ;; dernière image.
                  (let* ((gun (= weapon 4))
                         (frame (min (1- (if gun aq-count vx-count))
                                     (the fixnum (floor (/ (- now (float (aref ticks slot) 1f0)) vx-ticks))))))
                    (declare (type fixnum frame))
                    (if gun
                        (let ((base (* 6 (+ (* (+ aq-first frame) aq-rows) (voxel-row facing)))))
                          (declare (type fixnum base))
                          (voxel-quad aq-frames base aq-anchor-x aq-anchor-y aq-mask-dy sx sy light
                                      team-r team-g team-b))
                        (let ((base (* 6 (+ (* (+ vx-first frame) vx-rows) (voxel-row facing)))))
                          (declare (type fixnum base))
                          (voxel-quad vx-frames base vx-anchor-x vx-anchor-y vx-mask-dy sx sy light
                                      team-r team-g team-b))))
              (macrolet ((ground (wx wy h)
                           ;; Écran d'un point décalé de WX, WY au sol et à la hauteur H,
                           ;; profondeur écrasée comme pour les vivants.
                           `(values (+ sx (* zoom ,wx)) (- (+ sy (* zoom squash ,wy)) (* zoom ,h))))
                         (ground-flat (wx wy h)
                           ;; Avec toute la profondeur : la pique.
                           `(values (+ sx (* zoom ,wx)) (- (+ sy (* zoom ,wy)) (* zoom ,h))))
                         (axis (h)
                           ;; Point du corps à la hauteur H debout, basculé.
                           `(ground (* gdx ,h sin-tilt) (* gdy ,h sin-tilt)
                                    (+ (* ,h cos-tilt) (* lying sin-tilt)))))
                ;; Cheval du cavalier : il s'affaisse sur le flanc, de profil,
                ;; le long de son orientation, jambes allongées ; le cavalier
                ;; tombe par-dessus.
                (when (and (< regiment known-regiments) (= 1 (aref regiment-mounts regiment)))
                  (let* ((ex c) (ey (* squash s))
                         (norm (max 1f-3 (sqrt (+ (* ex ex) (* ey ey)))))
                         ;; Tête vers l'orientation : image de profil, retournée
                         ;; vers l'ouest, jamais à l'envers.
                         (flip (minusp c))
                         (ca0 (if flip (- (/ ex norm)) (/ ex norm)))
                         (sa0 (if flip (- (/ ey norm)) (/ ey norm)))
                         ;; Il bascule, jusqu'à presque se retourner : dos au sol,
                         ;; jambes en l'air, de biais d'un côté ou de l'autre.
                         (roll (* fall (- pi-f (the single-float *horse-dead-tilt*))
                                  (if (< (death-jitter serial 7) 0.5f0) 1f0 -1f0)))
                         (roll-cos (cos roll)) (roll-sin (sin roll))
                         (ca (- (* ca0 roll-cos) (* sa0 roll-sin)))
                         (sa (+ (* sa0 roll-cos) (* ca0 roll-sin)))
                         (hx sx)
                         (hy (- sy (* zoom (+ horse-anchor (* fall (- horse-lying horse-anchor))))))
                         (leg-length (* zoom (- 1.0f0 (* 0.25f0 fall))))
                         (hip-down (* zoom 0.2f0))
                         (hip-along (* zoom horse-hip))
                         (splay (* zoom 0.15f0 fall))
                         (legs-r (floor (* (the fixnum (first horse-leg-color)) light) 255))
                         (legs-g (floor (* (the fixnum (second horse-leg-color)) light) 255))
                         (legs-b (floor (* (the fixnum (third horse-leg-color)) light) 255))
                         (shank-r (floor (* (the fixnum (first horse-shank-color)) light) 255))
                         (shank-g (floor (* (the fixnum (second horse-shank-color)) light) 255))
                         (shank-b (floor (* (the fixnum (third horse-shank-color)) light) 255)))
                    (declare (type single-float ex ey norm ca0 sa0 roll roll-cos roll-sin ca sa hx hy leg-length hip-down
                                   hip-along splay)
                             (type fixnum legs-r legs-g legs-b shank-r shank-g shank-b))
                    (macrolet ((local (along down)
                                 ;; Point du repère de l'image tournée : le long du
                                 ;; corps (vers la tête), et vers son ventre.
                                 `(values (+ hx (- (* ,along ca) (* ,down sa)))
                                          (+ hy (+ (* ,along sa) (* ,down ca)))))
                               (leg (along spread)
                                 `(multiple-value-bind (x0 y0) (local ,along hip-down)
                                    (multiple-value-bind (x1 y1)
                                        (local (+ ,along (* 0.5f0 ,spread)) (+ hip-down (* 0.5f0 leg-length)))
                                      (multiple-value-bind (x2 y2)
                                          (local (+ ,along ,spread) (+ hip-down leg-length))
                                        (let ((w (* zoom horse-leg-half)))
                                          (macrolet ((thick (ax ay bx by width r g b)
                                                       `(let* ((ex (- ,bx ,ax)) (ey (- ,by ,ay))
                                                               (len (max 1f-3 (sqrt (+ (* ex ex) (* ey ey)))))
                                                               (nx (* ,width (/ (- ey) len)))
                                                               (ny (* ,width (/ ex len))))
                                                          (solid-quad (- ,ax nx) (- ,ay ny) (+ ,ax nx) (+ ,ay ny)
                                                                      (+ ,bx nx) (+ ,by ny) (- ,bx nx) (- ,by ny)
                                                                      ,r ,g ,b))))
                                            (thick x0 y0 x1 y1 w legs-r legs-g legs-b)
                                            (thick x1 y1 x2 y2 (* 0.75f0 w) shank-r shank-g shank-b))))))))
                      (leg hip-along splay)
                      (leg (- hip-along (* zoom 0.12f0)) (* 1.5f0 splay))
                      (leg (- hip-along) (- splay))
                      (leg (+ (- hip-along) (* zoom 0.12f0)) (* -1.5f0 splay)))
                    (turned-part-quad horse-row 0 horse-w horse-h hx hy flip ca sa light light light)
                    (turned-part-quad (1+ horse-row) 0 horse-w horse-h hx hy flip ca sa
                                      team-r team-g team-b)))
                ;; Pique : elle s'abat vers l'avant si elle était croisée, sinon
                ;; du côté où tombe le soldat.
                (when (or (and pikes (or (= weapon 1) (= weapon 3))) (= weapon 6))
                  (let* ((rank (aref ranks slot))
                         (lowered (and (= weapon 1) (< rank lowered-ranks)))
                         ;; Pique, ou hallebarde et lance, plus courtes.
                         (pike-length (case weapon
                                        (3 halberd-length)
                                        (6 (the single-float *lance-length*))
                                        (t pike-length)))
                         (head-fraction (case weapon
                                          (3 (- 1f0 (/ halberd-head halberd-length)))
                                          (6 (- 1f0 (/ pike-head (the single-float *lance-length*))))
                                          (t head-fraction)))
                         (angle (if lowered
                                    (+ facing (* 0.3f0 (- (* 2f0 (death-jitter serial 2)) 1f0)))
                                    (+ fall-angle (* 0.4f0 (- (* 2f0 (death-jitter serial 2)) 1f0)))))
                         (pdx (cos angle)) (pdy (sin angle))
                         (side (if lowered pike-side upright-side))
                         ;; Pied de la pique, au sol, à droite du soldat.
                         (base-x (- (* side s))) (base-y (* side c))
                         (ax 0f0) (ay 0f0) (bx 0f0) (by 0f0))
                    (declare (type fixnum rank)
                             (type single-float angle pdx pdy side base-x base-y ax ay bx by))
                    (if lowered
                        (let ((h (* (+ pike-hand (* pike-rise (float (min rank lowered-ranks) 1f0)))
                                    (- 1f0 fall))))
                          (declare (type single-float h))
                          (multiple-value-setq (ax ay)
                            (ground-flat (- base-x (* pdx pike-behind)) (- base-y (* pdy pike-behind)) h))
                          (multiple-value-setq (bx by)
                            (ground-flat (+ base-x (* pdx (- pike-length pike-behind)))
                                    (+ base-y (* pdy (- pike-length pike-behind))) h)))
                        (let* ((lean (+ upright-tilt (* fall (- half-pi upright-tilt))))
                               (reach (if settled pike-length (* pike-length (sin lean))))
                               (rise (if settled 0f0 (* pike-length (cos lean)))))
                          (declare (type single-float lean reach rise))
                          (multiple-value-setq (ax ay) (ground base-x base-y 0f0))
                          (multiple-value-setq (bx by)
                            (ground (+ base-x (* pdx reach)) (+ base-y (* pdy reach)) rise))))
                    (let ((cx (+ ax (* head-fraction (- bx ax))))
                          (cy (+ ay (* head-fraction (- by ay)))))
                      (declare (type single-float cx cy))
                      (line-quad ax ay cx cy
                                 (floor (* (the fixnum (first wood)) light) 255)
                                 (floor (* (the fixnum (second wood)) light) 255)
                                 (floor (* (the fixnum (third wood)) light) 255))
                      (line-quad cx cy bx by
                                 (floor (* (the fixnum (first steel)) light) 255)
                                 (floor (* (the fixnum (second steel)) light) 255)
                                 (floor (* (the fixnum (third steel)) light) 255)))))
                ;; Pieds, restés en place.
                (multiple-value-bind (x y) (ground (* foot-side s) (- (* foot-side c)) foot-height)
                  (declare (type single-float x y))
                  (part-quad foot-row 0 foot-w foot-h x y nil light light light))
                (multiple-value-bind (x y) (ground (- (* foot-side s)) (* foot-side c) foot-height)
                  (declare (type single-float x y))
                  (part-quad foot-row 0 foot-w foot-h x y nil light light light))
                ;; Mains : elles tombent et roulent un peu, chacune de son côté.
                ;; L'épée tombe avec la main droite, la rondache avec la gauche.
                (macrolet ((dropped-hand (sign salt)
                             `(let* ((roll (* hand-scatter (death-jitter serial ,salt)))
                                     (start-x (- (* ,sign hand-side s)))
                                     (start-y (* ,sign hand-side c))
                                     (wx (+ start-x (* progress (+ (* start-x roll) (* gdx roll)))))
                                     (wy (+ start-y (* progress (+ (* start-y roll) (* gdy roll)))))
                                     (h (+ (* hand-height (- 1f0 fall)) (* hand-drop fall))))
                                (declare (type single-float roll start-x start-y wx wy h))
                                (values wx wy h))))
                  (multiple-value-bind (wx wy h) (dropped-hand 1f0 4)
                    (declare (type single-float wx wy h))
                    (when (or (= weapon 2) (= weapon 5))
                      (let* ((angle (+ facing (* 1.2f0 (- (* 2f0 (death-jitter serial 5)) 1f0))))
                             (bdx (cos angle)) (bdy (sin angle))
                             (sword-length (if (= weapon 5)
                                               (the single-float *greatsword-length*)
                                               sword-length)))
                        (declare (type single-float angle bdx bdy sword-length))
                        (multiple-value-bind (hx hy) (ground wx wy h)
                          (declare (type single-float hx hy))
                          (multiple-value-bind (tx ty)
                              (ground (+ wx (* bdx sword-length)) (+ wy (* bdy sword-length)) h)
                            (declare (type single-float tx ty))
                            (line-quad hx hy tx ty
                                       (floor (* (the fixnum (first steel)) light) 255)
                                       (floor (* (the fixnum (second steel)) light) 255)
                                       (floor (* (the fixnum (third steel)) light) 255)))
                          (multiple-value-bind (g1x g1y)
                              (ground (- wx (* bdy sword-guard)) (+ wy (* bdx sword-guard)) h)
                            (declare (type single-float g1x g1y))
                            (multiple-value-bind (g2x g2y)
                                (ground (+ wx (* bdy sword-guard)) (- wy (* bdx sword-guard)) h)
                              (declare (type single-float g2x g2y))
                              (line-quad g1x g1y g2x g2y
                                         (floor (* (the fixnum (first brass)) light) 255)
                                         (floor (* (the fixnum (second brass)) light) 255)
                                         (floor (* (the fixnum (third brass)) light) 255)))))))
                    (multiple-value-bind (x y) (ground wx wy h)
                      (declare (type single-float x y))
                      (part-quad hand-row 0 hand-w hand-h x y nil light light light)))
                  (multiple-value-bind (wx wy h) (dropped-hand -1f0 3)
                    (declare (type single-float wx wy h))
                    (multiple-value-bind (x y) (ground wx wy h)
                      (declare (type single-float x y))
                      (part-quad hand-row 0 hand-w hand-h x y nil light light light)
                      (when shield
                        ;; À plat au sol : de face ou de dos, au hasard.
                        (let ((shield-frame (if (< (death-jitter serial 6) 0.5f0) 0 2)))
                          (declare (type fixnum shield-frame))
                          (part-quad shield-row shield-frame shield-w shield-h x y nil
                                     light light light)
                          (part-quad (1+ shield-row) shield-frame shield-w shield-h x y nil
                                     team-r team-g team-b))))))
                ;; Corps, son masque, puis la tête.
                (multiple-value-bind (x y) (axis body-height)
                  (declare (type single-float x y))
                  (turned-part-quad body-row frame body-w body-h x y mirror turn-cos turn-sin
                                    light light light)
                  (turned-part-quad (1+ body-row) frame body-w body-h x y mirror turn-cos turn-sin
                                    team-r team-g team-b))
                (multiple-value-bind (x y) (axis head-height)
                  (declare (type single-float x y))
                  (turned-part-quad head-row frame head-w head-h x y mirror turn-cos turn-sin
                                    light light light))))))))
      (rlgl:end)
      (rlgl:set-texture 0))))
