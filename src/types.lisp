(in-package #:orfeus)

;;; Core data definitions, kept ahead of everything that reads them.
;;;
;;; The pipeline stage tables, the settings structure, and the graph structures
;;; live here rather than beside the code that operates on them, because
;;; native.lisp serializes graphs and settings and is compiled first. Defining
;;; them later left SBCL unable to inline the graph accessors and warning about
;;; an undefined stage table.

(defparameter *processing-setting-keys*
  '(:exposure :white-balance-temperature :white-balance-tint
    :noise-reduction :neural-noise-reduction :detail
    :sharpen-amount :sharpen-radius :sharpen-threshold
    :tone-blacks :tone-shadows :tone-dark-mids
    :tone-midtones :tone-light-mids :tone-highlights :tone-whites
    :lens-correction-p :lens-correction-strength
    :chromatic-aberration-correction-p :chromatic-aberration-source
    :lens-distortion :lens-profile :lens-focal-length :demosaic
    :lut-path :lut-strength :grain-amount :grain-size
    :grain-highlight-retention :irradiation-amount :adjacency-amount)
  "Keys accepted in processing setting S-expressions.")

(defparameter *demosaic-methods* '(:rcd :ppg)
  "How the sensor's colour mosaic may be interpolated: Ratio Corrected
Demosaicing, or Pattern Pixel Grouping. The renderer's choice, so it lives on
the optics node, the front of the pipeline; the source itself has no panel.")

(defstruct processing-settings
  "Frontend-independent controls for one rendering operation."
  (exposure 0.0)
  (white-balance-temperature nil)
  (white-balance-tint 0.0)
  ;; Set together with the sharpening below, against the camera's own JPEG on
  ;; one flat patch of sky at the camera's preview size: at 0.35 the sharpened
  ;; default matched the camera's noise there to within two percent, at 0.45 it
  ;; sits about thirty percent under it in the finest band while the textured
  ;; parts of the frame keep all but a quarter of a percent of their detail.
  (noise-reduction 0.45)
  (neural-noise-reduction 0.0)
  ;; How willing the edge-aware denoiser's own gate is to call a borderline
  ;; local activity texture rather than noise, 0..1, gentlest (today's
  ;; original behaviour) at the default 1.0. Separate from NOISE-REDUCTION's
  ;; own amount: raising that scales the same gate's threshold, which a lower
  ;; Detail could already mimic by raising Amount instead, so Detail needs its
  ;; own axis -- steepening how sharply the gate responds to a given
  ;; threshold -- to do anything Amount could not already do alone. A real
  ;; PEN-F photograph (2026-10-19, high ISO, shot through tinted glass) needed
  ;; this: its sky cleaned to about half its noise at the default on either
  ;; axis, while a busy, textured shadow barely moved, because that gate is
  ;; deliberately reluctant to call real texture noise and a shadow full of
  ;; branches reads as mostly texture.
  (detail 1.0)
  ;; Sharpening by default, by as much as the camera does. Calibrated against
  ;; the OM-1's own JPEG (Sharpness at Soft, which is how these frames were
  ;; shot): the spectral gain the camera adds over an unsharpened render, read
  ;; on textured patches, is matched to within a few percent by an unsharp
  ;; mask of this amount and radius; see `sharpen-compare` in the session notes.
  ;; The radius is in pixels of the full frame and scales with a preview.
  (sharpen-amount 0.5)
  (sharpen-radius 1.5)
  (sharpen-threshold 2.0)
  (tone-blacks 0.0)
  (tone-shadows 0.0)
  (tone-dark-mids 0.0)
  (tone-midtones 0.0)
  (tone-light-mids 0.0)
  (tone-highlights 0.0)
  (tone-whites 0.0)
  (lens-correction-p t)
  (lens-correction-strength 1.0)
  (chromatic-aberration-correction-p t)
  ;; Where the colour fringing correction comes from: :MEASURED reads how far
  ;; red and blue sit from green in the photograph itself, :PROFILE trusts the
  ;; lens database. Measured is the default because the database describes
  ;; somebody else's copy of the lens, and on the one frame this was checked
  ;; against it prescribed fringing the frame did not have.
  (chromatic-aberration-source :measured)
  ;; Hand-set barrel or pincushion correction, for the lenses no database
  ;; describes. Positive straightens barrel, negative straightens pincushion.
  (lens-distortion 0.0)
  ;; A lens profile chosen by hand, by its database name, for a lens the
  ;; photograph's metadata does not identify; and the focal length to read it
  ;; at when the file records none. NIL leaves both to the metadata.
  (lens-profile nil)
  (lens-focal-length nil)
  ;; RCD reads fine texture without the maze PPG draws near the sensor's
  ;; limit, for two to three times PPG's small share of a render.
  (demosaic :rcd)
  (lut-path nil)
  (lut-strength 1.0)
  (grain-amount 0.0)
  (grain-size 1.0)
  ;; How much grain's amplitude-vs-luminance shape keeps the shipped default
  ;; (1.0, whites stay grainy, sized from a cinematographer's account of
  ;; Reala 500D's own negative) versus the measured hump real colour-negative
  ;; granularity curves show instead (0.0, peaking in the lower-midtones and
  ;; falling toward both black and white) -- see GRAIN-SHAPE in
  ;; native/src/render.rs. An experimentation knob, not a verdict: which end
  ;; (or what in between) actually matches a given stock is for real film
  ;; scans to settle.
  (grain-highlight-retention 1.0)
  ;; A small, colour-neutral glow around a frame's own brightest highlights:
  ;; irradiation, light scattering sideways within the emulsion itself, as
  ;; distinct from halation (Cinestill's red halo, from light bouncing off
  ;; the film base through whichever colour layer sits closest to it, which
  ;; this does not model). 0 is an exact no-op; see APPLY-IRRADIATION in
  ;; native/src/render.rs. Unmeasured -- a starting point for comparison
  ;; against real film scans, not fit to any.
  (irradiation-amount 0.0)
  ;; A thin, self-limiting edge-contrast boost from local developer
  ;; exhaustion during development (the adjacency effect) -- strongest in
  ;; the midtones and weaker toward both shadows and highlights, the same
  ;; development-activity shape GRAIN-HIGHLIGHT-RETENTION's own measured
  ;; hump already models, since both are driven by the same chemistry. 0 is
  ;; an exact no-op; see APPLY-ADJACENCY-EFFECT in native/src/render.rs.
  ;; Distinct from SHARPEN-AMOUNT, which is tuned to match a camera's own
  ;; digital sharpening rather than any stock's chemistry. Unmeasured -- a
  ;; starting point for comparison against real film scans, not fit to any.
  (adjacency-amount 0.0))

(defparameter *grade-stages*
  '((:white-balance (:white-balance-temperature :white-balance-tint))
    (:exposure (:exposure))
    (:noise-reduction (:noise-reduction :neural-noise-reduction :detail))
    (:sharpen (:sharpen-amount :sharpen-radius :sharpen-threshold))
    (:tone (:tone-blacks :tone-shadows :tone-dark-mids :tone-midtones
            :tone-light-mids :tone-highlights :tone-whites))
    (:optics (:lens-correction-p :lens-correction-strength
              :chromatic-aberration-correction-p :chromatic-aberration-source
              :lens-distortion :lens-profile :lens-focal-length :demosaic))
    (:film (:lut-path :lut-strength :grain-amount :grain-size
            :grain-highlight-retention :irradiation-amount :adjacency-amount)))
  "The fixed processing pipeline as named stages over setting keys.
Together the stages partition *PROCESSING-SETTING-KEYS*; frontends present
them as a copyable node chain.")

(defparameter *stage-identity-plist*
  '(:white-balance-temperature nil :white-balance-tint 0.0
    :exposure 0.0
    :noise-reduction 0.0 :neural-noise-reduction 0.0 :detail 1.0
    :sharpen-amount 0.0 :sharpen-radius 1.5 :sharpen-threshold 2.0
    :tone-blacks 0.0 :tone-shadows 0.0 :tone-dark-mids 0.0 :tone-midtones 0.0
    :tone-light-mids 0.0 :tone-highlights 0.0 :tone-whites 0.0
    :lens-correction-p nil :lens-correction-strength 1.0
    :chromatic-aberration-correction-p nil :chromatic-aberration-source :measured
    :lens-distortion 0.0 :lens-profile nil :lens-focal-length nil
    :demosaic :rcd
    :lut-path nil :lut-strength 0.0 :grain-amount 0.0 :grain-size 1.0
    :grain-highlight-retention 1.0 :irradiation-amount 0.0 :adjacency-amount 0.0)
  "Setting values under which every stage passes pixels through unchanged.")

(defun grade-stage-keys (stage)
  "Return the setting keys belonging to pipeline STAGE."
  (or (second (assoc stage *grade-stages*))
      (error "Unknown grade stage ~S." stage)))

(defun grade-stages ()
  "Return the pipeline stage names in processing order."
  (mapcar #'first *grade-stages*))

;;; Processing graphs: an ordered DAG of piped filter nodes and blend nodes.
;;;
;;; Node id 0 always denotes the decoded RAW source. Filter nodes carry the
;;; parameters of exactly one pipeline stage and one input; blend nodes mix
;;; two upstream results by opacity in scene-linear space. Film nodes work in
;;; display space, so they may only sit on the tail of the graph: nothing but
;;; further film nodes may consume them, and no blend may. Photographs without
;;; a graph keep the flat settings pipeline unchanged.

(defparameter *graph-source-id* 0
  "The reserved node id of the decoded RAW source image.")

(defparameter *rotate-keys* '(:quarter-turns))

(defparameter *quarter-turn-labels*
  '((0 . "None") (1 . "90 clockwise") (2 . "180") (3 . "270 clockwise"))
  "Rotation amounts a rotate node offers, as quarter turns clockwise.")

(defparameter *graph-only-node-kinds*
  '(:blend :color-subtract :negative :contrast :hdr :dust :vignette :clarity :dehaze
    :saturation :luminance :hue :cast :calibration :softness :grading
    :crop :rotate :flip :curves :note)
  "Node kinds that exist only in graphs, beyond the flat pipeline stages.

:COLOR-SUBTRACT computes picked-color minus pixel per channel in scene-linear
space, the linear inversion a colourist builds from a layer mixer. :NEGATIVE
inverts by density instead, the way a print does: the film base is divided out
channel by channel, which removes the orange mask exactly, and ten to the power
of the remaining dye density times a paper gamma restores the scene, white
anchored at the frame's brightest tones. :CROP keeps a normalized
rectangle given in display (oriented) coordinates, so one graph fits both
previews and full-resolution exports. :ROTATE turns the frame by whole quarter
turns, which is the part of orientation a crop's -45..45 degree angle cannot
reach. :CURVES applies a monotone spline per channel on the encoded signal, the
per-stock decompression for inverted negatives. :CONTRAST is a straight slope in
the logarithm of the signal about a fixed tone, which is the operator DaVinci's
contrast control applies. :SHARPEN is an unsharp mask on brightness alone, with
the frame's own noise floor kept out of what it amplifies. :FLIP mirrors the
frame across either axis, which is the part of orientation a rotation cannot
reach — a negative laid on the light table emulsion side up comes out mirrored,
and no amount of turning fixes a mirror. :HDR compresses the tonal range the
way the camera's HDR modes do: a slope in the logarithm of luminance about a
displayed pivot, the shadow lift eased into a cap, colour kept. :DUST fills the
specks dust leaves on a scan — compact patches darker or lighter than their
surroundings by a stated contrast, no wider than a stated size — from the sound
pixels around them. :VIGNETTE darkens or lightens the frame away from its
centre in scene-linear light, as a lens does, so a highlight in a darkened
corner stays a highlight. :CLARITY is Lightroom's clarity: the contrast
between each pixel and its wide surroundings, raised or lowered in the
midtones, colour kept. :DEHAZE takes the veiling light of haze out by the
dark channel prior, measured from the whole frame; negative amounts lay it
on. :SOFTNESS gives back some of a pixel's finest, highest-frequency detail
to a small local blur, in the midtones, luminance only — clarity's opposite
in direction but not its mirror: a much smaller radius, reading fine texture
rather than broad tonal structure, and with no amplifying direction of its
own since that already belongs to :SHARPEN. :GRADING is Lightroom's Color
Grading panel: an independent hue, saturation and brightness move for
shadows, midtones and highlights, so a look can read differently at
different brightnesses the way :SATURATION, :LUMINANCE, :HUE and :CAST read
differently by hue band — tone shaping, so it may follow a film look the
same way :SATURATION and the rest do. :NOTE carries no pixel effect at all,
only a :TEXT string: a place to leave an instruction for the next pass over
the photograph (a requested AI edit, a reminder) without it being mistaken for
a correction. It may only ever read straight off the source or stand as the
graph's own output -- never spliced between two real corrections -- so it
never has to be reasoned about as part of the recipe.")

(defparameter *flip-keys* '(:horizontal :vertical)
  "Parameters of a flip node: which axes to mirror across.")

(defparameter *contrast-keys* '(:contrast :pivot)
  "Parameters of a contrast node: the slope, and the tone it turns about.")

(defparameter *hdr-keys* '(:lift :strength :pivot :shadows)
  "Parameters of an HDR node: a plain exposure lift in stops for a frame held
back at capture; the strength of the compression, where 0 leaves the tones
alone and 1 would flatten them entirely; the displayed brightness that stays
put; and the most the shadows may be lifted, in stops.")

(defparameter *hdr-presets*
  '((:hdr1 . (:lift 0.0 :strength 0.4 :pivot 0.47 :shadows 0.7))
    (:hdr2 . (:lift 0.0 :strength 0.8 :pivot 0.63 :shadows 3.4)))
  "The camera's two HDR modes as an HDR node, measured off an OM-1.

Fitted against the camera's own HDR JPEGs, read through the inverse of its
normal rendering — measured from normal frames of the same day — against
Orfeus's neutral development of the RAW it kept. HDR1 came out as a slope of
0.6 in the log about displayed middle grey with two thirds of a stop of shadow
lift, within a tenth of a stop across the range; HDR2 as a slope of 0.2 about
a brighter pivot with three and a half stops of lift. The RAW itself is
recorded half a stop under the setting in both modes, and the JPEG's midtones
sit where that RAW's do, so neither preset lifts the exposure: the camera keeps
the frame dark and opens the shadows.")

(defun hdr-preset-params (mode)
  "The HDR node parameters for MODE, :HDR1 or :HDR2; NIL for anything else."
  (copy-list (rest (assoc mode *hdr-presets*))))

(defparameter *dust-keys* '(:size :contrast :specks)
  "Parameters of a dust node: the widest speck it fills, in pixels of the
photograph; how much darker or lighter than its surroundings a speck must be,
in stops; and which specks it looks for, :DARK, :LIGHT or :BOTH. Dust blocks
light, so on a negative it is dark before the inversion and light after, and on
a positive it is dark.")

(defparameter *dust-speck-kinds* '(:dark :light :both)
  "What a dust node may be told to look for.")

(defun dust-default-params (&key (specks :dark))
  "A dust node's parameters as the panel first shows them: twelve pixels, a
third of a stop, SPECKS. Twelve pixels is a speck on a 20 megapixel frame and
a large one on a scan at that size. A third of a stop is what the specks on a
scanned negative measured against the film about them — small and softened,
they are fainter than they look — and six times the grain of its sky."
  (list :size 12.0 :contrast 0.3 :specks specks))

(defparameter *vignette-keys* '(:amount :midpoint :feather :roundness)
  "Parameters of a vignette node: the gain change at the frame's corner, -1
black to +1 doubled; how far out toward the corner the change is half done; how
gradually it comes on; and the shape of its contours, 0 an ellipse following
the frame, +1 a circle, -1 a rounded rectangle.")

(defun vignette-default-params ()
  "A vignette node's parameters as the panel first shows them: about a third
of a stop off the corners, half way out, half feathered, following the frame."
  (list :amount -0.25 :midpoint 0.5 :feather 0.5 :roundness 0.0))

(defparameter *clarity-keys* '(:amount :radius)
  "Parameters of a clarity node: how much local contrast to add, -1 to 1, and
how wide the surroundings it is measured against are, in pixels of the
photograph.")

(defun clarity-default-params ()
  "A clarity node's parameters as the panel first shows them: a quarter of the
range, measured over a hundred and fifty pixels of the photograph, which on a
20 megapixel frame is the scale of a face rather than of its texture."
  (list :amount 0.25 :radius 150.0))

(defparameter *dehaze-keys* '(:amount)
  "Parameter of a dehaze node: how much of the haze to take out, -1 to 1,
negative laying veiling light over the frame instead.")

(defun dehaze-default-params ()
  "A dehaze node's parameters as the panel first shows them."
  (list :amount 0.3))

(defparameter *saturation-keys*
  '(:amount :red :orange :yellow :green :aqua :blue :purple :magenta)
  "Parameters of a saturation node: an overall amount, then how much more or
less of it each of Lightroom's eight hue bands gets on top, every one -1 to 1.
Works by hue the way Camera Raw's HSL panel does: a colour belongs to the one
or two bands nearest its own hue, tented between their centres, so a slider
only ever reaches the colours its name promises.")

(defun saturation-default-params ()
  "A saturation node's parameters as the panel first shows them: untouched."
  (list :amount 0.0 :red 0.0 :orange 0.0 :yellow 0.0 :green 0.0 :aqua 0.0
        :blue 0.0 :purple 0.0 :magenta 0.0))

(defparameter *luminance-keys*
  '(:red :orange :yellow :green :aqua :blue :purple :magenta)
  "Parameters of a luminance node: how much lighter or darker each of
Lightroom's eight hue bands reads, every one -1 to 1, a stop at the extremes.
A sibling of a saturation node's own band keys, not folded into it: the two
panels answer different questions about a colour, and one node asking both
left no room to read.")

(defun luminance-default-params ()
  "A luminance node's parameters as the panel first shows them: untouched."
  (list :red 0.0 :orange 0.0 :yellow 0.0 :green 0.0 :aqua 0.0
        :blue 0.0 :purple 0.0 :magenta 0.0))

(defparameter *hue-keys*
  '(:red :orange :yellow :green :aqua :blue :purple :magenta)
  "Parameters of a hue node: how far each of Lightroom's eight hue bands turns
toward its signed neighbour, every one -1 to 1, landing exactly on the next
band's centre at the extreme. The third sibling of the saturation and
luminance band keys -- Lightroom's own HSL panel has exactly these three
tabs, and this is the one that moves what a band reads AS rather than how
vivid or bright it is.")

(defun hue-default-params ()
  "A hue node's parameters as the panel first shows them: untouched."
  (list :red 0.0 :orange 0.0 :yellow 0.0 :green 0.0 :aqua 0.0
        :blue 0.0 :purple 0.0 :magenta 0.0))

(defparameter *cast-keys*
  '(:red :orange :yellow :green :aqua :blue :purple :magenta)
  "Parameters of a cast node: how much of each of Lightroom's eight named
colours is pulled out of (positive) or pushed into (negative) pixels that are
not themselves that colour, every one -1 to 1. Where saturation, luminance and
hue each reshape a band's OWN pixels, this one reaches across bands -- the
knob for a green that reads too warm from a red cast it picked up, which
turning the green's own hue, saturation or brightness cannot fix, since the
green is not wrong about being green.")

(defun cast-default-params ()
  "A cast node's parameters as the panel first shows them: untouched."
  (list :red 0.0 :orange 0.0 :yellow 0.0 :green 0.0 :aqua 0.0
        :blue 0.0 :purple 0.0 :magenta 0.0))

(defparameter *calibration-keys*
  '(:red-hue :red-saturation :green-hue :green-saturation
    :blue-hue :blue-saturation)
  "Parameters of a calibration node: each camera primary's own hue, turned up
to thirty degrees around the colour wheel, and its own chroma, scaled up to a
factor of two, every one -1 to 1. Unlike saturation, luminance, hue and cast,
which all read a pixel's displayed colour, this redefines what red, green and
blue THEMSELVES mean before any of that -- a property of the sensor and the
as-shot scene, not of how a colour ended up looking, so it belongs before a
film look rather than after one.")

(defun calibration-default-params ()
  "A calibration node's parameters as the panel first shows them: untouched,
same as an un-twisted camera profile."
  (list :red-hue 0.0 :red-saturation 0.0 :green-hue 0.0 :green-saturation 0.0
        :blue-hue 0.0 :blue-saturation 0.0))

(defparameter *softness-keys* '(:amount :radius)
  "Parameters of a softness node: how much of the finest, highest-frequency
detail to give back to a local blur, 0 to 1, and how wide that local blur is,
in pixels of the photograph. Unlike clarity's radius, stated in tens to
hundreds of pixels (the scale of a face), softness's is a handful of pixels
(the scale of fine texture and grain) -- the two read very different bands of
detail, not opposite directions of the same one.")

(defun softness-default-params ()
  "A softness node's parameters as the panel first shows them: a mild amount
over a few pixels, closer to film's own modestly soft spatial response than
to a soft-focus effect."
  (list :amount 0.25 :radius 3.0))

(defparameter *grading-keys*
  '(:shadow-hue :shadow-saturation :shadow-luminance
    :midtone-hue :midtone-saturation :midtone-luminance
    :highlight-hue :highlight-saturation :highlight-luminance
    :balance)
  "Parameters of a grading node: an independent hue (0 to 360 degrees),
saturation (0 to 1) and luminance (-1 to 1 stops) for the shadows, the
midtones and the highlights, then a balance (-1 to 1) shifting where shadows
and highlights give way to midtones. Unlike saturation, luminance, hue and
cast, which read which HUE BAND a colour belongs to, this reads how BRIGHT
it is -- a deep blue sea and a bright blue sky are the same hue to those
nodes and to a sensor, which is not how some film stocks this was built to
emulate were described behaving.")

(defun grading-default-params ()
  "A grading node's parameters as the panel first shows them: untouched."
  (list :shadow-hue 0.0 :shadow-saturation 0.0 :shadow-luminance 0.0
        :midtone-hue 0.0 :midtone-saturation 0.0 :midtone-luminance 0.0
        :highlight-hue 0.0 :highlight-saturation 0.0 :highlight-luminance 0.0
        :balance 0.0))

(defparameter *color-subtract-keys* '(:red :green :blue))

(defparameter *negative-keys* '(:red :green :blue :gamma :balance)
  "Parameters of a negative node: the film base per channel, zero for measured
from the frame; the paper gamma the dye density is printed through; and how far
the channels' densities at the brightest tones are made to agree.")

(defparameter *negative-default-gamma* 2.2
  "Paper contrast a fresh negative node prints through. A colour negative holds
the scene at about 0.6; 2.2 gives back a little more than the scene, as a print
does.")

(defparameter *negative-default-balance* 1.0
  "A fresh negative node neutralises the brightest tones across channels.")

(defparameter *crop-keys* '(:left :top :width :height :angle))

(defparameter *curve-channel-keys*
  '(:red-points :green-points :blue-points :master-points)
  "Curve channels in wire order: the three channels, then luma over all.")

(defparameter *identity-curve-points*
  '(0.0 0.0 1.0 1.0)
  "The do-nothing curve: a black point at the origin and a white point at full.

Two points, not four along the diagonal. A channel starts with exactly the
handles Resolve's custom curves start with, and pulling the white point left is
the per-channel gain that reverses a negative. Interior points are added by
clicking the curve, so a stock's shape costs points only where it needs them.")

(defparameter *minimum-curve-points* 2
  "A curve always keeps its two endpoints.")

(defparameter *maximum-curve-points* 16
  "Point ceiling per channel, matching MAX_CURVE_POINTS in the native executor.")

(defstruct graph-node
  "One processing node: a stage filter, or a blend of two branches.

KIND :NODE is an untyped container fresh from \"New Node\": it passes its
branch through unchanged until the user assigns a correction type.
POSITION, when set, is the node's (x y) spot on the graph editor canvas."
  (id 1 :type (integer 1))
  (kind :node)
  (params '())
  (opacity 1.0)
  (inputs (list 0))
  (bypassed-p nil)
  (position nil)
  ;; Previous correction configurations survive kind switching and project
  ;; round trips.  Entries are (KIND . STATE-PLIST).
  (kind-states '()))

(defstruct processing-graph
  "A topologically ordered processing DAG ending at OUTPUT."
  (nodes '())
  (output 0))
