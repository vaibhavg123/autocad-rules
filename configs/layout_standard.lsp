;;; ==========================================================================
;;; configs/layout_standard.lsp  (Hosted on GitHub)
;;; Edit settings, panel defaults, and text libraries directly here.
;;; Format: "Find = Replace" (rename + sort)  |  "Find" (sort only)
;;; ==========================================================================

(setq *SH-CFG*
  (list
    (cons 'LAYER_CEILING  "Ceiling Height")
    (cons 'LAYER_ROOMS    "Room Names")
    (cons 'LAYER_ROOMS2   "Room Names 2")
    (cons 'LAYER_DIMS     "Dimensions")
    (cons 'LAYER_SMALL    "Small")

    (cons 'DO_CEILING     T)
    (cons 'DO_ROOMS       T)
    (cons 'DO_ROOMS2      T)
    (cons 'DO_DIMS        T)
    (cons 'DO_SMALL       T)

    (cons 'SKIP_EXISTING_LAYERS       T)     ; ignore texts already in Small, Room Names, Ceiling Height
    (cons 'DRY_RUN                    nil)   ; T = count only, change nothing
    (cons 'KEEP_CASE                  T)     ; BED 4 -> BEDROOM 4
    (cons 'MAX_TEXT_LEN               80)    ; skip longer texts
    (cons 'PAIR_MAX_DIST              120.0) ; max distance (drawing units) for split room/small pairs
    (cons 'CEILING_PAIR_MAX_DIST      120.0) ; max distance for height + CEILING pairs
    (cons 'JOIN_CEILING_PAIRS         T)     ; join height + CEILING on 1 line
    (cons 'REPLACE_CLG                T)     ; CLG / CLG. -> CEILING
    (cons 'JOIN_SPLIT_PAIRS           T)     ; join split room/small pairs
    (cons 'KEEP_TWO_LINE_BREAK        T)     ; T = join with \P (2 lines for MTEXT), nil = space
    (cons 'CENTER_ALL_TEXT_AT_END     T)     ; center-justify processed texts
    (cons 'CENTER_ONLY_SORTED_TEXT    nil)   ; nil = all scanned texts, T = only sorted texts
  )
)

;; Per-layout Settings Tab defaults ("1" = checked, "0" = unchecked)
(setq *SH-LAYOUT-OPTS*
  (list
    ;; Graphics Cleaning
    (cons 'gfxConvert    "0")
    (cons 'gfxExisting   "1")
    (cons 'gfxHatch      "1")
    (cons 'gfxFill       "1")
    (cons 'gfxWhite      "1")
    (cons 'gfxZeroSize   "1")
    (cons 'gfxZeroStroke "1")
    (cons 'gfxLines      "1")
    (cons 'gfxOther      "1")

    ;; Colours & Vertical Alignment
    (cons 'colorHex      "#0a2041")
    (cons 'tintHex       "#5E7E94")
    (cons 'alignSpacing  "0")
    (cons 'alignRadius   "60")
    (cons 'alignRotate   "1")
    (cons 'alignRotCCW   "1")

    ;; Text Standards (Apply Standards)
    (cons 'stdFontName   "Atten New")
    (cons 'stdFontStyle  "Regular")
    (cons 'stdRemoveUl   "1")
    (cons 'stdSizeRooms  "10")
    (cons 'stdSizeRooms2 "8")
    (cons 'stdSizeDims   "8")
    (cons 'stdSizeCeil   "6")
    (cons 'stdSizeSmall  "5")
  )
)

;; Per-layer Text Standards (leading & underline defaults; overridden by Settings tab)
(setq *SH-TEXT-STANDARDS*
  '(
    ;; (key layerName size fontName fontStyle leading underline)
    (rooms      "Room Names"     10.0 "Garamond" "Regular" 10.0 nil)
    (rooms2     "Room Names 2"    8.0 "Garamond" "Regular"  8.0 nil)
    (dimensions "Dimensions"      8.0 "Garamond" "Regular"  nil nil)
    (ceiling    "Ceiling Height"  6.0 "Garamond" "Regular"  nil nil)
    (small      "Small"           5.0 "Garamond" "Regular"  nil nil)
  )
)

(setq *SH-TEXT-COMMON*
  '(
    (horizontalScale . 100.0)
    (verticalScale   . 100.0)
  )
)

(setq *SH-BLOCK-MAP*
  '(
    ("TOILET1" . "TOILET")
    ("SINKOVL" . "Sink")
  )
)

(setq *SH-LIB-ROOMS*
  '(
    "Bed 2 = Bedroom 2"
    "Bed 3 = Bedroom 3"
    "Bed 4 = Bedroom 4"
    "Bed 5 = Bedroom 5"
    "Bed 6 = Bedroom 6"
    "Bedroom 2"
    "Bedroom 3"
    "Bedroom 4"
    "Bedroom 5"
    "Bedroom 6"
    "MSTR Bath = Master Bath"
    "His Closet"
    "Hers Closet"
    "His"
    "Her"
    "Hers"
    "Utility"
    "Casual Dining"
    "Dining"
    "Kitchen"
    "Media"
    "Entry"
    "Jr Master"
    "Covered Porch"
    "Porte Cochere"
    "Guest Suite"
    "M Bath"
    "M Bed"
    "One Car Garage"
    "Two Car Garage"
    "1 Car Garage = One Car Garage"
    "2 Car Garage = Two Car Garage"
    "2-Bay Garage"
    "Office"
    "Covered Outdoor Living"
    "Study"
    "Cov. Entry"
    "Cov. Patio"
    "Attic"
    "Game Room"
    "Great Room"
    "Primary Bath"
    "Primary Suite"
    "2 Story"
    "Family Room"
    "Family Center"
    "Master Bath"
    "Master Bedroom"
    "POCKET OFFICE"
    "Unfinished Storage"
    "Open to Below"
  )
)

(setq *SH-LIB-ROOMS2*
  '(
    "First Floor"
    "1st Floor = First Floor"
    "Second Floor"
    "2nd Floor = Second Floor"
    "Third Floor"
    "Basement"
    "Lower Level"
    "Upper Level"
    "Main Level"
    "B 2 = Bath 2"
    "B 3 = Bath 3"
    "B 4 = Bath 4"
    "B 5 = Bath 5"
    "B 6 = Bath 6"
    "Bath 2"
    "Bath 3"
    "Bath 4"
    "Bath 5"
    "Bath 6"
    "Bath 7"
    "Extended Foyer"
    "W.I.C."
    "WIC = W.I.C."
     "Pwdr"
     "Porch"
    "Powder"
    "MUD ROOM"
    "Laundry"
    "pdr"
    "Foyer"
    "Pantry"
  )
)

(setq *SH-LIB-SMALL*
  '(
    "OPT. SLIDING DOORS"
    "OPT. CAB"
    "OPT. FREE STANDING TUB"
    "OPT. FRENCH DOORS"
    "OPT. DOORS"
    "OPT. DOOR"
    "OPT. MUD BENCH"
    "OPT. SINK & CAB."
    "OPT. CAB."
    "OPT. SINK"
    "OPT. Bar"
    "Tankless WH"
    "Closet"
    "DW"
    "D.W."
    "REF."
    "REF"
    "W."
    "W"
    "D."
    "D"
    "UP 16 EQ = UP"
    "DN 16 EQ = DN"
    "UP 16 EQ RISERS = UP"
    "UP 16 EQ. RISERS = UP"
    "UP. 16 EQ RISERS = UP"
    "UP. 16 EQ. RISERS = UP"
    "DN. 16 EQ. RISERS = DN"
    "DN 16 EQ. RISERS = DN"
    "DN. 16 EQ RISERS = DN"
    "DN 16 EQ RISERS = DN"
    "1/2 WALL (OPT. RAIL-2) = OPT. RAIL 2"
    "1/2 WALL (OPT. RAIL-1) = OPT. RAIL 1"
    "(OPT. RAIL-2) = OPT. RAIL 2"
    "(OPT. RAIL-1) = OPT. RAIL 1"
    "OPT. RAIL 2"
    "OPT. RAIL 1"
    "1/2 WALL"
    "LINE OF FLOOR ABOVE"
    "RANGE w/ MICRO/VENT HOOD ABV. = RANGE"
    "OPT. FIREPLACE = OPT. FIREPLACE"
  )
)

(setq *SH-LIB-CEILING*
  '(
    "CLG"
    "ceiling height"
    "8'-0\" CEILING"
    "9'-0\" CEILING"
    "10'-0\" CEILING"
    "CPT./8'-0\" CLG. = 8'-0\" CEILING"
    "CPT./9'-0\" CLG. = 9'-0\" CEILING"
    "CPT./10'-0\" CLG. = 10'-0\" CEILING"
    "CPT./SLOPE TO 8'-0\" CLG. = 8'-0\" CEILING"
    "CPT./SLOPE TO 9'-0\" CLG. = 9'-0\" CEILING"
    "CPT./SLOPE TO 10'-0\" CLG. = 10'-0\" CEILING"
    "H.S./8'-0\" CLG. = 8'-0\" CEILING"
    "H.S./9'-0\" CLG. = 9'-0\" CEILING"
    "H.S./10'-0\" CLG. = 10'-0\" CEILING"
    "CONC./8'-0\" CLG. = 8'-0\" CEILING"
    "CONC./9'-0\" CLG. = 9'-0\" CEILING"
    "CONC./10'-0\" CLG. = 10'-0\" CEILING"
  )
)
