;;; ==========================================================================
;;; panel_manifest.lsp  (Hosted on GitHub)
;;; Mirrors views/layer_organizer.html:
;;;   - Layout Dropdown + Refresh button (syncs latest manifest & config from GitHub)
;;;   - Per-layout Settings loaded automatically from *SH-LAYOUT-OPTS*
;;;   - 3 Tabs: Home (4 grouped cards) | Settings | Scale % Calculator
;;; ==========================================================================

;; 1. DROPDOWN LAYOUTS: ("Display Name" . "github/path/to/config_libraries.lsp")
(setq *SH-LAYOUTS*
  '(
    ("Standard Layout" . "configs/layout_standard.lsp")
    ("Client A Layout" . "configs/layout_client_a.lsp")
    ("Client B Layout" . "configs/layout_client_b.lsp")
  )
)

;; 2. HOME TAB GROUPS & BUTTONS
;; Format: ("Group Title" ( ("Button Label" "github/script.lsp" entry-fn-symbol) ... ))
(setq *SH-GROUPS*
  '(
    ("1. Clean plan"
      (
        ("Flatten All Layers"              "scripts/sh_flatten_layers.lsp"  sh-flatten-layers-run)
        ("Clean Graphics"                  "scripts/sh_graphic_clean.lsp"   sh-graphic-clean-run)
        ("Clean Texts"                     "scripts/sh_text_clean_core.lsp" sh-text-clean-run)
        ("Move Block"                      "scripts/sh_move_block.lsp"      sh-text-step2-run)
      )
    )
    ("2. Format text"
      (
        ("Apply Standards"                 "scripts/sh_apply_standards.lsp" sh-apply-standards-run)
        ("Align Vertical"                  "scripts/sh_align_vertical.lsp"  sh-align-vertical-run)
      )
    )
    ("3. Colour"
      (
        ("Apply Option Color"              "scripts/sh_apply_color.lsp"     sh-apply-color-run)
        ("Option Tint Fill"                "scripts/sh_apply_tint_fill.lsp" sh-apply-tint-fill-run)
      )
    )
    ("4. Tools"
      (
        ("Room Dim (RM3)"                  "scripts/sh_rm3_dims.lsp"        sh-rm3-run)
        ("Select Same"                     "scripts/SelSameAutoMulti.lsp"   SelSameAutoMulti-run)
        ("Explode XCLIP (XKEEP)"           "scripts/sh_xkeep.lsp"           sh-xkeep-run)
        ("Clean Layer Names"               "scripts/sh_clean_layers.lsp"    sh-clean-layers-run)
        ("Text Background"                 "scripts/sh_text_bg.lsp"         sh-text-bg-run)
      )
    )
  )
)

;; Session state defaults
(if (null *SH-LAST-LAYOUT-IDX*) (setq *SH-LAST-LAYOUT-IDX* 0))
(if (null *SH-ACTIVE-TAB*)      (setq *SH-ACTIVE-TAB* "home"))
(if (null *SH-SCALE-IN1*)       (setq *SH-SCALE-IN1* "0.5998"))
(if (null *SH-SCALE-IN2*)       (setq *SH-SCALE-IN2* ""))

;; Fallback defaults if a layout config omits *SH-LAYOUT-OPTS* or any single key
(defun sh--default-opts ( )
  (list
    (cons 'gfxConvert    "0")
    (cons 'gfxExisting   "1")
    (cons 'gfxHatch      "1")
    (cons 'gfxFill       "1")
    (cons 'gfxWhite      "1")
    (cons 'gfxZeroSize   "1")
    (cons 'gfxZeroStroke "1")
    (cons 'gfxLines      "1")
    (cons 'gfxOther      "1")
    (cons 'colorHex      "#0a2041")
    (cons 'tintHex       "#5E7E94")
    (cons 'alignSpacing  "0")
    (cons 'alignRadius   "60")
    (cons 'alignRotate   "0")
    (cons 'alignRotCCW   "0")
    (cons 'stdFontName   "Garamond")
    (cons 'stdFontStyle  "Regular")
    (cons 'stdRemoveUl   "1")
    (cons 'stdSizeRooms  "10")
    (cons 'stdSizeRooms2 "8")
    (cons 'stdSizeDims   "8")
    (cons 'stdSizeCeil   "6")
    (cons 'stdSizeSmall  "5")
  )
)

;; Fetch selected layout config and apply its *SH-LAYOUT-OPTS* to *SH-PANEL-OPTS*
(defun sh--sync-layout-opts (idx offline / layoutPair cfgPath merged pair val)
  (if (and *SH-LAYOUTS* (>= idx 0) (< idx (length *SH-LAYOUTS*)))
    (progn
      (setq layoutPair (nth idx *SH-LAYOUTS*)
            cfgPath    (cdr layoutPair)
            *SH-LAYOUT-OPTS* nil)
      (princ (strcat "\n[SHPanel] Loading settings for: " (car layoutPair) "..."))
      (sh-fetch-and-load cfgPath offline)
    )
  )
  (setq merged '())
  (foreach pair (sh--default-opts)
    (setq val (if (and (boundp '*SH-LAYOUT-OPTS*) (assoc (car pair) *SH-LAYOUT-OPTS*))
                (cdr (assoc (car pair) *SH-LAYOUT-OPTS*))
                (cdr pair)))
    (setq merged (append merged (list (cons (car pair) (if val val "")))))
  )
  (setq *SH-PANEL-OPTS* merged
        *SH-LOADED-LAYOUT-IDX* idx)
)

(defun sh--opt-get (k / v)
  (setq v (cdr (assoc k *SH-PANEL-OPTS*)))
  (if v v "")
)

(defun sh--opt-set (k v)
  (if (assoc k *SH-PANEL-OPTS*)
    (setq *SH-PANEL-OPTS* (subst (cons k v) (assoc k *SH-PANEL-OPTS*) *SH-PANEL-OPTS*))
    (setq *SH-PANEL-OPTS* (append *SH-PANEL-OPTS* (list (cons k v))))
  )
)

(defun sh--copy-clipboard (txt / sh cmd)
  (setq sh (vl-catch-all-apply 'vlax-create-object '("WScript.Shell")))
  (if (and sh (not (vl-catch-all-error-p sh)))
    (progn
      (setq cmd (strcat "cmd /c echo|set /p=\"" txt "\"|clip"))
      (vl-catch-all-apply 'vlax-invoke (list sh 'Run cmd 0 :vlax-true))
      (vl-catch-all-apply 'vlax-release-object (list sh))
      T
    )
    nil
  )
)

;; Flatten all tools into a linear list for button index lookup
(defun sh--flat-tools ( / out grp item)
  (setq out '())
  (foreach grp *SH-GROUPS*
    (foreach item (cadr grp)
      (setq out (append out (list item)))
    )
  )
  out
)

;; Shared DCL header: Layout Dropdown + Refresh Button + Segmented Tab Bar
(defun sh--write-dcl-header (f activeTab)
  (princ "  : boxed_row {\n" f)
  (princ "    label = \"Layout Config (GitHub)\";\n" f)
  (princ "    : popup_list { key = \"layout_dd\"; width = 28; }\n" f)
  (princ "    : button { key = \"btn_refresh\"; label = \"Refresh\"; fixed_width = true; }\n" f)
  (princ "  }\n" f)
  (princ "  : row {\n" f)
  (princ (strcat "    : button { key = \"tab_home\";     label = \"" (if (= activeTab "home")     "[ Home ]"     "Home")     "\"; }\n") f)
  (princ (strcat "    : button { key = \"tab_settings\"; label = \"" (if (= activeTab "settings") "[ Settings ]" "Settings") "\"; }\n") f)
  (princ (strcat "    : button { key = \"tab_scale\";    label = \"" (if (= activeTab "scale")    "[ Scale % ]"  "Scale %")  "\"; }\n") f)
  (princ "  }\n" f)
  (princ "  spacer_1;\n" f)
)

;; Build the 3-tab DCL file dynamically in %TEMP%
(defun sh--build-dcl ( / dclPath f idx grp tool)
  (setq dclPath (strcat (sh--cache-dir) "\\sh_layer_organizer.dcl"))
  (setq f (open dclPath "w"))
  (if f
    (progn
      ;; ==================== TAB 1: HOME ====================
      (princ "sh_tab_home : dialog {\n" f)
      (princ "  label = \"Layer Organizer — Home\";\n" f)
      (sh--write-dcl-header f "home")
      (setq idx 0)
      (foreach grp *SH-GROUPS*
        (princ "  : boxed_column {\n" f)
        (princ (strcat "    label = \"" (car grp) "\";\n") f)
        (foreach tool (cadr grp)
          (princ (strcat "    : button { key = \"btn_" (itoa idx) "\"; label = \"" (car tool) "\"; width = 38; }\n") f)
          (setq idx (1+ idx))
        )
        (princ "  }\n" f)
      )
      (princ "  spacer_1;\n" f)
      (princ "  : button { key = \"cancel\"; label = \"Close\"; is_cancel = true; fixed_width = true; alignment = centered; }\n" f)
      (princ "}\n\n" f)

      ;; ==================== TAB 2: SETTINGS ====================
      (princ "sh_tab_settings : dialog {\n" f)
      (princ "  label = \"Layer Organizer — Settings\";\n" f)
      (sh--write-dcl-header f "settings")
      (princ "  : boxed_column {\n" f)
      (princ "    label = \"Graphics Cleaning Parameters\";\n" f)
      (princ "    : row {\n" f)
      (princ "      : column {\n" f)
      (princ "        : toggle { key = \"gfxConvert\";    label = \"Convert broken dashes\"; }\n" f)
      (princ "        : toggle { key = \"gfxExisting\";   label = \"Move existing dashed\"; }\n" f)
      (princ "        : toggle { key = \"gfxHatch\";      label = \"Hatch\"; }\n" f)
      (princ "        : toggle { key = \"gfxFill\";       label = \"Fill colour graphics\"; }\n" f)
      (princ "        : toggle { key = \"gfxWhite\";      label = \"  incl. white fills\"; }\n" f)
      (princ "      }\n" f)
      (princ "      : column {\n" f)
      (princ "        : toggle { key = \"gfxZeroSize\";   label = \"Zero-size objects\"; }\n" f)
      (princ "        : toggle { key = \"gfxZeroStroke\"; label = \"Zero-stroke paths\"; }\n" f)
      (princ "        : toggle { key = \"gfxLines\";      label = \"Remaining lines\"; }\n" f)
      (princ "        : toggle { key = \"gfxOther\";      label = \"Everything else\"; }\n" f)
      (princ "      }\n" f)
      (princ "    }\n" f)
      (princ "  }\n" f)
      (princ "  : boxed_column {\n" f)
      (princ "    label = \"Colours & Vertical Alignment\";\n" f)
      (princ "    : edit_box { key = \"colorHex\";     label = \"Option Hex Colour:\";    edit_width = 12; }\n" f)
      (princ "    : edit_box { key = \"tintHex\";      label = \"Tint Hex Colour:\";      edit_width = 12; }\n" f)
      (princ "    : edit_box { key = \"alignSpacing\"; label = \"Vertical Spacing (pt):\"; edit_width = 12; }\n" f)
      (princ "    : edit_box { key = \"alignRadius\";  label = \"Search Radius (pt):\";   edit_width = 12; }\n" f)
      (princ "    : toggle   { key = \"alignRotate\";  label = \"Rotate non-horizontal text 90 deg\"; }\n" f)
      (princ "    : toggle   { key = \"alignRotCCW\";  label = \"  Anticlockwise (unchecked = Clockwise)\"; }\n" f)
      (princ "  }\n" f)
      (princ "  : boxed_column {\n" f)
      (princ "    label = \"Text Standards (Apply Standards)\";\n" f)
      (princ "    : row {\n" f)
      (princ "      : edit_box { key = \"stdFontName\";  label = \"Font:\";  edit_width = 14; }\n" f)
      (princ "      : edit_box { key = \"stdFontStyle\"; label = \"Style:\"; edit_width = 10; }\n" f)
      (princ "    }\n" f)
      (princ "    : toggle { key = \"stdRemoveUl\"; label = \"Remove underline from all standard texts\"; }\n" f)
      (princ "    : row {\n" f)
      (princ "      : edit_box { key = \"stdSizeRooms\";  label = \"Rooms:\";  edit_width = 5; }\n" f)
      (princ "      : edit_box { key = \"stdSizeRooms2\"; label = \"Rooms2:\"; edit_width = 5; }\n" f)
      (princ "      : edit_box { key = \"stdSizeDims\";   label = \"Dims:\";   edit_width = 5; }\n" f)
      (princ "    }\n" f)
      (princ "    : row {\n" f)
      (princ "      : edit_box { key = \"stdSizeCeil\";   label = \"Ceiling:\"; edit_width = 5; }\n" f)
      (princ "      : edit_box { key = \"stdSizeSmall\";  label = \"Small:\";   edit_width = 5; }\n" f)
      (princ "    }\n" f)
      (princ "  }\n" f)
      (princ "  : text { label = \"Defaults load from the selected GitHub layout.\"; }\n" f)
      (princ "  spacer_1;\n" f)
      (princ "  : button { key = \"cancel\"; label = \"Close\"; is_cancel = true; fixed_width = true; alignment = centered; }\n" f)
      (princ "}\n\n" f)

      ;; ==================== TAB 3: SCALE % ====================
      (princ "sh_tab_scale : dialog {\n" f)
      (princ "  label = \"Layer Organizer — Scale %\";\n" f)
      (sh--write-dcl-header f "scale")
      (princ "  : boxed_column {\n" f)
      (princ "    label = \"Scale Percentage Calculator (in)\";\n" f)
      (princ "    : edit_box { key = \"scale_in1\"; label = \"Input 1 (Target in):\"; edit_width = 14; }\n" f)
      (princ "    : edit_box { key = \"scale_in2\"; label = \"Input 2 (Base in):\";   edit_width = 14; }\n" f)
      (princ "    spacer_1;\n" f)
      (princ "    : row {\n" f)
      (princ "      : text   { key = \"scale_res\";  label = \"Scale Value: —\"; width = 24; }\n" f)
      (princ "      : button { key = \"scale_copy\"; label = \"Copy\"; fixed_width = true; }\n" f)
      (princ "    }\n" f)
      (princ "    : text { key = \"scale_msg\"; label = \"Enter two positive inch values.\"; width = 38; }\n" f)
      (princ "  }\n" f)
      (princ "  spacer_1;\n" f)
      (princ "  : button { key = \"cancel\"; label = \"Close\"; is_cancel = true; fixed_width = true; alignment = centered; }\n" f)
      (princ "}\n" f)

      (close f)
      dclPath
    )
    nil
  )
)

;; Bind shared header controls (Layout dropdown + Refresh + Tab switching)
(defun sh--bind-header ( )
  (start_list "layout_dd")
  (foreach item *SH-LAYOUTS* (add_list (car item)))
  (end_list)
  (if (>= *SH-LAST-LAYOUT-IDX* (length *SH-LAYOUTS*)) (setq *SH-LAST-LAYOUT-IDX* 0))
  (set_tile "layout_dd" (itoa *SH-LAST-LAYOUT-IDX*))
  ;; Switching layout triggers status 4 to reload that layout's *SH-LAYOUT-OPTS*
  (action_tile "layout_dd"    "(setq *SH-LAST-LAYOUT-IDX* (atoi $value)) (done_dialog 4)")
  (action_tile "btn_refresh"  "(done_dialog 3)")

  (action_tile "tab_home"     "(setq *SH-ACTIVE-TAB* \"home\")     (done_dialog 2)")
  (action_tile "tab_settings" "(setq *SH-ACTIVE-TAB* \"settings\") (done_dialog 2)")
  (action_tile "tab_scale"    "(setq *SH-ACTIVE-TAB* \"scale\")    (done_dialog 2)")
  (action_tile "cancel"       "(done_dialog 0)")
)

;; Live scale calculator updater
(defun sh--update-scale-ui ( / n1 n2 pct sRes)
  (setq n1 (distof *SH-SCALE-IN1* 2)
        n2 (distof *SH-SCALE-IN2* 2))
  (if (and n1 n2 (> n1 0.0) (> n2 0.0))
    (progn
      (setq pct  (* (/ n1 n2) 100.0)
            sRes (rtos pct 2 3))
      (setq *SH-SCALE-LAST* sRes)
      (set_tile "scale_res" (strcat "Scale Value: " sRes))
      (set_tile "scale_msg" (strcat *SH-SCALE-IN1* " / " *SH-SCALE-IN2* " x 100 = " sRes))
    )
    (progn
      (setq *SH-SCALE-LAST* "")
      (set_tile "scale_res" "Scale Value: —")
      (set_tile "scale_msg" "Enter two positive inch values (e.g. 0.5998 and 0.4604).")
    )
  )
)

;; Main entry point called by local sh_panel_loader.lsp
(defun sh-open-panel (offline / dclPath dclId status selTool flatTools idx dlgName
                                layoutPair toolSpec cfgPath scriptPath fnSym okCfg okScr)
  ;; Load selected layout's settings on first open or if layout changed
  (if (or (null *SH-PANEL-OPTS*) (/= *SH-LOADED-LAYOUT-IDX* *SH-LAST-LAYOUT-IDX*))
    (sh--sync-layout-opts *SH-LAST-LAYOUT-IDX* offline)
  )

  (setq dclPath (sh--build-dcl))
  (if (null dclPath) (progn (princ "\n[SHPanel] ERROR: Could not create DCL file.") (exit)))

  (setq dclId     (load_dialog dclPath)
        flatTools (sh--flat-tools)
        selTool   nil
        status    2)

  ;; Dialog loop: 2 = switch tab, 4 = layout changed, 3 = refresh from GitHub, 0 = close, 1 = run tool
  (while (or (= status 2) (= status 4))
    (if (= status 4)
      (sh--sync-layout-opts *SH-LAST-LAYOUT-IDX* offline)
    )
    (setq dlgName
      (cond
        ((= *SH-ACTIVE-TAB* "settings") "sh_tab_settings")
        ((= *SH-ACTIVE-TAB* "scale")    "sh_tab_scale")
        (T                              "sh_tab_home")
      )
    )
    (if (not (new_dialog dlgName dclId))
      (progn (setq status 0) (princ "\n[SHPanel] ERROR: Could not open dialog."))
      (progn
        (sh--bind-header)

        ;; Tab-specific bindings
        (cond
          ((= *SH-ACTIVE-TAB* "home")
           (setq idx 0)
           (foreach tool flatTools
             (action_tile (strcat "btn_" (itoa idx))
               (strcat "(setq selTool " (itoa idx) ") (done_dialog 1)"))
             (setq idx (1+ idx))
           )
          )

          ((= *SH-ACTIVE-TAB* "settings")
           (foreach k '(gfxConvert gfxExisting gfxHatch gfxFill gfxWhite gfxZeroSize gfxZeroStroke gfxLines gfxOther colorHex tintHex alignSpacing alignRadius alignRotate alignRotCCW stdFontName stdFontStyle stdRemoveUl stdSizeRooms stdSizeRooms2 stdSizeDims stdSizeCeil stdSizeSmall)
             (set_tile (vl-symbol-name k) (sh--opt-get k))
             (action_tile (vl-symbol-name k) (strcat "(sh--opt-set '" (vl-symbol-name k) " $value)"))
           )
          )

          ((= *SH-ACTIVE-TAB* "scale")
           (set_tile "scale_in1" *SH-SCALE-IN1*)
           (set_tile "scale_in2" *SH-SCALE-IN2*)
           (sh--update-scale-ui)
           (action_tile "scale_in1" "(setq *SH-SCALE-IN1* $value) (sh--update-scale-ui)")
           (action_tile "scale_in2" "(setq *SH-SCALE-IN2* $value) (sh--update-scale-ui)")
           (action_tile "scale_copy"
             "(if (and *SH-SCALE-LAST* (> (strlen *SH-SCALE-LAST*) 0))
                (progn (sh--copy-clipboard *SH-SCALE-LAST*)
                       (set_tile \"scale_msg\" (strcat \"Copied to clipboard: \" *SH-SCALE-LAST*))))")
          )
        )

        (setq status (start_dialog))
      )
    )
  )

  (unload_dialog dclId)

  ;; Handle Refresh from GitHub (status = 3): force-reload manifest + active layout settings
  (if (= status 3)
    (progn
      (princ "\n[SHPanel] Refreshing latest panel & config from GitHub...")
      (setq *SH-LOADED-LAYOUT-IDX* nil)
      (sh-fetch-and-load "panel_manifest.lsp" nil)
      (sh--sync-layout-opts *SH-LAST-LAYOUT-IDX* nil)
      (princ "\n[SHPanel] Refresh complete.")
      (sh-open-panel nil)
    )
  )

  ;; Execute selected tool AFTER dialog closes (status = 1)
  (if (and (= status 1) (numberp selTool))
    (progn
      (setq layoutPair (nth *SH-LAST-LAYOUT-IDX* *SH-LAYOUTS*)
            toolSpec   (nth selTool flatTools)
            cfgPath    (cdr layoutPair)
            scriptPath (cadr toolSpec)
            fnSym      (caddr toolSpec))

      (princ (strcat "\n[SHPanel] Layout : " (car layoutPair) " (" cfgPath ")"))
      (princ (strcat "\n[SHPanel] Running: " (car toolSpec) " (" scriptPath ")"))

      (setq okCfg (sh-fetch-and-load cfgPath offline))
      (setq okScr (sh-fetch-and-load scriptPath offline))

      (if (and okCfg okScr (member (type (eval fnSym)) '(SUBR USUBR)))
        (apply fnSym nil)
        (princ (strcat "\n[SHPanel] ERROR: Could not run " (car toolSpec) ". Check file path & function name on GitHub."))
      )
    )
  )
  (princ)
)
