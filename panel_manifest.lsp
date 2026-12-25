;;; ==========================================================================
;;; panel_manifest.lsp  (Hosted on GitHub)
;;; Edit *SH-LAYOUTS* and *SH-TOOLS* directly on GitHub to update the panel.
;;; ==========================================================================

;; 1. DROPDOWN LAYOUTS: ("Display Name" . "github/path/to/config_libraries.lsp")
(setq *SH-LAYOUTS*
  '(
    ("Standard Layout" . "configs/layout_standard.lsp")
    ("Client A Layout" . "configs/layout_client_a.lsp")
    ("Client B Layout" . "configs/layout_client_b.lsp")
  )
)

;; 2. TOOL BUTTONS: ("Button Label" "github/path/to/script.lsp" 'entry-function-name)
(setq *SH-TOOLS*
  '(
    ("Clean Texts"          "scripts/sh_text_clean_core.lsp"  sh-text-clean-run)
    ("Clean Graphics"       "scripts/sh_graphic_clean.lsp"    sh-graphic-clean-run)
    ("Apply Text Standards" "scripts/sh_apply_standards.lsp"  sh-apply-standards-run)
    ("Align Vertical"       "scripts/sh_align_vertical.lsp"   sh-align-vertical-run)
  )
)

;; Remember last selected dropdown index during the AutoCAD session
(if (null *SH-LAST-LAYOUT-IDX*) (setq *SH-LAST-LAYOUT-IDX* 0))

;; Dynamically build the DCL dialog file in %TEMP%
(defun sh--build-dcl ( / dclPath f idx tool)
  (setq dclPath (strcat (sh--cache-dir) "\\sh_panel.dcl"))
  (setq f (open dclPath "w"))
  (if f
    (progn
      (princ "sh_panel : dialog {\n" f)
      (princ "  label = \"AutoCAD Plan Tools (GitHub Synced)\";\n" f)
      (princ "  : boxed_column {\n" f)
      (princ "    label = \"1. Select Layout Config\";\n" f)
      (princ "    : popup_list {\n" f)
      (princ "      key = \"layout_dd\";\n" f)
      (princ "      label = \"Layout:\";\n" f)
      (princ "      width = 36;\n" f)
      (princ "    }\n" f)
      (princ "  }\n" f)
      (princ "  spacer_1;\n" f)
      (princ "  : boxed_column {\n" f)
      (princ "    label = \"2. Run Tool\";\n" f)
      (setq idx 0)
      (foreach tool *SH-TOOLS*
        (princ (strcat "    : button { key = \"btn_" (itoa idx) "\"; label = \"" (car tool) "\"; width = 36; }\n") f)
        (setq idx (1+ idx))
      )
      (princ "  }\n" f)
      (princ "  spacer_1;\n" f)
      (princ "  : row {\n" f)
      (princ "    : button { key = \"cancel\"; label = \"Close\"; is_cancel = true; fixed_width = true; }\n" f)
      (princ "  }\n" f)
      (princ "}\n" f)
      (close f)
      dclPath
    )
    nil
  )
)

;; Open the panel, then fetch & execute the chosen layout config + tool script
(defun sh-open-panel (offline / dclPath dclId selTool idx layoutPair toolSpec
                                cfgPath scriptPath fnSym okCfg okScr)
  (setq dclPath (sh--build-dcl))
  (if (null dclPath)
    (progn (princ "\n[SHPanel] ERROR: Could not create DCL file.") (exit))
  )

  (setq dclId (load_dialog dclPath))
  (if (not (new_dialog "sh_panel" dclId))
    (progn (princ "\n[SHPanel] ERROR: Could not open dialog.") (exit))
  )

  ;; Populate layout dropdown
  (start_list "layout_dd")
  (foreach item *SH-LAYOUTS* (add_list (car item)))
  (end_list)

  (if (>= *SH-LAST-LAYOUT-IDX* (length *SH-LAYOUTS*))
    (setq *SH-LAST-LAYOUT-IDX* 0)
  )
  (set_tile "layout_dd" (itoa *SH-LAST-LAYOUT-IDX*))
  (action_tile "layout_dd" "(setq *SH-LAST-LAYOUT-IDX* (atoi $value))")

  ;; Bind each tool button to close dialog and return its index
  (setq selTool nil idx 0)
  (foreach tool *SH-TOOLS*
    (action_tile
      (strcat "btn_" (itoa idx))
      (strcat "(setq selTool " (itoa idx) ") (done_dialog 1)")
    )
    (setq idx (1+ idx))
  )

  (action_tile "cancel" "(done_dialog 0)")
  (start_dialog)
  (unload_dialog dclId)

  ;; Execute selected tool AFTER dialog closes
  (if (numberp selTool)
    (progn
      (setq layoutPair (nth *SH-LAST-LAYOUT-IDX* *SH-LAYOUTS*)
            toolSpec   (nth selTool *SH-TOOLS*)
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