;;; ==========================================================================
;;; sh_text_clean_loader.lsp
;;; Local AutoCAD loader (keep unchanged).
;;; Pulls latest config & core logic directly from GitHub on every run.
;;; Commands: CLEANTEXT, CLEANTEXT_OFFLINE
;;; ==========================================================================
(vl-load-com)

;; 1. GitHub Raw Base URL (must end with /)
(setq *SH-GITHUB-BASE* "https://raw.githubusercontent.com/abc789/autocad-rules/main/")

;; 2. Optional: GitHub Personal Access Token for PRIVATE repos (leave "" for public)
(setq *SH-GITHUB-TOKEN* "")

(defun sh--cache-dir ( / tmp dir)
  (setq tmp (getenv "TEMP"))
  (if (not tmp) (setq tmp "C:\\Temp"))
  (setq dir (strcat tmp "\\sh_text_clean_cache"))
  (if (not (vl-file-directory-p dir)) (vl-mkdir dir))
  dir
)

;; Method 1: Windows built-in curl.exe
(defun sh--curl-download (url outPath / sh cmd rc authHdr)
  (if (findfile outPath) (vl-file-delete outPath))
  (setq authHdr
    (if (and *SH-GITHUB-TOKEN* (> (strlen *SH-GITHUB-TOKEN*) 0))
      (strcat " -H \"Authorization: Bearer " *SH-GITHUB-TOKEN* "\"")
      ""
    )
  )
  (setq cmd (strcat "cmd /c curl -fsSL --max-time 15 -A \"AutoCAD-LISP\""
                    authHdr " \"" url "\" -o \"" outPath "\""))
  (setq sh (vl-catch-all-apply 'vlax-create-object '("WScript.Shell")))
  (if (and sh (not (vl-catch-all-error-p sh)))
    (progn
      (setq rc (vl-catch-all-apply 'vlax-invoke (list sh 'Run cmd 0 :vlax-true)))
      (vl-catch-all-apply 'vlax-release-object (list sh))
      (and (numberp rc) (= rc 0) (findfile outPath) (> (vl-file-size outPath) 10))
    )
    nil
  )
)

;; Method 2: PowerShell fallback (TLS 1.2)
(defun sh--ps-download (url outPath / sh cmd rc hdr)
  (if (findfile outPath) (vl-file-delete outPath))
  (setq hdr
    (if (and *SH-GITHUB-TOKEN* (> (strlen *SH-GITHUB-TOKEN*) 0))
      (strcat " -Headers @{Authorization='Bearer " *SH-GITHUB-TOKEN* "'}")
      ""
    )
  )
  (setq cmd (strcat "powershell -NoProfile -ExecutionPolicy Bypass -Command \""
                    "[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12; "
                    "Invoke-WebRequest -UseBasicParsing -TimeoutSec 15" hdr
                    " -Uri '" url "' -OutFile '" outPath "'\""))
  (setq sh (vl-catch-all-apply 'vlax-create-object '("WScript.Shell")))
  (if (and sh (not (vl-catch-all-error-p sh)))
    (progn
      (setq rc (vl-catch-all-apply 'vlax-invoke (list sh 'Run cmd 0 :vlax-true)))
      (vl-catch-all-apply 'vlax-release-object (list sh))
      (and (numberp rc) (= rc 0) (findfile outPath) (> (vl-file-size outPath) 10))
    )
    nil
  )
)

(defun sh--fetch-and-load (filename offline / url cachePath stamp ok)
  (setq cachePath (strcat (sh--cache-dir) "\\" filename))
  (if (not offline)
    (progn
      (setq stamp (rtos (getvar "DATE") 2 8))
      (setq url (strcat *SH-GITHUB-BASE* filename "?t=" stamp))
      (setq ok (sh--curl-download url cachePath))
      (if (not ok) (setq ok (sh--ps-download url cachePath)))
      (if (not ok)
        (princ (strcat "\n[CleanText] Warning: Could not download " filename ". Using local cache."))
      )
    )
  )
  (if (findfile cachePath)
    (progn (load cachePath) T)
    (progn (princ (strcat "\n[CleanText] ERROR: Missing file " cachePath)) nil)
  )
)

(defun c:CLEANTEXT ( / ok1 ok2)
  (princ "\n[CleanText] Syncing latest rules from GitHub...")
  (setq ok1 (sh--fetch-and-load "config_libraries.lsp" nil))
  (setq ok2 (sh--fetch-and-load "sh_text_clean_core.lsp" nil))
  (if (and ok1 ok2 (member (type sh-text-clean-run) '(SUBR USUBR)))
    (sh-text-clean-run)
    (princ "\n[CleanText] Failed to start. Check internet connection or GitHub repo.")
  )
  (princ)
)

(defun c:CLEANTEXT_OFFLINE ( / ok1 ok2)
  (setq ok1 (sh--fetch-and-load "config_libraries.lsp" T))
  (setq ok2 (sh--fetch-and-load "sh_text_clean_core.lsp" T))
  (if (and ok1 ok2 (member (type sh-text-clean-run) '(SUBR USUBR)))
    (sh-text-clean-run)
    (princ "\n[CleanText] No cached files found. Run CLEANTEXT online once first.")
  )
  (princ)
)

(princ "\n[CleanText] Ready. Commands: CLEANTEXT, CLEANTEXT_OFFLINE")
(princ)
