;;; -*- lexical-binding: t; -*-

;; Prevent package.el loading packages prior to their init-file loading.
(setq package-enable-at-startup nil)

;; Makes lsp-mode parse server messages into plists instead of hash tables, which allocates less
;; memory.
(setenv "LSP_USE_PLISTS" "true")

;; Speed up loading by disabling garbage collection and removing file name handlers until
;; finished. The handlers hold a lot of regexps that are not needed while loading.
(defvar --file-name-handler-alist-old file-name-handler-alist)
(setq file-name-handler-alist nil
      gc-cons-threshold most-positive-fixnum)

;; Restore both in `emacs-startup-hook', which also runs when init.el signals an error. Handlers
;; added during init are kept. Each GC pauses Emacs for about 50 ms, so collect only at every 100
;; MB, and also after 10s without input, so pauses rarely hit typing.
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq file-name-handler-alist (delete-dups (append file-name-handler-alist
                                                               --file-name-handler-alist-old))
                  gc-cons-threshold (* 100 1024 1024))
            (run-with-idle-timer 10 t #'garbage-collect)))

;; Open the first frame with the size and position it had when Emacs last exited. A maximised frame
;; only keeps its position, which picks the monitor.
(require 'seq)

(defconst netrom-frame-geometry-file (expand-file-name "frame-geometry.eld" user-emacs-directory))

(defun netrom-frame-geometry--valid-p (params)
  "Whether PARAMS is an alist of saved frame parameters with values a frame accepts."
  (and (proper-list-p params)
       (seq-every-p
        (lambda (param)
          (pcase param
            (`(,(or 'width 'height) . ,(pred natnump)) t)
            (`(,(or 'left 'top) . ,(or (pred integerp) `(,(or '+ '-) ,(pred integerp)))) t)
            (`(fullscreen . ,(or 'nil 'maximized 'fullboth 'fullwidth 'fullheight)) t)))
        params)))

(defun netrom-frame-geometry--save ()
  "Write the selected frame's size and position to `netrom-frame-geometry-file'."
  (when (display-graphic-p)
    (with-demoted-errors "Saving frame geometry: %S"
      (let* ((fullscreen (frame-parameter nil 'fullscreen))
             (names (if (memq fullscreen '(maximized fullboth))
                        '(left top fullscreen)
                      '(left top width height fullscreen))))
        (with-temp-file netrom-frame-geometry-file
          (prin1 (mapcar (lambda (name) (cons name (frame-parameter nil name))) names)
                 (current-buffer)))))))

(defun netrom-frame-geometry--check ()
  "Move the first frame to the primary monitor if its centre is on no monitor.
A position saved with a monitor that is no longer connected would hide it."
  (when (display-graphic-p)
    (pcase-let* ((`(,left ,top ,right ,bottom) (frame-edges nil 'outer-edges))
                 (x (/ (+ left right) 2))
                 (y (/ (+ top bottom) 2))
                 (monitors (display-monitor-attributes-list)))
      (unless (seq-some (lambda (monitor)
                          (pcase-let ((`(,mx ,my ,mw ,mh) (alist-get 'workarea monitor)))
                            (and (<= mx x) (< x (+ mx mw)) (<= my y) (< y (+ my mh)))))
                        monitors)
        (pcase-let ((`(,mx ,my . ,_) (alist-get 'workarea (car monitors))))
          (set-frame-position nil mx my))))))

(let ((params (ignore-errors
                (with-temp-buffer
                  (insert-file-contents netrom-frame-geometry-file)
                  (read (current-buffer))))))
  (when (netrom-frame-geometry--valid-p params)
    (setq initial-frame-alist (append params initial-frame-alist))))

(add-hook 'window-setup-hook #'netrom-frame-geometry--check)
(add-hook 'kill-emacs-hook #'netrom-frame-geometry--save)
