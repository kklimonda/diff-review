;;; diff-review-forge.el --- Reviews of forge's pull-requests -*- lexical-binding: t; -*-

;; Author: Krzysztof Klimonda
;; URL: https://github.com/kklimonda/diff-review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A branch with a pull-request is reviewed against the pull-request's
;; base, as its page on the forge shows it, not against the default
;; branch: a stacked pull-request shows its own commits.  Forge has the
;; pull-requests in its database, so this asks no server.
;;
;; With `diff-review-forge-mode' on:
;;
;; - A new review of a branch takes the base of the branch's open
;;   pull-request.  `B' in the overview, `diff-review-set-base', offers it
;;   for an existing review, after the pull-request was retargeted.
;; - The overview's header names the pull-request: RET on it shows it in
;;   forge.  It says when the pull-request is merged or closed, and when
;;   its base is not the review's.
;; - `/v' "review" in forge's topic menu reviews the pull-request at point,
;;   as `diff-review-forge-pullreq' does from anywhere.
;;
;; The mode loads no forge, so it can go anywhere in an init:
;;
;;   (diff-review-forge-mode)
;;
;; Only pull-requests from a branch of the repository itself: one from
;; another repository has no branch here to review.

;;; Code:

(require 'diff-review)
;; For the compiler only, which checks the slots `oref' reads: the mode
;; must be safe to turn on before forge loads.
(eval-when-compile (require 'forge))

(defvar diff-review--head)
(defvar diff-review--root)
(defvar diff-review--base-name)
(declare-function forge-get-repository "forge-repo")
(declare-function forge-get-pullreq "forge-pullreq")
(declare-function forge-current-pullreq "forge-pullreq" (&optional demand))
(declare-function forge-read-pullreq "forge-pullreq" (prompt))
(declare-function forge-get-worktree "forge-repo" (repo))
(declare-function forge-sql "forge-db" (sql &rest args))
(declare-function forge-topic-setup-buffer "forge-topic" (topic))
(declare-function transient-append-suffix "transient" (prefix loc suffix &optional keep-other))
(declare-function transient-remove-suffix "transient" (prefix loc))

(defun diff-review-forge--pullreq (root branch)
  "The pull-request from BRANCH of the repository at ROOT, or nil.
The open one, else the newest.  Nil when forge is not loaded or does not
track the repository."
  (when (featurep 'forge)
    (when-let* ((repo (let ((default-directory root))
                        (forge-get-repository :tracked?)))
                (rows (seq-remove
                       (lambda (row) (nth 2 row))   ; from another repository
                       (forge-sql [:select [number state cross-repo-p] :from pullreq
                                   :where (and (= repository $s1) (= head-ref $s2))
                                   :order-by [(desc number)]]
                                  (oref repo id) branch)))
                (row (or (seq-find (lambda (row) (eq (nth 1 row) 'open)) rows)
                         (car rows))))
      (forge-get-pullreq repo (car row)))))

(defun diff-review-forge--base-ref (root pullreq)
  "The revision at ROOT that is PULLREQ's base: its branch, else its remote's."
  (let ((ref (oref pullreq base-ref))
        (remote (oref (forge-get-repository pullreq) remote))
        (default-directory root))
    (seq-find (lambda (rev)
                (diff-review--git-maybe "rev-parse" "--verify" "--quiet" rev))
              (list (concat "refs/heads/" ref)
                    (and remote (concat "refs/remotes/" remote "/" ref))))))

(defun diff-review-forge--rev-name (rev)
  "REV as git would abbreviate it: without refs/heads/ or refs/remotes/."
  (replace-regexp-in-string "\\`refs/\\(heads\\|remotes\\)/" "" rev))

(defun diff-review-forge-base (root branch)
  "The base of BRANCH's open pull-request, at ROOT, or nil.
For `diff-review-base-functions'."
  (when-let* ((pullreq (diff-review-forge--pullreq root branch))
              ((eq (oref pullreq state) 'open))
              (rev (diff-review-forge--base-ref root pullreq)))
    (diff-review-forge--rev-name rev)))

(defvar-keymap diff-review-forge-pullreq-map
  :doc "Keymap for the pull-request in a review's header."
  "RET" #'diff-review-forge-visit
  "<mouse-2>" #'diff-review-forge-visit
  "<follow-link>" 'mouse-face)

(defun diff-review-forge-visit ()
  "Show the pull-request the review's header names, in forge."
  (interactive)
  (forge-topic-setup-buffer
   (or (get-text-property (point) 'diff-review-forge-pullreq)
       (user-error "No pull-request here"))))

(defvar-local diff-review-forge--header nil
  "The header `diff-review-forge-header' last made, as (KEY . HEADER).
Making it asks git about the repository, and a review renders often.")

(defun diff-review-forge--forget ()
  "Forget the header, for `diff-review-load-hook': a refresh asks again."
  (setq diff-review-forge--header nil))

(defun diff-review-forge-header ()
  "The header line naming the review's pull-request, or nil.
For `diff-review-header-functions'.  It is made once per load of the
review: \\<diff-review-mode-map>\\[diff-review-refresh] makes it again, after a forge pull."
  (let ((key (list diff-review--root diff-review--head diff-review--base-name)))
    (if (equal (car diff-review-forge--header) key)
        (cdr diff-review-forge--header)
      (cdr (setq diff-review-forge--header
                 (cons key (diff-review-forge--make-header)))))))

(defun diff-review-forge--make-header ()
  "The header line naming the review's pull-request, or nil."
  (when-let* ((branch diff-review--head)
              (pullreq (ignore-errors (diff-review-forge--pullreq diff-review--root branch))))
    (let* ((state (oref pullreq state))
           (rev (ignore-errors (diff-review-forge--base-ref diff-review--root pullreq)))
           (base (and rev (diff-review-forge--rev-name rev))))
      (concat
       (propertize (format "#%d %s" (oref pullreq number) (oref pullreq title))
                   'face 'link 'mouse-face 'highlight
                   'keymap diff-review-forge-pullreq-map
                   'diff-review-forge-pullreq pullreq
                   'help-echo "RET: show the pull-request")
       (and (not (eq state 'open))
            (propertize (format "  %s" state) 'face 'warning))
       (and (eq state 'open) base (not (equal base diff-review--base-name))
            (propertize (substitute-command-keys
                         (format "  its base is %s: \\<diff-review-mode-map>\\[diff-review-set-base] to review against it"
                                 base))
                        'face 'warning))))))

;;;###autoload
(defun diff-review-forge-pullreq (pullreq)
  "Review PULLREQ's branch against its base, with `diff-review-branch'.
Interactively, the pull-request at point or visited, else one read.  An
existing review of the branch moves to the pull-request's base, its
viewed marks kept.  A branch missing here is fetched from the forge's
remote; one that differs from the pull-request's head is reviewed as it
is here, with a warning."
  (interactive (list (or (forge-current-pullreq)
                         (forge-get-pullreq (forge-read-pullreq "Review pull-request")))))
  (let* ((repo (forge-get-repository pullreq))
         (root (or (forge-get-worktree repo)
                   (user-error "No worktree of %s here" (oref repo name))))
         (branch (or (oref pullreq head-ref)
                     (user-error "The pull-request's branch is deleted")))
         (default-directory root))
    (when (oref pullreq cross-repo-p)
      (user-error "The pull-request is from another repository: no branch here to review"))
    (unless (diff-review--git-maybe "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch))
      (let ((remote (or (oref repo remote) (user-error "No remote for %s" branch))))
        (message "Fetching %s from %s..." branch remote)
        (diff-review--git-at root "fetch" remote
                             (format "refs/heads/%s:refs/heads/%s" branch branch))))
    (let ((here (diff-review--git-at root "rev-parse" (concat "refs/heads/" branch)))
          (head (oref pullreq head-rev)))
      (when (and head (not (equal here head)))
        (message "%s here is at %s, the pull-request's head at %s"
                 branch (substring here 0 10) (substring head 0 (min 10 (length head))))))
    (let* ((rev (diff-review-forge--base-ref root pullreq))
           (base (and rev (diff-review-forge--rev-name rev))))
      (let ((diff-review-base-functions (list (lambda (_root _branch) base))))
        (diff-review-branch branch))
      ;; A review from before the pull-request, or before it was retargeted.
      (when (and base (not (equal base diff-review--base-name)))
        (message "Moving the review from base %s to %s" diff-review--base-name base)
        (diff-review-set-base base)))))

;;;###autoload
(define-minor-mode diff-review-forge-mode
  "Reviews of forge's pull-requests: their base, header and menu entry.
A new review of a branch takes its pull-request's base, the overview's
header names the pull-request, and `/v' in `forge-topic-menu' reviews the
pull-request at point.  Safe to turn on before forge loads."
  :global t
  :group 'diff-review
  (if diff-review-forge-mode
      (progn
        (add-hook 'diff-review-base-functions #'diff-review-forge-base)
        (add-hook 'diff-review-header-functions #'diff-review-forge-header)
        (add-hook 'diff-review-load-hook #'diff-review-forge--forget))
    (remove-hook 'diff-review-base-functions #'diff-review-forge-base)
    (remove-hook 'diff-review-header-functions #'diff-review-forge-header)
    (remove-hook 'diff-review-load-hook #'diff-review-forge--forget))
  (with-eval-after-load 'forge-topic (diff-review-forge--sync-menu)))

(defun diff-review-forge--sync-menu ()
  "Add the menu entry to forge's topic menu, or remove it, per the mode."
  (ignore-errors (transient-remove-suffix 'forge-topic-menu 'diff-review-forge-pullreq))
  (when diff-review-forge-mode
    (transient-append-suffix 'forge-topic-menu 'forge-checkout-this-pullreq
      '("/v" "review" diff-review-forge-pullreq
        :transient nil :inapt-if-not forge-current-pullreq))))

(provide 'diff-review-forge)
;;; diff-review-forge.el ends here
