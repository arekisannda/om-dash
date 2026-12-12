;;; om-dash-dispatch.el --- om-dash: transient menu of commands -*- lexical-binding: t -*-

;; Copyright (C) 2024 Victor Gaydov and contributors

;;; License:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Transient menus of om-dash commands, like `magit-dispatch': the
;; top menu `om-dash-dispatch' has item commands and opens the menus
;; `om-dash-create' (n) and `om-dash-milestone' (m), each with its own
;; arguments on top.  `om-dash-mode' binds `om-dash-dispatch' to
;; `om-dash-mode-prefix-key'.
;;
;; Arguments are read by commands with `om-dash--dispatch-arg'.
;; Called without the menu (e.g. with M-x), commands use the value of
;; the menu that was set or saved (C-x s / C-x C-s in the menu), or no
;; arguments.

;;; Code:

(require 'transient)

(defun om-dash--dispatch-arg (prefix arg)
  "Return value of ARG (e.g. “--no-confirm“, “--repo=“) of menu PREFIX.
For a switch, non-nil if it's on; for an option (ending with “=“), its
value or nil.  See `transient-args' for the value used when PREFIX is
not active."
  (transient-arg-value arg (transient-args prefix)))

;;;###autoload (autoload 'om-dash-create "om-dash-dispatch" nil t)
(transient-define-prefix om-dash-create ()
  "Create an item from the new table row at point (or rows in region)."
  ["Arguments"
   ("-n" "Don't confirm" "--no-confirm")]
  ["Create"
   ("n" "Item" om-dash-forge-create-item)
   ("N" "Draft" om-dash-forge-create-draft)])

;;;###autoload (autoload 'om-dash-milestone "om-dash-dispatch" nil t)
(transient-define-prefix om-dash-milestone ()
  "Create, edit or delete a milestone."
  ["Arguments"
   ("-n" "Don't confirm (create, edit)" "--no-confirm")
   ("-r" "Repository" "--repo=" :prompt "Repository (owner/name): ")]
  ["Milestone"
   ("n" "Create" om-dash-forge-create-milestone)
   ("e" "Edit" om-dash-forge-edit-milestone)
   ("x" "Delete" om-dash-forge-delete-milestone)])

;;;###autoload (autoload 'om-dash-dispatch "om-dash-dispatch" nil t)
(transient-define-prefix om-dash-dispatch ()
  "Invoke an om-dash command from a menu.
Forge commands work on the item of the table row at point."
  ["Arguments"
   ("-p" "Delete item permanently" "--permanent")]
  [["Item"
    ("i" "Set field" om-dash-forge-set-field)
    ("p" "Set parent" om-dash-forge-set-parent)
    ("I" "Edit body" om-dash-forge-edit-body)
    ("c" "Convert draft" om-dash-forge-convert-draft)
    ("x" "Delete item" om-dash-forge-delete-item)]
   ["Menus"
    ("n" "Create" om-dash-create)
    ("m" "Milestone" om-dash-milestone)]
   ["Help"
    ("?" "Reference" om-dash-help)]])

(provide 'om-dash-dispatch)
;;; om-dash-dispatch.el ends here
