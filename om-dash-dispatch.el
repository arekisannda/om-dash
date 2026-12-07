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

;; Transient menu `om-dash-dispatch' of om-dash commands, like
;; `magit-dispatch': arguments on top, then commands grouped in
;; columns.  `om-dash-mode' binds it to `om-dash-mode-prefix-key'.
;;
;; Arguments are read by commands with `om-dash--dispatch-switch-p'.
;; Called without the menu (e.g. with M-x), commands use the value of
;; the menu that was set or saved (C-x s / C-x C-s in the menu), or no
;; arguments.

;;; Code:

(require 'transient)

(defun om-dash--dispatch-switch-p (switch)
  "Return non-nil if SWITCH (e.g. “--no-confirm“) of `om-dash-dispatch' is on.
See `transient-args' for the value used when the menu is not active."
  (transient-arg-value switch (transient-args 'om-dash-dispatch)))

;;;###autoload (autoload 'om-dash-dispatch "om-dash-dispatch" nil t)
(transient-define-prefix om-dash-dispatch ()
  "Invoke an om-dash command from a menu.
Forge commands work on the item of the table row at point."
  ["Arguments"
   ("-n" "Don't confirm creation" "--no-confirm")
   ("-p" "Delete item permanently" "--permanent")]
  [["Item"
    ("s" "Set field" om-dash-forge-set-field)
    ("p" "Set parent" om-dash-forge-set-parent)
    ("e" "Edit body" om-dash-forge-edit-body)
    ("c" "Convert draft" om-dash-forge-convert-draft)
    ("d" "Delete item" om-dash-forge-delete-item)]
   ["Create"
    ("n" "Item" om-dash-forge-create-item)
    ("N" "Draft" om-dash-forge-create-draft)]
   ["Milestone"
    ("M" "Create" om-dash-forge-create-milestone)
    ("m" "Edit" om-dash-forge-edit-milestone)
    ("D" "Delete" om-dash-forge-delete-milestone)]
   ["Help"
    ("?" "Reference" om-dash-help)]])

(provide 'om-dash-dispatch)
;;; om-dash-dispatch.el ends here
