;;; org-live-themes.el --- Built-in themes for org-live  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Aaron Cooley

;; Author: Aaron Cooley <249181753+apcooley@users.noreply.github.com>
;; Maintainer: Aaron Cooley <249181753+apcooley@users.noreply.github.com>
;; Version: 0.1.0
;; Keywords: convenience, hypermedia, outlines
;; URL: https://github.com/apcooley/org-live

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Built-in themes shipped with org-live: `readtheorg', `bigblow',
;; `plain', `bare'.  Registered automatically when this file is loaded.
;;
;; See the org-live commentary for CDN/network caveats applicable to
;; the `readtheorg' and `bigblow' themes.

;;; Code:

(require 'org-live)

(defconst org-live-themes--readtheorg-head
  (concat
   "<link rel='stylesheet' href='https://fniessen.github.io/org-html-themes/src/readtheorg_theme/css/htmlize.css'/>\n"
   "<link rel='stylesheet' href='https://fniessen.github.io/org-html-themes/src/readtheorg_theme/css/readtheorg.css'/>\n"
   "<script src='https://code.jquery.com/jquery-3.6.0.min.js'></script>\n"
   "<script src='https://cdn.jsdelivr.net/npm/bootstrap@3.4.1/dist/js/bootstrap.min.js'></script>\n"
   "<script src='https://fniessen.github.io/org-html-themes/src/lib/js/jquery.stickytableheaders.min.js'></script>\n"
   "<script src='https://fniessen.github.io/org-html-themes/src/readtheorg_theme/js/readtheorg.js'></script>\n")
  "ReadTheOrg base theme assets.")

(defconst org-live-themes--bigblow-head
  (concat
   "<link rel='stylesheet' href='https://fniessen.github.io/org-html-themes/src/bigblow_theme/css/htmlize.css'/>\n"
   "<link rel='stylesheet' href='https://fniessen.github.io/org-html-themes/src/bigblow_theme/css/bigblow.css'/>\n"
   "<link rel='stylesheet' href='https://fniessen.github.io/org-html-themes/src/bigblow_theme/css/hideshow.css'/>\n"
   "<script src='https://code.jquery.com/jquery-3.6.0.min.js'></script>\n"
   "<script src='https://fniessen.github.io/org-html-themes/src/lib/js/jquery.stickytableheaders.min.js'></script>\n"
   "<script src='https://fniessen.github.io/org-html-themes/src/bigblow_theme/js/bigblow.js'></script>\n"
   "<script src='https://fniessen.github.io/org-html-themes/src/bigblow_theme/js/hideshow.js'></script>\n")
  "Bigblow base theme assets.")

(org-live-register-theme 'readtheorg
                         :head-string org-live-themes--readtheorg-head
                         :description "ReadTheOrg: sticky sidebar TOC, modern fonts.")

(org-live-register-theme 'bigblow
                         :head-string org-live-themes--bigblow-head
                         :description "Bigblow: collapsible body headings, dashboard hotkeys.")

(org-live-register-theme 'plain
                         :default t
                         :description "Org's built-in stylesheet and scripts.")

(org-live-register-theme 'bare
                         :head-string ""
                         :description "No styling: bare HTML.")

(provide 'org-live-themes)

;;; org-live-themes.el ends here
