# Makefile for XEtla

# This file is part of XEmacs.

# XEmacs is free software; you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the
# Free Software Foundation; either version 2, or (at your option) any
# later version.

# XEmacs is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
# FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
# for more details.

# You should have received a copy of the GNU General Public License
# along with XEmacs; see the file COPYING.  If not, write to
# the Free Software Foundation, Inc., 59 Temple Place - Suite 330,
# Boston, MA 02111-1307, USA.

VERSION = 1.04
AUTHOR_VERSION = steve@eicq.org--2005/xetla--main--1.1--version-0
MAINTAINER = Steve Youngs <steve@youngs.au.com>
PACKAGE = xetla
PKG_TYPE = regular
REQUIRES = ediff xemacs-base jde mail-lib dired prog-modes
CATEGORY = standard

ELCS = \
	ewoc.elc          \
	xetla-version.elc \
	xetla-browse.elc  \
	xetla-core.elc    \
	xetla-defs.elc    \
	xetla-tips.elc    \
	xetla.elc

# XEtla can use Gnus, but it is optional.  So instead of making Gnus a
# dependency of XEtla, just put the Gnus directory into the load-path
# to avoid byte-compiler warnings. --SY.
PRELOADS = -eval \("push \"../gnus/lisp\" load-path"\)

include ../../XEmacs.rules
