/*
 * Copyright 2007-2010 Savonet team
 *
 * This file is part of ocaml-ladspa.
 *
 * ocaml-ladspa is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * ocaml-ladspa is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with ocaml-ladspa; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
 */

#include <caml/misc.h>
#include <caml/mlvalues.h>

#include "ocaml_ladspa_config.h"

#ifdef HAS_LADSPA
#include <ladspa.h>
#else
#include "ladspa.h"
#endif

typedef struct {
  const LADSPA_Descriptor *descr;
  LADSPA_Handle handle;
  LADSPA_Data *control_data;
  value *vbuf;
} ladspa_instance;

#define Instance_val(v) (*((ladspa_instance **)Data_custom_val(v)))

#define LADSPA_descr_val(v)                                                    \
  (*((const LADSPA_Descriptor **)Data_abstract_val(v)))

static inline value value_of_ladspa_descr(value ret,
                                          const LADSPA_Descriptor *d) {
  ret = caml_alloc(1, Abstract_tag);
  LADSPA_descr_val(ret) = d;
  return ret;
}
