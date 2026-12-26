#define CAML_INTERNALS
#include "caml/mlvalues.h"
#include "caml/memory.h"
#include "caml/bigarray.h"
#include "caml/fail.h"

/* Reproduce the state left behind when [caml_ba_update_proxy] fails to
   allocate the proxy of a new subarray: a managed bigarray whose [data]
   points inside the parent allocation, flagged [CAML_BA_SUBARRAY], with
   [proxy] still NULL.  Its finalizer must not release the parent's data. */
CAMLprim value caml_test_unproxied_sub(value vparent, value vofs, value vlen)
{
  CAMLparam3(vparent, vofs, vlen);
  CAMLlocal1(res);
  struct caml_ba_array *parent = Caml_ba_array_val(vparent);
  intnat ofs = Long_val(vofs);
  intnat len = Long_val(vlen);
  int elem_size =
    caml_ba_element_size[parent->flags & CAML_BA_KIND_MASK];
  intnat dim[CAML_BA_MAX_NUM_DIMS];

  if (parent->num_dims != 1 || ofs < 0 || len < 0
      || ofs + len > parent->dim[0])
    caml_invalid_argument("caml_test_unproxied_sub");

  dim[0] = len;
  res = caml_ba_alloc((int) (parent->flags | CAML_BA_SUBARRAY), 1,
                      (char *) parent->data + ofs * elem_size, dim);
  /* [res] has proxy NULL, as after a failed [caml_ba_update_proxy] */
  CAMLreturn(res);
}
