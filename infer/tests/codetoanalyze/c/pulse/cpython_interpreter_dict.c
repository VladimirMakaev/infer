/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A CPython extension module that keeps its state in the interpreter
// dictionary. The module's init function stores the module there or fails the
// import, so its other functions only run once the key is present.

#include <stddef.h>

typedef struct _object {
  long ob_refcnt;
} PyObject;
typedef struct _is PyInterpreterState;
typedef struct _ts PyThreadState;
struct PyModuleDef {
  const char* m_name;
  long m_size;
};

PyInterpreterState* PyInterpreterState_Get(void);
PyObject* PyInterpreterState_GetDict(PyInterpreterState* interp);
PyThreadState* Py_NewInterpreter(void);
PyThreadState* PyThreadState_Get(void);
void PyEval_ReleaseThread(PyThreadState* tstate);
void PyEval_AcquireThread(PyThreadState* tstate);
PyObject* PyThreadState_GetDict(void);
int PyDict_ContainsString(PyObject* p, const char* key);
int PyMapping_HasKeyStringWithError(PyObject* o, const char* key);
PyObject* PyObject_CallFunctionObjArgs(PyObject* callable, ...);
int PyMapping_HasKeyString(PyObject* o, const char* key);
PyObject* PyMapping_GetItemString(PyObject* o, const char* key);
int PyMapping_SetItemString(PyObject* o, const char* key, PyObject* v);
PyObject* PyDict_GetItemString(PyObject* p, const char* key);
int PyDict_SetItemString(PyObject* p, const char* key, PyObject* v);
int PyDict_DelItemString(PyObject* p, const char* key);
int PyObject_DelItemString(PyObject* o, const char* key);
void PyDict_Clear(PyObject* p);
void* PyModule_GetState(PyObject* module);
PyObject* PyModule_Create2(struct PyModuleDef* def, int apiver);
PyObject* PyErr_NewException(const char* name, PyObject* base, PyObject* dict);
void PyErr_SetString(PyObject* type, const char* message);
void _Py_Dealloc(PyObject* op);
void external_function(PyObject* object);
void external_slot_function(PyObject** slot);

static inline void Py_INCREF(PyObject* op) { op->ob_refcnt++; }

static inline void Py_DECREF(PyObject* op) {
  if (--op->ob_refcnt == 0) {
    _Py_Dealloc(op);
  }
}

struct module_state {
  PyObject* error;
};

static struct PyModuleDef example_module_def = {"example",
                                                sizeof(struct module_state)};

// NULL only when the interpreter dictionary does not hold the module
struct module_state* get_module_state(void) {
  struct module_state* state = NULL;
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL) {
    Py_INCREF(dict);
    if (PyMapping_HasKeyString(dict, "example_module")) {
      PyObject* module = PyMapping_GetItemString(dict, "example_module");
      if (module != NULL) {
        state = (struct module_state*)PyModule_GetState(module);
        Py_DECREF(module);
      }
    }
    Py_DECREF(dict);
  }
  return state;
}

// the same lookup through the borrowed-reference function
struct module_state* get_module_state_borrowed(void) {
  struct module_state* state = NULL;
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL) {
    PyObject* module = PyDict_GetItemString(dict, "example_module");
    if (module != NULL) {
      state = (struct module_state*)PyModule_GetState(module);
    }
  }
  return state;
}

// latent: NULL only if the module is not in the interpreter dictionary, which
// its import guarantees
int module_function_validates_argument_latent(int x) {
  if (x < 0) {
    PyErr_SetString(get_module_state()->error, "negative");
    return -1;
  }
  return 0;
}

int module_function_borrowed_lookup_latent(int x) {
  if (x < 0) {
    PyErr_SetString(get_module_state_borrowed()->error, "negative");
    return -1;
  }
  return 0;
}

static int check_argument_latent(int x) {
  if (x < 0) {
    PyErr_SetString(get_module_state()->error, "negative");
    return -1;
  }
  return 0;
}

int module_function_through_helper_ok(int x) {
  return check_argument_latent(x);
}

PyObject* PySequence_GetItem(PyObject* o, long i);

// the caller's own NULL test must not decide the module state
int module_function_null_item_in_loop_latent(PyObject* sequence, long n) {
  for (long i = 0; i < n; i++) {
    if (PySequence_GetItem(sequence, i) == NULL) {
      PyErr_SetString(get_module_state()->error, "missing item");
      return -1;
    }
  }
  return 0;
}

// FN: nothing here shows that this runs before the module is stored, so the
// missing state is a condition on the interpreter, as with a C global
int FN_runs_before_the_module_is_stored_bad(void) {
  return get_module_state()->error != NULL;
}

// a module with state, and every call that can fail is checked
PyObject* init_module_stores_then_reads_ok(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL) {
    return NULL;
  }
  PyObject* module = PyModule_Create2(&example_module_def, 1013);
  if (module == NULL) {
    return NULL;
  }
  if (PyMapping_SetItemString(dict, "example_module", module) < 0) {
    Py_DECREF(module);
    return NULL;
  }
  struct module_state* state = get_module_state();
  if (state == NULL) {
    Py_DECREF(module);
    return NULL;
  }
  state->error = PyErr_NewException("example.Error", NULL, NULL);
  return module;
}

// a lookup can fail even right after the module was stored
PyObject* init_reads_state_right_after_store_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL) {
    return NULL;
  }
  PyObject* module = PyModule_Create2(&example_module_def, 1013);
  if (module == NULL ||
      PyMapping_SetItemString(dict, "example_module", module) < 0) {
    return NULL;
  }
  get_module_state()->error = PyErr_NewException("example.Error", NULL, NULL);
  return module;
}

// the init function runs before the module is stored, and stores it
PyObject* PyInit_example(void) {
  PyErr_SetString(get_module_state()->error, "too early");
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  PyObject* module = PyModule_Create2(&example_module_def, 1013);
  if (dict == NULL || module == NULL ||
      PyMapping_SetItemString(dict, "example_module", module) < 0) {
    return NULL;
  }
  return module;
}

// so does any code in a new interpreter
int call_getter_in_new_interpreter_bad(void) {
  if (Py_NewInterpreter() == NULL) {
    return 0;
  }
  return get_module_state()->error != NULL;
}

// the lookup and the dereference in one function
void lookup_then_dereference_bad(void) {
  struct module_state* state = NULL;
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL && PyMapping_HasKeyString(dict, "example_module")) {
    state = (struct module_state*)PyModule_GetState(
        PyMapping_GetItemString(dict, "example_module"));
  }
  PyErr_SetString(state->error, "lookup");
}

// the dictionary exists but may not hold the key
void missing_key_then_dereference_bad(void) {
  struct module_state* state = NULL;
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL) {
    return;
  }
  if (PyMapping_HasKeyString(dict, "example_module")) {
    state = (struct module_state*)PyModule_GetState(
        PyMapping_GetItemString(dict, "example_module"));
  }
  PyErr_SetString(state->error, "lookup");
}

// the lookup can fail after the key was found
int lookup_fails_after_key_found_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || !PyMapping_HasKeyString(dict, "example_module")) {
    return 0;
  }
  PyObject* module = PyMapping_GetItemString(dict, "example_module");
  if (module == NULL) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// a module found in the dictionary can have no state
struct module_state* get_module_state_or_null(void) {
  struct module_state* state = NULL;
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL) {
    PyObject* module = PyDict_GetItemString(dict, "example_module");
    if (module != NULL) {
      struct module_state* found =
          (struct module_state*)PyModule_GetState(module);
      if (found != NULL) {
        state = found;
      }
    }
  }
  return state;
}

int found_module_without_state_bad(void) {
  return get_module_state_or_null()->error != NULL;
}

// the key has just been deleted, so the state is NULL
void deleted_key_then_get_state_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL && PyDict_DelItemString(dict, "example_module") == 0) {
    PyErr_SetString(get_module_state()->error, "deleted");
  }
}

// a successful deletion does not leave the key absent: the destructor of the
// value can store it again
int deleted_key_then_found_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || PyDict_DelItemString(dict, "example_module") != 0) {
    return 0;
  }
  if (PyMapping_HasKeyString(dict, "example_module")) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// and so can a function without a body
int deleted_key_then_dict_escapes_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || PyDict_DelItemString(dict, "example_module") != 0) {
    return 0;
  }
  external_function(dict);
  if (PyMapping_HasKeyString(dict, "example_module")) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

static void delete_module_key(PyObject* dict) {
  PyDict_DelItemString(dict, "example_module");
}

// a deletion in a callee
void helper_deletes_key_then_get_state_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL) {
    delete_module_key(dict);
    PyErr_SetString(get_module_state()->error, "deleted");
  }
}

// a deletion through PyMapping_DelItemString, a macro in some versions
int object_delete_after_store_bad(PyObject* module) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || module == NULL ||
      PyDict_SetItemString(dict, "example_module", module) != 0) {
    return 0;
  }
  if (PyObject_DelItemString(dict, "example_module") != 0) {
    return 0;
  }
  return get_module_state()->error != NULL;
}

// a deletion through a key that is not a literal
int delete_with_key_buffer_bad(PyObject* module) {
  char key[] = {'e', 'x', 'a', 'm', 'p', 'l', 'e', '_',
                'm', 'o', 'd', 'u', 'l', 'e', 0};
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || module == NULL ||
      PyDict_SetItemString(dict, "example_module", module) != 0) {
    return 0;
  }
  if (PyDict_DelItemString(dict, key) != 0) {
    return 0;
  }
  return get_module_state()->error != NULL;
}

// a cleared dictionary
int clear_after_store_bad(PyObject* module) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || module == NULL ||
      PyDict_SetItemString(dict, "example_module", module) != 0) {
    return 0;
  }
  PyDict_Clear(dict);
  if (PyDict_GetItemString(dict, "example_module") == NULL) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int call_getter_after_clear_bad(PyObject* module) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || module == NULL ||
      PyDict_SetItemString(dict, "example_module", module) != 0) {
    return 0;
  }
  PyDict_Clear(dict);
  return get_module_state()->error != NULL;
}

// a store in one interpreter says nothing of another
int different_interpreters_bad(PyInterpreterState* first,
                               PyInterpreterState* second,
                               PyObject* module) {
  if (first == NULL || second == NULL || first == second || module == NULL) {
    return 0;
  }
  PyObject* first_dict = PyInterpreterState_GetDict(first);
  if (first_dict == NULL ||
      PyDict_SetItemString(first_dict, "example_module", module) != 0) {
    return 0;
  }
  PyObject* second_dict = PyInterpreterState_GetDict(second);
  if (second_dict == NULL) {
    return 0;
  }
  if (PyDict_GetItemString(second_dict, "example_module") == NULL) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// lookups do not split: every combination of results stays reachable
int combined_lookups_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL) {
    return 0;
  }
  int found = 0;
  found += 1 * PyMapping_HasKeyString(dict, "option0");
  found += 2 * PyMapping_HasKeyString(dict, "option1");
  found += 4 * PyMapping_HasKeyString(dict, "option2");
  found += 8 * PyMapping_HasKeyString(dict, "option3");
  found += 16 * PyMapping_HasKeyString(dict, "option4");
  found += 32 * PyMapping_HasKeyString(dict, "option5");
  found += 64 * PyMapping_HasKeyString(dict, "option6");
  found += 128 * PyMapping_HasKeyString(dict, "option7");
  found += 256 * PyMapping_HasKeyString(dict, "option8");
  found += 512 * PyMapping_HasKeyString(dict, "option9");
  if (found == 1023) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

static PyObject* user_global;

static PyObject* read_user_global(void) { return user_global; }

// the ghost state has nothing to do with the program's globals
int null_global_after_lookup_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || !PyMapping_HasKeyString(dict, "example_module")) {
    return 0;
  }
  user_global = NULL;
  return read_user_global()->ob_refcnt != 0;
}

// a successful lookup does not hide later bugs of its caller
void null_dereference_after_module_state_bad(void) {
  PyObject* error = get_module_state()->error;
  int* p = NULL;
  *p = error != NULL;
}

// neither does a successful store
void store_then_null_dereference_bad(PyObject* module) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL &&
      PyMapping_SetItemString(dict, "example_module", module) == 0) {
    int* p = NULL;
    *p = 1;
  }
}

// the per-thread dictionary can miss the key on another thread
struct module_state* get_thread_module_state(void) {
  struct module_state* state = NULL;
  PyObject* dict = PyThreadState_GetDict();
  if (dict != NULL && PyMapping_HasKeyString(dict, "example_module")) {
    state = (struct module_state*)PyModule_GetState(
        PyMapping_GetItemString(dict, "example_module"));
  }
  return state;
}

int thread_dictionary_function_bad(int x) {
  if (x < 0) {
    PyErr_SetString(get_thread_module_state()->error, "negative");
    return -1;
  }
  return 0;
}

// a call that can run code of the program, given the dictionary, may delete
// the key
int python_callback_then_get_state_bad(PyObject* callable) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || callable == NULL ||
      PyObject_CallFunctionObjArgs(callable, dict, NULL) == NULL) {
    return 0;
  }
  return get_module_state()->error != NULL;
}

int unresolved_callback_then_get_state_bad(void (*callback)(PyObject*)) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || callback == NULL) {
    return 0;
  }
  callback(dict);
  return get_module_state()->error != NULL;
}

struct callbacks {
  void (*mutate)(PyObject*);
};

int unresolved_field_callback_then_get_state_bad(struct callbacks c) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || c.mutate == NULL) {
    return 0;
  }
  c.mutate(dict);
  return get_module_state()->error != NULL;
}

// also when the call is given where the dictionary is stored
int dict_in_slot_then_get_state_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL) {
    return 0;
  }
  PyObject* slot = dict;
  external_slot_function(&slot);
  return get_module_state()->error != NULL;
}

// keys are the bytes up to the first NUL: this stores the deleted key again
int nul_suffix_store_then_found_bad(PyObject* module) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || module == NULL ||
      PyDict_DelItemString(dict, "example_module") != 0 ||
      PyDict_SetItemString(dict, "example_module\0suffix", module) != 0) {
    return 0;
  }
  if (PyMapping_HasKeyString(dict, "example_module")) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

// a thread state of another interpreter may be attached
int acquire_other_thread_then_get_state_bad(PyThreadState* other) {
  PyThreadState* old = PyThreadState_Get();
  if (other == NULL || other == old) {
    return 0;
  }
  PyEval_ReleaseThread(old);
  PyEval_AcquireThread(other);
  return get_module_state()->error != NULL;
}

// a membership test can fail whatever is known of the key
int contains_string_can_fail_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL && PyDict_ContainsString(dict, "example_module") < 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

int has_key_with_error_can_fail_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict != NULL &&
      PyMapping_HasKeyStringWithError(dict, "example_module") < 0) {
    int* p = NULL;
    return *p;
  }
  return 0;
}

static int optional_payload;

// a key that the init function does not store can be missing in an imported
// module
static int* get_optional_payload(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict && PyDict_GetItemString(dict, "optional_key")) {
    return &optional_payload;
  }
  return NULL;
}

int optional_key_after_store_bad(PyObject* module) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || module == NULL ||
      PyDict_SetItemString(dict, "example_module", module) != 0) {
    return 0;
  }
  return *get_optional_payload();
}

// FN: a lookup of the stored key can still fail for lack of memory, and that
// failure is indistinguishable from the module not being imported
int FN_lookup_fails_after_key_found_in_helper_bad(void) {
  PyObject* dict = PyInterpreterState_GetDict(PyInterpreterState_Get());
  if (dict == NULL || !PyMapping_HasKeyString(dict, "example_module")) {
    return 0;
  }
  return get_module_state_borrowed()->error != NULL;
}
