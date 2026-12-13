#include <condition_variable>
#include <mutex>
#include <pthread.h>

#include "mlffi.h"
#include "runtime.h"

// QuickJS stops runaway recursion by comparing the stack pointer to a limit. The limit must be
// inside the real stack of the thread that runs the JS code. If the real stack ends first, the
// process gets a SIGSEGV instead of a JS "stack overflow" exception.
// Default thread stacks are small and differ per platform (musl: 128KB, macOS: 512KB), and the
// recursive TypeScript parser needs about 1KB of native stack for each JS call.
// So JS code only runs on JSWorker threads, which have a stack size that we choose.
static const size_t JS_THREAD_STACK_SIZE { 8 * 1024 * 1024 };
// The remainder is for native code that runs between two QuickJS stack checks
static const size_t JS_MAX_STACK_SIZE { JS_THREAD_STACK_SIZE - 256 * 1024 };

// From Lwt (lwt_unix.h): makes the Lwt main loop run the handler of a notification.
// Any thread can call it.
extern "C" void lwt_unix_send_notification(intnat id);

// UTF-8 strings owned by the JS runtime of `ctx`.
// The JS thread fills them, then the OCaml thread copies them straight into OCaml strings.
struct JSStrings {
  JSContext* ctx { nullptr };
  vector<pair<const char*, size_t>> items {};

  void clear() {
    for (const auto& item : items) {
      JS_FreeCString(ctx, item.first);
    }
    items.clear();
  }
};

// One call of a JS extraction function
struct Extraction {
  // Inputs
  string code {};
  string fn_name {};
  // The Lwt notification to send at the end of the extraction
  intnat notification {};

  // Outputs
  // Not empty if the extraction failed
  string error {};
  JSStrings strings {};
  JSStrings possible_scripts {};
};

// Returns an error message, or an empty string on success
static string init_context(JSContext*& out) {
  JSRuntime* rt { JS_NewRuntime() };
  if (!rt) {
    return "JS_NewRuntime failure";
  }
  JS_SetMaxStackSize(rt, JS_MAX_STACK_SIZE);

  JSContext* ctx { JS_NewContext(rt) };
  if (!ctx) {
    JS_FreeRuntime(rt);
    return "JS_NewContext failure";
  }
  JSValue bc { JS_ReadObject(ctx, qjsc_runtime, qjsc_runtime_size, JS_READ_OBJ_BYTECODE) };
  JSValue ret_val { JS_EvalFunction(ctx, bc) };

  if (JS_IsException(ret_val)) {
    string error { stringify_exn(ctx) };
    JS_FreeValue(ctx, ret_val);
    JS_FreeContext(ctx);
    JS_FreeRuntime(rt);
    return error;
  }
  JS_FreeValue(ctx, ret_val);
  out = ctx;
  return {};
}

// Returns an error message, or an empty string on success
static string read_string_array(JSContext* const ctx, JSValueConst jspair, const char* const key, JSStrings& out) {
  JSValue jsarray { JS_GetPropertyStr(ctx, jspair, key) };
  JSValue prop_len { JS_GetPropertyStr(ctx, jsarray, "length") };
  string error {};
  int64_t len {};
  if (JS_ToInt64(ctx, &len, prop_len)) {
    error = "Could not get results length, please report this bug.";
  } else {
    out.ctx = ctx;
    out.items.reserve(len);
    for (int64_t i { 0 }; i < len; i++) {
      JSValue prop_str { JS_GetPropertyUint32(ctx, jsarray, i) };
      size_t str_len {};
      const char* str { JS_ToCStringLen(ctx, &str_len, prop_str) };
      JS_FreeValue(ctx, prop_str);
      if (!str) {
        error = stringify_exn(ctx);
        break;
      }
      out.items.emplace_back(str, str_len);
    }
  }

  JS_FreeValue(ctx, prop_len);
  JS_FreeValue(ctx, jsarray);
  return error;
}

static void run_extraction(JSContext* const ctx, Extraction& extraction) {
  const string& code { extraction.code };
  JSValue code_val { JS_NewStringLen(ctx, code.c_str(), code.length()) };
  JSValue global_obj { JS_GetGlobalObject(ctx) };
  JSValue fun { JS_GetPropertyStr(ctx, global_obj, extraction.fn_name.c_str()) };
  JSValue ret_val { JS_Call(ctx, fun, JS_NULL, 1, &code_val) };
  JS_FreeValue(ctx, fun);
  JS_FreeValue(ctx, global_obj);
  JS_FreeValue(ctx, code_val);

  if (JS_IsException(ret_val)) {
    extraction.error = stringify_exn(ctx);
  } else {
    extraction.error = read_string_array(ctx, ret_val, "strings", extraction.strings);
    if (extraction.error.empty()) {
      extraction.error = read_string_array(ctx, ret_val, "possibleScripts", extraction.possible_scripts);
    }
  }
  JS_FreeValue(ctx, ret_val);
}

// A JS context and its thread. All the JS code of the context runs on that thread.
class JSWorker {
  mutex mtx {};
  condition_variable cv {};
  // Protected by `mtx`
  bool initialized { false };
  string init_error {};
  bool posted { false };

  void run() {
    JSContext* ctx { nullptr };
    string error { init_context(ctx) };
    {
      lock_guard<mutex> lock { mtx };
      init_error = std::move(error);
      initialized = true;
    }
    cv.notify_all();
    if (!ctx) {
      return;
    }
    for (;;) {
      {
        unique_lock<mutex> lock { mtx };
        cv.wait(lock, [this] { return posted; });
        posted = false;
      }
      run_extraction(ctx, extraction);
      lwt_unix_send_notification(extraction.notification);
    }
  }

public:
  // The OCaml thread and the JS thread use it in turns. The OCaml thread writes the inputs, then
  // calls `post`. From there the JS thread owns it, until it sends the notification.
  Extraction extraction {};

  // Starts the thread, which then creates the context
  JSWorker() {
    pthread_attr_t attr;
    pthread_attr_init(&attr);
    pthread_attr_setstacksize(&attr, JS_THREAD_STACK_SIZE);
    pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
    auto start = [](void* self) -> void* {
      static_cast<JSWorker*>(self)->run();
      return nullptr;
    };
    pthread_t thread;
    if (pthread_create(&thread, &attr, start, this)) {
      init_error = "Could not start a JS thread";
      initialized = true;
    }
    pthread_attr_destroy(&attr);
  }

  // Waits for the context. Returns an error message, or an empty string on success.
  const string& wait_init() {
    unique_lock<mutex> lock { mtx };
    cv.wait(lock, [this] { return initialized; });
    return init_error;
  }

  // Makes the JS thread run `extraction`. Does not wait. Needs a successful `wait_init`.
  void post() {
    {
      lock_guard<mutex> lock { mtx };
      posted = true;
    }
    cv.notify_all();
  }
};

// Never freed: the threads use their worker until the process exits
static vector<JSWorker*> workers;

extern "C"
value stub_init_contexts(value v_num_threads)
{
  CAMLparam1(v_num_threads);
  CAMLlocal2(v_ret, v_field);
  int num_threads { Int_val(v_num_threads) };

  caml_enter_blocking_section();

  // All the workers start before the first wait, so that the contexts initialize in parallel
  workers.reserve(num_threads);
  for (int i { 0 }; i < num_threads; i++) {
    workers.push_back(new JSWorker {});
  }
  string error {};
  for (JSWorker* const worker : workers) {
    const string& init_error { worker->wait_init() };
    if (error.empty()) {
      error = init_error;
    }
  }

  caml_leave_blocking_section();

  if (!error.empty()) {
    CAMLreturn (v_error_of_string(v_ret, v_field, error));
  }

  CAMLreturn (v_ok_of_v(v_ret, Val_unit));
}

// Returns at once. The JS thread of the context sends the Lwt notification at the end of the
// extraction: stub_extract_finish then gives the result.
extern "C"
value stub_extract_start(value v_id, value v_code, value v_fn_name, value v_notification)
{
  CAMLparam4(v_id, v_code, v_fn_name, v_notification);
  JSWorker* const worker { workers[Int_val(v_id)] };
  Extraction& extraction { worker->extraction };
  extraction.code.assign(String_val(v_code), caml_string_length(v_code));
  extraction.fn_name.assign(String_val(v_fn_name), caml_string_length(v_fn_name));
  extraction.notification = Long_val(v_notification);
  worker->post();

  CAMLreturn (Val_unit);
}

static value v_of_js_strings(const JSStrings& strings) {
  CAMLparam0();
  CAMLlocal2(v_array, v_str);
  size_t len { strings.items.size() };
  v_array = caml_alloc(len, 0);
  for (size_t i { 0 }; i < len; i++) {
    v_str = caml_alloc_initialized_string(strings.items[i].second, strings.items[i].first);
    Store_field(v_array, i, v_str);
  }
  CAMLreturn (v_array);
}

extern "C"
value stub_extract_finish(value v_id)
{
  CAMLparam1(v_id);
  CAMLlocal4(v_ret, v_field, v_arr1, v_arr2);
  Extraction& extraction { workers[Int_val(v_id)]->extraction };

  if (extraction.error.empty()) {
    v_arr1 = v_of_js_strings(extraction.strings);
    v_arr2 = v_of_js_strings(extraction.possible_scripts);
    // Tuple2
    v_field = caml_alloc_small(2, 0);
    Field(v_field, 0) = v_arr1;
    Field(v_field, 1) = v_arr2;
    v_ret = v_ok_of_v(v_ret, v_field);
  } else {
    v_ret = v_error_of_string(v_ret, v_field, extraction.error);
  }
  extraction.strings.clear();
  extraction.possible_scripts.clear();

  CAMLreturn (v_ret);
}
