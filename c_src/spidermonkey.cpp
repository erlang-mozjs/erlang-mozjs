/* author Kevin Smith <ksmith@basho.com>
   copyright 2009-2010 Basho Technologies

   SPDX-FileCopyrightText: 2009-2010 Basho Technologies
   SPDX-FileCopyrightText: 2020-2026 Peter Lemenkov <lemenkov@gmail.com>
   SPDX-License-Identifier: Apache-2.0 */

#include <cstring>
#include <ctime>
#include <fcntl.h>
#include <memory>
#include <new>
#include <sys/stat.h>
#include <unistd.h>

#include <js/CompilationAndEvaluation.h>
#include <js/ContextOptions.h>
#include <js/Conversions.h>
#include <js/Initialization.h>
#include <js/SourceText.h>
#include <js/Warnings.h>
#include <jsapi.h>

#include "spidermonkey.h"

/* Escape a UTF-8 string for embedding into a JSON string literal.  Control
   characters below 0x20 are not legal in JSON strings, so they are escaped
   too, even though some parsers accept them raw. */
static void json_escape(std::string& out, const std::string& in)
{
    static const char hex[] = "0123456789abcdef";
    for (const unsigned char c : in)
    {
        switch (c)
        {
        case '"':
            out += "\\\"";
            break;
        case '\\':
            out += "\\\\";
            break;
        case '\b':
            out += "\\b";
            break;
        case '\f':
            out += "\\f";
            break;
        case '\n':
            out += "\\n";
            break;
        case '\r':
            out += "\\r";
            break;
        case '\t':
            out += "\\t";
            break;
        default:
            if (c < 0x20)
            {
                out += "\\u00";
                out += hex[(c >> 4) & 0x0f];
                out += hex[c & 0x0f];
            }
            else
            {
                out += static_cast<char>(c);
            }
            break;
        }
    }
}

/* The class of the global object. */
static constexpr JSClass global_class = {"global", JSCLASS_GLOBAL_FLAGS,
                                         &JS::DefaultGlobalClassOps};

void on_error(JSContext* context, JSErrorReport* report)
{
    if (!report->isWarning())
    {
        auto* state =
            static_cast<spidermonkey_state*>(JS_GetContextPrivate(context));
        /* report->linebuf() returns const char16_t* in mozjs 115+;
           casting to (char*) is undefined behaviour.  Use a safe
           placeholder instead. */
        state->replace_error(report->message().c_str(), report->lineno,
                             "<source unavailable>");
        JS_SetContextPrivate(context, state);
    }
}

bool on_branch(JSContext* context)
{
    bool return_value = true;
    auto* state = static_cast<spidermonkey_state*>(JS_GetContextPrivate(context));
    state->branch_count++;

    if (state->terminate)
    {
        JS_GC(context);
        return_value = false;
    }
    else if (state->branch_count == 550)
    {
        JS_GC(context);
        state->branch_count = 0;
    }
    else if (state->branch_count % 100 == 0)
    {
        JS_MaybeGC(context);
    }

    JS_SetContextPrivate(context, state);
    return return_value;
}

bool js_log(JSContext* cx, unsigned argc, JS::Value* vp)
{
    JS::CallArgs args = JS::CallArgsFromVp(argc, vp);

    if (argc != 2)
    {
        args.rval().setBoolean(false);
    }
    else
    {
        JS::RootedString file_str(cx, JS::ToString(cx, args[0]));
        if (!file_str)
        {
            args.rval().setBoolean(false);
            return true;
        }
        JS::UniqueChars filename(JS_EncodeStringToUTF8(cx, file_str));
        if (!filename)
        {
            args.rval().setBoolean(false);
            return true;
        }

        JS::RootedString out_str(cx, JS::ToString(cx, args[1]));
        if (!out_str)
        {
            args.rval().setBoolean(false);
            return true;
        }
        JS::UniqueChars output(JS_EncodeStringToUTF8(cx, out_str));
        if (!output)
        {
            args.rval().setBoolean(false);
            return true;
        }

        int raw_fd = open(filename.get(), O_RDWR | O_CREAT | O_APPEND, S_IRUSR | S_IWUSR);
        if (raw_fd < 0)
        {
            args.rval().setBoolean(false);
            return true;
        }

        FILE* raw_file = fdopen(raw_fd, "a+");
        if (!raw_file)
        {
            close(raw_fd);
            args.rval().setBoolean(false);
            return true;
        }
        std::unique_ptr<FILE, int (*)(FILE*)> fd(raw_file, &fclose);

        struct tm tmp;
        time_t t = time(nullptr);
        if (localtime_r(&t, &tmp) == nullptr)
        {
            args.rval().setBoolean(false);
            return true;
        }

        fprintf(fd.get(), "%02d/%02d/%04d (%02d:%02d:%02d): ", tmp.tm_mon + 1, tmp.tm_mday,
                tmp.tm_year + 1900, tmp.tm_hour, tmp.tm_min, tmp.tm_sec);
        fwrite(output.get(), 1, strlen(output.get()), fd.get());
        fwrite("\n", 1, 1, fd.get());

        args.rval().setBoolean(true);
    }
    return true;
}

void spidermonkey_state::replace_error(std::string_view m, unsigned int l, std::string_view os)
{
    msg.assign(m);
    lineno = l;
    offending_source.assign(os);
    error = true;
}

void spidermonkey_state::reset_error()
{
    error = false;
    lineno = 0;
    msg.clear();
    offending_source.clear();
}

std::string spidermonkey_state::error_to_json() const
{
    std::string json;
    json.reserve(msg.length() + offending_source.length() + 32);
    json += "{\"lineno\": ";
    json += std::to_string(lineno);
    json += ", \"message\": \"";
    json_escape(json, msg);
    json += "\", \"source\": \"";
    json_escape(json, offending_source);
    json += "\"}";

    return json;
}

spidermonkey_vm::spidermonkey_vm(size_t thread_stack, uint32_t heap_size)
    : context(nullptr), global()
{

/* Bytes to allocate before GC */
#define MAX_GC_SIZE 1024 * 1024

    /* Allocate before the context exists, so a bad_alloc here cannot leak a
       SpiderMonkey context: the constructor has nothing to undo yet. */
    std::unique_ptr<spidermonkey_state> state(new spidermonkey_state());

    context = JS_NewContext(MAX_GC_SIZE);
    if (!context)
        throw std::bad_alloc();

    JS::InitSelfHostedCode(context);

    JS_SetNativeStackQuota(context, thread_stack);
    JS_SetGCParameter(context, JSGC_MAX_BYTES, heap_size);

    JS::ContextOptionsRef(context).setAsmJS(true);

    JS_SetGlobalJitCompilerOption(context, JSJitCompilerOption::JSJITCOMPILER_ION_ENABLE, true);
    JS_SetGlobalJitCompilerOption(context, JSJitCompilerOption::JSJITCOMPILER_BASELINE_ENABLE,
                                  true);

    JS::RealmOptions options;

    JS::RootedObject g(context, JS_NewGlobalObject(context, &global_class, nullptr,
                                                   JS::FireOnNewGlobalHook, options));
    if (!g)
    {
        /* global is not rooted yet, so the context can be released safely. */
        JS_DestroyContext(context);
        context = nullptr;
        throw std::bad_alloc();
    }
    this->global.init(context, g);

    JSAutoRealm ar(context, g);

    /*
     * JS_InitReflectParse and JS_DefineDebuggerObject were available in
     * older SpiderMonkey versions but have been removed. They are not
     * essential for erlang-mozjs's use case (eval/call only).
     */

    JS::SetWarningReporter(context, on_error);
    JS_AddInterruptCallback(context, on_branch);
    JS_SetContextPrivate(context, state.release());
    JS_DefineFunction(context, g, "ejsLog", js_log, 0, 0);
}

spidermonkey_vm::~spidermonkey_vm()
{
    auto* state = static_cast<spidermonkey_state*>(JS_GetContextPrivate(this->context));
    JS_SetContextPrivate(this->context, nullptr);

    delete state;

    this->global.reset();
    JS_DestroyContext(this->context);
}

void spidermonkey_vm::sm_stop()
{
    auto* state = static_cast<spidermonkey_state*>(JS_GetContextPrivate(this->context));
    state->terminate = true;
    JS_SetContextPrivate(this->context, state);

    /* Request interrupt callback immediately. This call is thread-safe. */
    JS_RequestInterruptCallback(this->context);
}

bool spidermonkey_vm::sm_eval(std::string_view filename, std::string_view code,
                              std::optional<std::string>* output, int handle_retval)
{
    JSAutoRealm ar(this->context, this->global);

    auto* state = static_cast<spidermonkey_state*>(JS_GetContextPrivate(this->context));
    state->reset_error();

    /* CompileOptions only keeps the pointer, so the file name has to stay
       alive until the compilation is done. */
    std::string filename_storage(filename);
    JS::CompileOptions options(this->context);
    options.setFileAndLine(filename_storage.c_str(), 1);

    JS::SourceText<mozilla::Utf8Unit> source;
    if (!source.init(this->context, code.data(), code.size(), JS::SourceOwnership::Borrowed))
    {
        return false;
    }

    JS::RootedScript script(this->context, JS::Compile(this->context, options, source));
    if (!script)
    {
        this->check_js_exception();
        if (!state->error)
        {
            /* check_js_exception didn't capture a structured error.
               In some SpiderMonkey versions, compile errors are reported
               via the WarningReporter callback without setting a pending
               exception.  Synthesize a fallback. */
            state->replace_error("compilation failed", 0, "<unknown>");
        }
        *output = state->error_to_json();
        return false;
    }

    JS::RootedValue result(this->context);
    bool exec_ok = JS_ExecuteScript(this->context, script, &result);
    if (!exec_ok)
        this->check_js_exception();
    if (state->error)
    {
        *output = state->error_to_json();
        return false;
    }

    /* If execution failed but check_js_exception didn't capture a
       structured error, synthesize a fallback — don't fall through
       to the success path with an undefined result value.
       Exception: if the script was interrupted via sm_stop(), let it
       fall through so handle_retval produces "undefined" which the
       Erlang side maps to {error, mozjs_script_interrupted}. */
    if (!exec_ok && !state->terminate)
    {
        state->replace_error("script execution failed", 0, "<unknown>");
        *output = state->error_to_json();
        return false;
    }

    if (handle_retval)
    {
        JS::RootedString str(this->context, JS::ToString(this->context, result));
        if (!str)
        {
            /* ToString leaves the exception from a throwing toString() pending.
               Capture and clear it, or it would be reported as the error of a
               later evaluation. */
            this->check_js_exception();
            if (!state->error)
                state->replace_error("could not convert the result to a string", 0, "<unknown>");
            *output = state->error_to_json();
            return false;
        }

        JS::UniqueChars buf(JS_EncodeStringToUTF8(this->context, str));
        if (!buf)
        {
            this->check_js_exception();
            if (!state->error)
                state->replace_error("could not encode the result as UTF-8", 0, "<unknown>");
            *output = state->error_to_json();
            return false;
        }

        output->emplace(buf.get());
    }

    return true;
}

void spidermonkey_vm::check_js_exception()
{
    if (JS_IsExceptionPending(this->context))
    {
        JS::RootedValue exception_v(this->context);
        JS_GetPendingException(this->context, &exception_v);
        JS_ClearPendingException(this->context);

        if (exception_v.isObject())
        {
            JS::RootedObject exception(this->context, &exception_v.toObject());
            JSErrorReport* report = JS_ErrorFromException(this->context, exception);
            if (report)
            {
                auto* state =
                    static_cast<spidermonkey_state*>(JS_GetContextPrivate(this->context));
                state->replace_error(report->message().c_str(), report->lineno,
                                     "<exception>");
                JS_SetContextPrivate(this->context, state);
                return;
            }
        }

        /* Exception is not a standard Error object (e.g. throw("string"))
           or JS_ErrorFromException returned null (user-created Error).
           Stringify the exception value — safe now that we cleared the
           pending exception above. */
        JS::RootedString str(this->context, JS::ToString(this->context, exception_v));
        if (str)
        {
            JS::UniqueChars buf(JS_EncodeStringToUTF8(this->context, str));
            if (buf)
            {
                auto* state =
                    static_cast<spidermonkey_state*>(JS_GetContextPrivate(this->context));
                state->replace_error(buf.get(), 0, "<thrown>");
                JS_SetContextPrivate(this->context, state);
            }
        }
    }
}
