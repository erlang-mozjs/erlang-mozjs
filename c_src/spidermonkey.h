// SPDX-FileCopyrightText: 2009-2010 Basho Technologies
// SPDX-FileCopyrightText: 2020-2026 Peter Lemenkov <lemenkov@gmail.com>
// SPDX-License-Identifier: Apache-2.0

#ifndef SPIDERMONKEY_INTERFACE_H
#define SPIDERMONKEY_INTERFACE_H

#include <jsapi.h>

#include <optional>
#include <string>
#include <string_view>

class spidermonkey_state
{
  public:
    int branch_count = 0;
    bool terminate = false;
    bool error = false;
    void replace_error(std::string_view m = "undefined error", unsigned int l = 0,
                       std::string_view os = "<unknown>");
    void reset_error();
    std::string error_to_json() const;

  private:
    unsigned int lineno = 0;
    std::string msg;
    std::string offending_source;
};

class spidermonkey_vm
{
  public:
    JSContext* context;
    JS::PersistentRootedObject global;

    spidermonkey_vm(size_t thread_stack, uint32_t heap_size);
    ~spidermonkey_vm();

    // Erlang binaries are not null-terminated, so the source and file name are
    // passed as string_views with explicit lengths.
    bool sm_eval(std::string_view filename, std::string_view code,
                 std::optional<std::string>* output, int handle_retval);
    void sm_stop();

  private:
    void check_js_exception();
};

#endif // SPIDERMONKEY_INTERFACE_H
