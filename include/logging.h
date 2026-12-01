/**
 * @file logging.h
 * @ingroup f_core
 * @author Daan van Vugt
 * @brief This file was taken from the flogging library (https://github.com/DaanVanVugt/flogging).
 * @details Include this header in preprocessed Fortran source that uses mo_logging.
 * Macros expand to conditional WRITE statements. Pass a Fortran format specifier
 * as format and follow the macro call with the items to write. A plain message
 * omits the severity label. In MPI builds, root selects rank zero and core selects
 * the rank supplied by the caller.
 * @see mo_logging
 * @version 0.1
 * @date 2022-09-08
 *
 * @copyright This file was originally published under the MIT license.
 *
 * Copyright (c) 2016 Daan van Vugt
 *
 * Permission is hereby granted, free of charge, to any person
 * obtaining a copy of this software and associated documentation
 * files (the "Software"), to deal in the Software without
 * restriction, including without limitation the rights to use,
 * copy, modify, merge, publish, distribute, sublicense, and/or sell
 * copies of the Software, and to permit persons to whom the
 * Software is furnished to do so, subject to the following
 * conditions:
 *
 * The above copyright notice and this permission notice shall be
 * included in all copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
 * EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES
 * OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
 * HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
 * WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
 * OTHER DEALINGS IN THE SOFTWARE.
 */

/* The lines below have little spacing to ease the fortran line-length requirements */

/* Log level constants */
/** @brief Fatal severity, the highest priority. */
#define LOG_LEVEL_FATAL_DEF 1
/** @brief Error severity. */
#define LOG_LEVEL_ERROR_DEF 2
/** @brief Warning severity. */
#define LOG_LEVEL_WARN_DEF 3
/** @brief Informational severity. */
#define LOG_LEVEL_INFO_DEF 4
/** @brief Debug severity. */
#define LOG_LEVEL_DEBUG_DEF 5
/** @brief Trace severity. */
#define LOG_LEVEL_TRACE_DEF 6
/** @brief Subtrace severity, the most detailed level. */
#define LOG_LEVEL_SUBTRACE_DEF 7

/** @brief Write an unscoped message at the supplied severity. */
#define log_write(level,format) if(logp(level))write(logu(level),format)logl(level,__FILE__,__LINE__),
/** @brief Write an unscoped plain message at the supplied severity. */
#define log_plain(level,format) if(logp(level))write(logu(level),format)logl(level,__FILE__,__LINE__,.true.),
/** @brief Write an unscoped message at the supplied severity on the root rank. */
#define log_root(level,format) if(logp(level,0))write(logu(level),format)logl(level,__FILE__,__LINE__),
/** @brief Write an unscoped plain message at the supplied severity on the root rank. */
#define log_plain_root(level,format) if(logp(level,0))write(logu(level),format)logl(level,__FILE__,__LINE__,.true.),
/** @brief Write an unscoped message at the supplied severity on the selected rank. */
#define log_core(core,level,format) if(logp(level,core))write(logu(level),format)logl(level,__FILE__,__LINE__),
/** @brief Write an unscoped plain message at the supplied severity on the selected rank. */
#define log_plain_core(core,level,format) if(logp(level,core))write(logu(level),format)logl(level,__FILE__,__LINE__,.true.),

/** @brief Write a scoped message at the supplied severity. */
#define scope_write(scope_name,level,format) if(logp(level,scope=scope_name))write(logu(level),format)logl(level,__FILE__,__LINE__,scope=scope_name),
/** @brief Write a scoped plain message at the supplied severity. */
#define scope_plain(scope_name,level,format) if(logp(level,scope=scope_name))write(logu(level),format)logl(level,__FILE__,__LINE__,.true.,scope=scope_name),
/** @brief Write a scoped message at the supplied severity on the root rank. */
#define scope_root(scope_name,level,format) if(logp(level,0,scope=scope_name))write(logu(level),format)logl(level,__FILE__,__LINE__,scope=scope_name),
/** @brief Write a scoped plain message at the supplied severity on the root rank. */
#define scope_plain_root(scope_name,level,format) if(logp(level,0,scope=scope_name))write(logu(level),format)logl(level,__FILE__,__LINE__,.true.,scope=scope_name),
/** @brief Write a scoped message at the supplied severity on the selected rank. */
#define scope_core(core,scope_name,level,format) if(logp(level,core,scope=scope_name))write(logu(level),format)logl(level,__FILE__,__LINE__,scope=scope_name),
/** @brief Write a scoped plain message at the supplied severity on the selected rank. */
#define scope_plain_core(core,scope_name,level,format) if(logp(level,core,scope=scope_name))write(logu(level),format)logl(level,__FILE__,__LINE__,.true.,scope=scope_name),

/* default root logging */
/** @brief Write a fatal-level message. */
#define log_fatal(format) log_write(LOG_LEVEL_FATAL_DEF,format)
/** @brief Write a error-level message. */
#define log_error(format) log_write(LOG_LEVEL_ERROR_DEF,format)
/** @brief Write a warning message. */
#define log_warn(format) log_write(LOG_LEVEL_WARN_DEF,format)
/** @brief Write an informational message. */
#define log_info(format) log_write(LOG_LEVEL_INFO_DEF,format)
/** @brief Write a plain informational message. */
#define log_text(format) log_plain(LOG_LEVEL_INFO_DEF,format)

/* default scoped logging */
/** @brief Write a scoped fatal-level message. */
#define scope_fatal(scope_name,format) scope_write(scope_name,LOG_LEVEL_FATAL_DEF,format)
/** @brief Write a scoped error-level message. */
#define scope_error(scope_name,format) scope_write(scope_name,LOG_LEVEL_ERROR_DEF,format)
/** @brief Write a scoped warning message. */
#define scope_warn(scope_name,format) scope_write(scope_name,LOG_LEVEL_WARN_DEF,format)
/** @brief Write a scoped informational message. */
#define scope_info(scope_name,format) scope_write(scope_name,LOG_LEVEL_INFO_DEF,format)
/** @brief Write a scoped plain informational message. */
#define scope_text(scope_name,format) scope_plain(scope_name,LOG_LEVEL_INFO_DEF,format)

/* MPI root logging */
/** @brief Write a fatal-level message on the root rank. */
#define log_fatal_root(format) log_root(LOG_LEVEL_FATAL_DEF,format)
/** @brief Write a error-level message on the root rank. */
#define log_error_root(format) log_root(LOG_LEVEL_ERROR_DEF,format)
/** @brief Write a warning message on the root rank. */
#define log_warn_root(format) log_root(LOG_LEVEL_WARN_DEF,format)
/** @brief Write an informational message on the root rank. */
#define log_info_root(format) log_root(LOG_LEVEL_INFO_DEF,format)
/** @brief Write a plain informational message on the root rank. */
#define log_text_root(format) log_plain_root(LOG_LEVEL_INFO_DEF,format)

/* MPI scoped logging */
/** @brief Write a scoped fatal-level message on the root rank. */
#define scope_fatal_root(scope_name,format) scope_root(scope_name,LOG_LEVEL_FATAL_DEF,format)
/** @brief Write a scoped error-level message on the root rank. */
#define scope_error_root(scope_name,format) scope_root(scope_name,LOG_LEVEL_ERROR_DEF,format)
/** @brief Write a scoped warning message on the root rank. */
#define scope_warn_root(scope_name,format) scope_root(scope_name,LOG_LEVEL_WARN_DEF,format)
/** @brief Write a scoped informational message on the root rank. */
#define scope_info_root(scope_name,format) scope_root(scope_name,LOG_LEVEL_INFO_DEF,format)
/** @brief Write a scoped plain informational message on the root rank. */
#define scope_text_root(scope_name,format) scope_plain_root(scope_name,LOG_LEVEL_INFO_DEF,format)
/** @brief Write a scoped fatal-level message on the selected rank. */
#define scope_fatal_core(core,scope_name,format) scope_core(core,scope_name,LOG_LEVEL_FATAL_DEF,format)
/** @brief Write a scoped error-level message on the selected rank. */
#define scope_error_core(core,scope_name,format) scope_core(core,scope_name,LOG_LEVEL_ERROR_DEF,format)
/** @brief Write a scoped warning message on the selected rank. */
#define scope_warn_core(core,scope_name,format) scope_core(core,scope_name,LOG_LEVEL_WARN_DEF,format)
/** @brief Write a scoped informational message on the selected rank. */
#define scope_info_core(core,scope_name,format) scope_core(core,scope_name,LOG_LEVEL_INFO_DEF,format)
/** @brief Write a scoped plain informational message on the selected rank. */
#define scope_text_core(core,scope_name,format) scope_plain_core(core,scope_name,LOG_LEVEL_INFO_DEF,format)

/* Disable by putting if(false) in front so optimizer removes the code (comments don't work with NAG) */
/** @def log_debug(format)
 * @brief Write a debug message unless DISABLE_LOG_DEBUG is defined.
 */
/** @def log_debug_root(format)
 * @brief Write a debug message on the root rank unless DISABLE_LOG_DEBUG is defined.
 */
/** @def scope_debug(scope_name,format)
 * @brief Write a scoped debug message unless DISABLE_LOG_DEBUG is defined.
 */
/** @def scope_debug_root(scope_name,format)
 * @brief Write a scoped debug message on the root rank unless DISABLE_LOG_DEBUG is defined.
 */
/** @def scope_debug_core(core,scope_name,format)
 * @brief Write a scoped debug message on the selected rank unless DISABLE_LOG_DEBUG is defined.
 */
#ifdef DISABLE_LOG_DEBUG
#define log_debug(format) if(.false.)write(*,*)
#define log_debug_root(format) if(.false.)write(*,*)
#define scope_debug(scope_name,format) if(.false.)write(*,*)
#define scope_debug_root(scope_name,format) if(.false.)write(*,*)
#define scope_debug_core(core,scope_name,format) if(.false.)write(*,*)
#else
#define log_debug(format) log_write(LOG_LEVEL_DEBUG_DEF,format)
#define log_debug_root(format) log_root(LOG_LEVEL_DEBUG_DEF,format)
#define scope_debug(scope_name,format) scope_write(scope_name,LOG_LEVEL_DEBUG_DEF,format)
#define scope_debug_root(scope_name,format) scope_root(scope_name,LOG_LEVEL_DEBUG_DEF,format)
#define scope_debug_core(core,scope_name,format) scope_core(core,scope_name,LOG_LEVEL_DEBUG_DEF,format)
#endif

/** @def log_trace(format)
 * @brief Write a trace message when ENABLE_LOG_TRACE is defined.
 */
/** @def log_trace_root(format)
 * @brief Write a trace message on the root rank when ENABLE_LOG_TRACE is defined.
 */
/** @def scope_trace(scope_name,format)
 * @brief Write a scoped trace message when ENABLE_LOG_TRACE is defined.
 */
/** @def scope_trace_root(scope_name,format)
 * @brief Write a scoped trace message on the root rank when ENABLE_LOG_TRACE is defined.
 */
/** @def scope_trace_core(core,scope_name,format)
 * @brief Write a scoped trace message on the selected rank when ENABLE_LOG_TRACE is defined.
 */
/** @def log_subtrace(format)
 * @brief Write a subtrace message when ENABLE_LOG_TRACE is defined.
 */
/** @def log_subtrace_root(format)
 * @brief Write a subtrace message on the root rank when ENABLE_LOG_TRACE is defined.
 */
/** @def scope_subtrace(scope_name,format)
 * @brief Write a scoped subtrace message when ENABLE_LOG_TRACE is defined.
 */
/** @def scope_subtrace_root(scope_name,format)
 * @brief Write a scoped subtrace message on the root rank when ENABLE_LOG_TRACE is defined.
 */
/** @def scope_subtrace_core(core,scope_name,format)
 * @brief Write a scoped subtrace message on the selected rank when ENABLE_LOG_TRACE is defined.
 */
/** @def log_fine(format)
 * @brief Alias for @ref log_subtrace.
 */
/** @def log_fine_root(format)
 * @brief Alias for @ref log_subtrace_root.
 */
/** @def scope_fine(scope_name,format)
 * @brief Alias for @ref scope_subtrace.
 */
/** @def scope_fine_root(scope_name,format)
 * @brief Alias for @ref scope_subtrace_root.
 */
/** @def scope_fine_core(core,scope_name,format)
 * @brief Alias for @ref scope_subtrace_core.
 */
#ifdef ENABLE_LOG_TRACE
#define log_trace(format) log_write(LOG_LEVEL_TRACE_DEF,format)
#define log_trace_root(format) log_root(LOG_LEVEL_TRACE_DEF,format)
#define log_subtrace(format) log_write(LOG_LEVEL_SUBTRACE_DEF,format)
#define log_subtrace_root(format) log_root(LOG_LEVEL_SUBTRACE_DEF,format)
#define scope_trace(scope_name,format) scope_write(scope_name,LOG_LEVEL_TRACE_DEF,format)
#define scope_trace_root(scope_name,format) scope_root(scope_name,LOG_LEVEL_TRACE_DEF,format)
#define scope_trace_core(core,scope_name,format) scope_core(core,scope_name,LOG_LEVEL_TRACE_DEF,format)
#define scope_subtrace(scope_name,format) scope_write(scope_name,LOG_LEVEL_SUBTRACE_DEF,format)
#define scope_subtrace_root(scope_name,format) scope_root(scope_name,LOG_LEVEL_SUBTRACE_DEF,format)
#define scope_subtrace_core(core,scope_name,format) scope_core(core,scope_name,LOG_LEVEL_SUBTRACE_DEF,format)
#define log_fine(format) log_subtrace(format)
#define log_fine_root(format) log_subtrace_root(format)
#define scope_fine(scope_name,format) scope_subtrace(scope_name,format)
#define scope_fine_root(scope_name,format) scope_subtrace_root(scope_name,format)
#define scope_fine_core(core,scope_name,format) scope_subtrace_core(core,scope_name,format)
#else
#define log_trace(format) if(.false.)write(*,*)
#define log_trace_root(format) if(.false.)write(*,*)
#define log_subtrace(format) if(.false.)write(*,*)
#define log_subtrace_root(format) if(.false.)write(*,*)
#define scope_trace(scope_name,format) if(.false.)write(*,*)
#define scope_trace_root(scope_name,format) if(.false.)write(*,*)
#define scope_trace_core(core,scope_name,format) if(.false.)write(*,*)
#define scope_subtrace(scope_name,format) if(.false.)write(*,*)
#define scope_subtrace_root(scope_name,format) if(.false.)write(*,*)
#define scope_subtrace_core(core,scope_name,format) if(.false.)write(*,*)
#define log_fine(format) if(.false.)write(*,*)
#define log_fine_root(format) if(.false.)write(*,*)
#define scope_fine(scope_name,format) if(.false.)write(*,*)
#define scope_fine_root(scope_name,format) if(.false.)write(*,*)
#define scope_fine_core(core,scope_name,format) if(.false.)write(*,*)
#endif
