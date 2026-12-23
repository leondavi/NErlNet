/*****************************************************
 * Authors: David Leon
 *
 * OnnxTempDir - private scratch directory for temporary model files
 *
 * The training session exports the trained inference model to a file before
 * it is reloaded (ONNX Runtime has no in-memory export). Those files must not
 * live at a predictable path in a shared directory, where another local user
 * could pre-create or swap them. Every file is created inside one private
 * directory per process:
 *
 *   base = $NERLNET_RUNTIME_DIR   when it is set and is a directory owned by
 *                                 this user with no group/other write bit
 *                                 (not a symlink)
 *        = ${TMPDIR:-/tmp}        otherwise
 *   dir  = mkdtemp(base/nerlnet-onnx-XXXXXX)   (mode 0700, atomic, unique)
 *
 * The directory is created on first use, re-created if it disappears
 * (e.g. a tmp reaper on a long-running node) and removed at process exit
 * when it is empty.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <string>

namespace nerlnet::onnxbridge
{

/// True when `path` is a real directory (not a symlink) owned by the current user
/// with no group/other write permission.
bool is_private_dir_candidate(const std::string &path);

/// Creates a fresh private directory below `runtime_dir` (if it qualifies, see
/// is_private_dir_candidate) else below `tmp_dir` (empty → /tmp). Throws
/// OnnxBridgeError when mkdtemp fails. Exposed for the native tests.
std::string create_private_temp_dir(const std::string &runtime_dir, const std::string &tmp_dir);

/// The per-process private directory (created once from $NERLNET_RUNTIME_DIR / $TMPDIR).
std::string private_temp_dir();

/// A new, unused file path inside private_temp_dir() with the given suffix.
std::string private_temp_file(const std::string &suffix);

} // namespace nerlnet::onnxbridge
