/*****************************************************
 * Authors: David Leon
 *
 * OnnxTempDir - implementation (see OnnxTempDir.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "OnnxTempDir.h"

#include <atomic>
#include <cerrno>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <vector>

#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>

#include "onnxDefinitions.h"

namespace nerlnet::onnxbridge
{
namespace
{

constexpr const char *kDirTemplate = "nerlnet-onnx-XXXXXX";

std::string env_or_empty(const char *name)
{
    const char *value = std::getenv(name);
    return (value && *value) ? std::string(value) : std::string();
}

std::string strip_trailing_slashes(std::string path)
{
    while (path.size() > 1 && path.back() == '/') path.pop_back();
    return path;
}

bool is_owned_dir_0700(const std::string &path)
{
    struct stat st{};
    if (::lstat(path.c_str(), &st) != 0) return false;
    return S_ISDIR(st.st_mode) && st.st_uid == ::geteuid() && (st.st_mode & 0777) == 0700;
}

/// Holds the process directory; removes it at exit when empty, only in the
/// process that created it (a forked child must not remove its parent's directory).
struct ProcessTempDir
{
    std::mutex mutex;
    std::string path;
    pid_t owner = 0;

    ~ProcessTempDir()
    {
        if (!path.empty() && owner == ::getpid()) ::rmdir(path.c_str());
    }
};

ProcessTempDir &process_temp_dir()
{
    static ProcessTempDir dir;
    return dir;
}

} // namespace

bool is_private_dir_candidate(const std::string &path)
{
    if (path.empty()) return false;
    struct stat st{};
    if (::lstat(path.c_str(), &st) != 0) return false;
    return S_ISDIR(st.st_mode) && st.st_uid == ::geteuid() && (st.st_mode & (S_IWGRP | S_IWOTH)) == 0;
}

std::string create_private_temp_dir(const std::string &runtime_dir, const std::string &tmp_dir)
{
    std::string base;
    if (is_private_dir_candidate(strip_trailing_slashes(runtime_dir)))
    {
        base = strip_trailing_slashes(runtime_dir);
    }
    else
    {
        base = strip_trailing_slashes(tmp_dir.empty() ? std::string("/tmp") : tmp_dir);
    }
    std::string templ = base + "/" + kDirTemplate;
    std::vector<char> buf(templ.begin(), templ.end());
    buf.push_back('\0');
    if (::mkdtemp(buf.data()) == nullptr)
    {
        const int err = errno;
        throw OnnxBridgeError("cannot create a private temporary directory in '" + base + "': " + std::strerror(err) +
                              " (set NERLNET_RUNTIME_DIR or TMPDIR to a writable directory)");
    }
    std::string created(buf.data());
    // mkdtemp creates 0700 already; enforce it regardless of the umask.
    ::chmod(created.c_str(), 0700);
    return created;
}

std::string private_temp_dir()
{
    ProcessTempDir &dir = process_temp_dir();
    std::lock_guard<std::mutex> lock(dir.mutex);
    if (dir.path.empty() || dir.owner != ::getpid() || !is_owned_dir_0700(dir.path))
    {
        dir.path = create_private_temp_dir(env_or_empty("NERLNET_RUNTIME_DIR"), env_or_empty("TMPDIR"));
        dir.owner = ::getpid();
    }
    return dir.path;
}

std::string private_temp_file(const std::string &suffix)
{
    static std::atomic<unsigned> counter{0};
    return private_temp_dir() + "/model_" + std::to_string(counter++) + suffix;
}

} // namespace nerlnet::onnxbridge
