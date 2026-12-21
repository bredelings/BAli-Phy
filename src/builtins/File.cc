#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include <cerrno>
#include <cstdio>
#include <filesystem>
#include <fstream>
#include <limits>
#include <memory>
#include <random>
#include <system_error>
#include <string>
#include <utility>
#include <vector>
#ifdef _WIN32
#include <io.h>
#else
#include <unistd.h>
#endif
#include "util/io.hh"   // for portable_getline( ).
#include "util/utf8.hh"
#include "computation/haskell/Integer.hh" // for Integer
#include "bali-phy/files.hh" // for create_unique_dir

namespace fs = std::filesystem;
using std::fstream;

typedef Box<std::shared_ptr<std::iostream>> Handle;

namespace {

// Keep the original name so a logger can identify its file even when a buffered write fails later.
struct named_fstream : std::fstream
{
    fs::path filename;
    std::ios::openmode mode;
    named_fstream(fs::path filename, std::ios::openmode mode) : filename(std::move(filename)), mode(mode) {}
};

// The stream state signals failure. Some stream buffers also supply an operating-system error.
[[noreturn]] void file_error(const char* operation, const std::iostream& stream, int error)
{
    myexception message;
    message << "Could not " << operation << " ";
    if (auto file = dynamic_cast<const named_fstream*>(&stream))
        message << "'" << file->filename.string() << "'";
    else if (stream.rdbuf() == std::cout.rdbuf())
        message << "stdout";
    else if (stream.rdbuf() == std::cerr.rdbuf())
        message << "stderr";
    else if (stream.rdbuf() == std::cin.rdbuf())
        message << "stdin";
    else
        message << "stream";

    if (error)
        message << ": " << std::error_code(error, std::generic_category()).message();
    throw message;
}

// Named files own their buffers. The standard handles borrow theirs.
void close_file(std::iostream& stream)
{
    if (auto file = dynamic_cast<std::fstream*>(&stream); file and file->is_open())
    {
        // Check close itself: it writes any buffered output, and an earlier read may have set EOF.
        errno = 0;
        if (not file->rdbuf()->close())
            file_error("close", *file, errno);
    }
}

// The standard streams wrap one-way buffers, while named files record their Haskell open mode.
std::ios::openmode open_mode(const std::iostream& stream)
{
    if (auto file = dynamic_cast<const named_fstream*>(&stream))
        return file->is_open() ? file->mode : std::ios::openmode{};
    return stream.rdbuf() == std::cin.rdbuf() ? fstream::in : fstream::out;
}

// Files have one position shared by both directions. Append handles still permit size queries.
std::ios::openmode positioning_mode(std::iostream& stream, bool allow_append = false)
{
    auto mode = open_mode(stream);
    if (not mode or stream.bad() or (stream.fail() and not stream.eof()))
        file_error("position", stream, 0);
    if (not allow_append and (mode & fstream::app))
        file_error("seek or tell on append handle", stream, 0);
    return mode & (fstream::in | fstream::out);
}

// Check for failure before interpreting a stream position as a Haskell Integer.
std::streampos seek_file(std::iostream& stream, std::streamoff offset, std::ios::seekdir dir, std::ios::openmode mode)
{
    errno = 0;
    auto position = stream.rdbuf()->pubseekoff(offset, dir, mode);
    if (position == std::streampos(-1))
        file_error("seek", stream, errno);
    return position;
}

// Both character and string output pass their UTF-8 bytes through this check.
void write_bytes(std::iostream& stream, const std::string& bytes)
{
    errno = 0;
    if (not stream.write(bytes.data(), bytes.size()).good())
        file_error("write", stream, errno);
}

}

struct utf8_read_result
{
    char32_t code_point;
    std::string bytes;
};

// Read one UTF-8 scalar from a stream.  Invalid or incomplete byte sequences
// are rejected at the IO boundary, and callers can inspect the consumed bytes.
static utf8_read_result read_utf8_char(std::iostream& handle)
{
    int first = handle.get();
    if (first == std::streambuf::traits_type::eof())
        throw myexception()<<"hGetChar: end of file.";

    auto byte0 = static_cast<unsigned char>(first);
    int length = 0;
    if (byte0 <= 0x7F)
        length = 1;
    else if (0xC2 <= byte0 and byte0 <= 0xDF)
        length = 2;
    else if (0xE0 <= byte0 and byte0 <= 0xEF)
        length = 3;
    else if (0xF0 <= byte0 and byte0 <= 0xF4)
        length = 4;
    else
        throw myexception()<<"hGetChar: invalid UTF-8 leading byte.";

    std::string bytes;
    bytes.push_back(static_cast<char>(byte0));
    for(int i=1; i<length; i++)
    {
        int next = handle.get();
        if (next == std::streambuf::traits_type::eof())
            throw myexception()<<"hGetChar: incomplete UTF-8 sequence.";
        bytes.push_back(static_cast<char>(static_cast<unsigned char>(next)));
    }

    auto decoded = utf8::decode_next(bytes, 0);
    if (not decoded or decoded->next_byte != bytes.size())
        throw myexception()<<"hGetChar: invalid UTF-8 sequence.";
    return {decoded->code_point, bytes};
}

// Open a named stream in the requested Haskell mode, optionally adding binary mode.
static Handle open_file(OperationArgs& Args, std::ios_base::openmode extra_mode)
{
    fs::path filename = Args.evaluate_slot_to_value(0).as_string();
    int io_mode = Args.evaluate_slot_to_value(1).as_cpp_int();

    std::ios_base::openmode mode;
    if (io_mode == 0)
        mode = fstream::in;
    else if (io_mode == 1)
        mode = fstream::out;
    else if (io_mode == 2)
        mode = fstream::out | fstream::app;
    else if (io_mode == 3)
        mode = fstream::in | fstream::out;
    else
        std::abort();
    auto file = std::make_shared<named_fstream>(std::move(filename), mode);
    errno = 0;
    file->open(file->filename, mode | extra_mode);
    if (not file->is_open())
        file_error("open", *file, errno);
    return Handle(file);
}

// FilePath -> Int -> RealWorld -> Handle
extern "C" closure builtin_function_openFileRaw(OperationArgs& Args)
{
    return open_file(Args, {});
}

// FilePath -> Int -> RealWorld -> Handle
extern "C" closure builtin_function_openBinaryFileRaw(OperationArgs& Args)
{
    return open_file(Args, fstream::binary);
}

extern "C" closure builtin_function_stdin(OperationArgs& /*Args*/)
{
    Handle handle = std::make_shared<std::iostream>( std::cin.rdbuf() );

    return handle;
}


extern "C" closure builtin_function_stdout(OperationArgs& /*Args*/)
{
    Handle handle = std::make_shared<std::iostream>( std::cout.rdbuf() );

    return handle;
}


extern "C" closure builtin_function_stderr(OperationArgs& /*Args*/)
{
    Handle handle = std::make_shared<std::iostream>( std::cerr.rdbuf() );

    return handle;
}


// Handle -> IO ()
extern "C" closure builtin_function_hClose(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();
    close_file(*handle);

    return closure(R::ConstructorApp("()", 0, {}));
}


// Handle -> RealWorld -> Bool
extern "C" closure builtin_function_hIsEOF(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    if (handle->eof())
        return true;

    std::streambuf* sb = handle->rdbuf();
    int c = sb->sgetc();
    if (c == std::streambuf::traits_type::eof())
        return true;

    return false;
}

// Handle -> Char -> RealWorld -> ()
extern "C" closure builtin_function_hPutChar(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    auto c = Args.evaluate_slot_to_value(1).as_char();

    write_bytes(*handle, utf8::encode(c));

    return closure(R::ConstructorApp("()", 0, {}));
}

// Handle -> CPPString -> RealWorld -> ()
extern "C" closure builtin_function_hPutStrRaw(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    auto data = Args.evaluate_slot_to_value(1).as_string();

    write_bytes(*handle, data);

    return closure(R::ConstructorApp("()", 0, {}));
}

// Handle -> RealWorld -> Char
extern "C" closure builtin_function_hGetChar(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    return read_utf8_char(*handle).code_point;
}

// Handle -> RealWorld -> CPPString
extern "C" closure builtin_function_hGetLineRaw(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    if (not (open_mode(*handle) & fstream::in))
        file_error("read a line from", *handle, 0);

    std::string result;

    errno = 0;
    portable_getline(*handle, result);
    if (handle->bad())
        file_error("read a line from", *handle, errno);
    // An unterminated last line sets eofbit. failbit means we extracted nothing.
    if (handle->fail() and handle->eof())
        throw myexception()<<"hGetLine: end of file.";
    if (handle->fail())
        file_error("read a line from", *handle, errno);

    return result;
}

// Handle -> RealWorld -> CPPString
extern "C" closure builtin_function_hGetContentsRaw(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();
    if (not (open_mode(*handle) & fstream::in))
        file_error("read from", *handle, 0);

    std::string contents;
    try
    {
        contents.assign(std::istreambuf_iterator<char>(*handle), std::istreambuf_iterator<char>());
    }
    catch (...)
    {
        // Preserve the read error if closing the same file also fails.
        try { close_file(*handle); } catch (...) {}
        throw;
    }
    close_file(*handle);
    return contents;
}

// Handle -> RealWorld -> Integer
extern "C" closure builtin_function_hFileSize(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    auto mode = positioning_mode(*handle, true);
    auto old_pos = seek_file(*handle, 0, fstream::cur, mode);
    auto end = seek_file(*handle, 0, fstream::end, mode);
    errno = 0;
    if (handle->rdbuf()->pubseekpos(old_pos, mode) == std::streampos(-1))
        file_error("restore position on", *handle, errno);
    return integer(std::streamoff(end));
}

// Handle -> RealWorld -> ()
extern "C" closure builtin_function_hFlush(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    errno = 0;
    if (not handle->flush().good())
        file_error("flush", *handle, errno);

    return closure(R::ConstructorApp("()", 0, {}));
}

// Handle -> Int -> Integer -> RealWorld -> ()
extern "C" closure builtin_function_hSeekRaw(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();
    int seekmode = Args.evaluate_slot_to_value(1).as_cpp_int();
    auto pos = Args.evaluate_slot_to_value(2).as_integer();
    using limits = std::numeric_limits<std::streamoff>;
    if (pos < limits::min() or pos > limits::max())
        throw myexception()<<"hSeek: offset is outside the supported range.";

    static constexpr std::ios::seekdir directions[] = {fstream::beg, fstream::cur, fstream::end};
    if (seekmode < 0 or seekmode > 2)
        throw myexception()<<"hSeek: unknown seek mode.";
    seek_file(*handle, pos.convert_to<std::streamoff>(), directions[seekmode], positioning_mode(*handle));
    // A successful seek makes the stream readable again after reaching EOF.
    handle->clear();

    return closure(R::ConstructorApp("()", 0, {}));
}

// Handle -> RealWorld -> Integer
extern "C" closure builtin_function_hTellRaw(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    auto pos = seek_file(*handle, 0, fstream::cur, positioning_mode(*handle));
    return integer(std::streamoff(pos));
}

// Handle -> RealWorld -> Bool
extern "C" closure builtin_function_hIsOpen(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    if (auto fhandle = std::dynamic_pointer_cast<std::fstream>(handle))
    {
        if (fhandle->is_open())
            return true;
        else
            return false;
    }
    else
        return true;
}

extern "C" closure builtin_function_hLookAhead(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    auto result = read_utf8_char(*handle);
    for(auto i = result.bytes.rbegin(); i != result.bytes.rend(); ++i)
    {
        if (not handle->putback(*i))
            throw myexception()<<"hLookAhead: could not restore stream after lookahead.";
    }

    return result.code_point;
}

extern "C" closure builtin_function_combine(OperationArgs& Args)
{
    fs::path path1 = Args.evaluate_slot_to_value(0).as_string();
    fs::path path2 = Args.evaluate_slot_to_value(1).as_string();

    auto path3 = path1 / path2;

    return path3.string();
}

// FilePath -> IO ()
extern "C" closure builtin_function_createDirectoryRaw(OperationArgs& Args)
{
    fs::path dirname = Args.evaluate_slot_to_value(0).as_string();

    std::error_code ec;
    if (not fs::create_directory(dirname))
        throw myexception()<<"createDirectory: directory "<<dirname<<" already exists.";

    return closure(R::ConstructorApp("()", 0, {}));
}

// Create one directory or its full parent chain, while accepting an existing directory.
// The first argument is the integer flag produced by the Haskell wrapper.
extern "C" closure builtin_function_createDirectoryIfMissingRaw(OperationArgs& Args)
{
    bool create_parents = Args.evaluate_slot_to_value(0).as_int();
    fs::path dirname = Args.evaluate_slot_to_value(1).as_string();

    std::error_code ec;
    if (create_parents)
        fs::create_directories(dirname, ec);
    else
        fs::create_directory(dirname, ec);

    if (ec)
        throw myexception()<<"createDirectoryIfMissing: cannot create directory "<<dirname<<": "<<ec.message();

    if (not fs::is_directory(dirname, ec))
    {
        if (ec)
            throw myexception()<<"createDirectoryIfMissing: cannot inspect path "<<dirname<<": "<<ec.message();
        throw myexception()<<"createDirectoryIfMissing: path "<<dirname<<" exists but is not a directory";
    }

    return closure(R::ConstructorApp("()", 0, {}));
}

// Report whether any filesystem object exists at the path, propagating inspection errors.
extern "C" closure builtin_function_doesPathExistRaw(OperationArgs& Args)
{
    fs::path path = Args.evaluate_slot_to_value(0).as_string();

    std::error_code ec;
    bool exists = fs::exists(path, ec);
    if (ec == std::errc::no_such_file_or_directory or ec == std::errc::not_a_directory)
        return false;
    if (ec)
        throw myexception()<<"doesPathExist: cannot inspect path "<<path<<": "<<ec.message();

    return exists;
}

// Report whether the path names a directory, propagating filesystem inspection errors.
extern "C" closure builtin_function_doesDirectoryExistRaw(OperationArgs& Args)
{
    fs::path path = Args.evaluate_slot_to_value(0).as_string();

    std::error_code ec;
    bool is_directory = fs::is_directory(path, ec);
    if (ec == std::errc::no_such_file_or_directory or ec == std::errc::not_a_directory)
        return false;
    if (ec)
        throw myexception()<<"doesDirectoryExist: cannot inspect path "<<path<<": "<<ec.message();

    return is_directory;
}

// FilePath -> IO FilePath
extern "C" closure builtin_function_createUniqueDirectoryRaw(OperationArgs& Args)
{
    fs::path prefix = Args.evaluate_slot_to_value(0).as_string();

    auto dir_path = create_unique_dir(prefix);

    return dir_path.string();
}

// IO FilePath
extern "C" closure builtin_function_getCurrentDirectoryRaw(OperationArgs& /*Args*/)
{
    fs::path cwd = fs::current_path();

    return cwd.string();
}

// Run the IO action while the process is in the requested directory. Restore it during
// native unwinding too, without running a Haskell handler in a possibly interrupted evaluation.
extern "C" closure builtin_function_withCurrentDirectoryRaw(OperationArgs& Args)
{
    fs::path dirname = Args.evaluate_slot_to_value(0).as_string();
    auto previous = fs::current_path();
    fs::current_path(dirname);

    closure result;
    try
    {
        result = Args.evaluate_code_to_closure(Args.slot_ref(1));
    }
    catch (...)
    {
        std::error_code ignored;
        fs::current_path(previous, ignored);
        throw;
    }
    fs::current_path(previous);
    return result;
}

// FilePath -> FilePath -> IO ()
extern "C" closure builtin_function_copyFileRaw(OperationArgs& Args)
{
    fs::path from_path = Args.evaluate_slot_to_value(0).as_string();
    fs::path to_path = Args.evaluate_slot_to_value(1).as_string();

    auto source = fs::status(from_path);
    if (not fs::is_regular_file(source))
        throw myexception()<<"copyFile: expected a regular source file: "<<from_path;
    std::error_code ec;
    if (fs::equivalent(from_path, to_path, ec))
        throw myexception()<<"copyFile: source and destination are the same file: "<<from_path;
    std::ifstream input(from_path, fstream::binary);
    if (not input)
        throw myexception()<<"copyFile: could not open "<<from_path<<" for reading.";

    // Pick a name distinct from the destination, even if the destination does not exist.
    // Exclusive creation lets concurrent copies safely use the same directory.
    auto prefix = to_path.filename().native().starts_with('.') ? "bali-copy-" : ".bali-copy-";
    std::random_device random;
    fs::path temporary;
    std::unique_ptr<std::FILE, int (*)(std::FILE*)> output(nullptr, &std::fclose);
    do
    {
        temporary = to_path.parent_path() / (prefix + std::to_string(random()));
        errno = 0;
        // The Windows C runtime supports exclusive creation with a wide pathname,
        // including on MinGW builds where fstream::noreplace fails for that pathname.
#ifdef _WIN32
        output.reset(_wfopen(temporary.c_str(), L"wbx"));
#else
        output.reset(std::fopen(temporary.c_str(), "wbx"));
#endif
        if (not output and errno != EEXIST)
            throw fs::filesystem_error("copyFile: creating temporary file", temporary,
                                       std::error_code(errno, std::generic_category()));
    } while (not output);

    try
    {
        // Install the replacement only after every byte, including buffered output, is written.
        // Applying the permissions to the open file also works when the source is read-only.
        fs::permissions(temporary, source.permissions(), ec);
        char buffer[64 * 1024];
        do
        {
            input.read(buffer, sizeof buffer);
            if (input.bad() or (input.fail() and not input.eof()))
                throw myexception()<<"copyFile: error reading "<<from_path;
            auto count = static_cast<std::size_t>(input.gcount());
            if (std::fwrite(buffer, 1, count, output.get()) != count)
                throw fs::filesystem_error("copyFile: error writing", to_path,
                                           std::error_code(errno, std::generic_category()));
        } while (not input.eof());
        if (std::fclose(output.release()) != 0)
            throw fs::filesystem_error("copyFile: error closing", to_path,
                                       std::error_code(errno, std::generic_category()));
        fs::rename(temporary, to_path);
    }
    catch (...)
    {
        output.reset();
#ifdef _WIN32
        // Windows will refuse to delete a copy that inherited the read-only attribute.
        fs::permissions(temporary, fs::perms::owner_write, fs::perm_options::add, ec);
#endif
        fs::remove(temporary, ec);
        throw;
    }

    return closure(R::ConstructorApp("()", 0, {}));
}

// Remove the directory entry itself. The file unlink operation refuses directories.
extern "C" closure builtin_function_removeFileRaw(OperationArgs& Args)
{
    fs::path path = Args.evaluate_slot_to_value(0).as_string();

#ifdef _WIN32
    int result = _wunlink(path.c_str());
#else
    int result = unlink(path.c_str());
#endif
    if (result != 0)
        throw fs::filesystem_error("removeFile", path, std::error_code(errno, std::generic_category()));

    return closure(R::ConstructorApp("()", 0, {}));
}

// FilePath -> FilePath -> IO ()
extern "C" closure builtin_function_renameFileRaw(OperationArgs& Args)
{
    fs::path from_path = Args.evaluate_slot_to_value(0).as_string();
    fs::path to_path = Args.evaluate_slot_to_value(1).as_string();

    if (fs::exists(from_path) and fs::is_directory(from_path))
        throw myexception()<<"renameFile: can't rename "<<from_path<<" because it is a directory";

    fs::rename(from_path, to_path);

    return closure(R::ConstructorApp("()", 0, {}));
}

// FilePath -> FilePath -> IO ()
extern "C" closure builtin_function_renamePathRaw(OperationArgs& Args)
{
    fs::path from_path = Args.evaluate_slot_to_value(0).as_string();
    fs::path to_path = Args.evaluate_slot_to_value(1).as_string();

    fs::rename(from_path, to_path);

    return closure(R::ConstructorApp("()", 0, {}));
}

// FilePath -> FilePath
extern "C" closure builtin_function_takeFileNameRaw(OperationArgs& Args)
{
    fs::path pathname = Args.evaluate_slot_to_value(0).as_string();

    return pathname.filename().string();
}
