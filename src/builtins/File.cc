#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include <cerrno>
#include <filesystem>
#include <fstream>
#include <system_error>
#include <string>
#include <utility>
#include <vector>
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
    explicit named_fstream(fs::path filename) : filename(std::move(filename)) {}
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
    auto file = std::make_shared<named_fstream>(std::move(filename));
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

    if (auto file = dynamic_cast<std::fstream*>(handle.get()); file and file->is_open())
    {
        // Check close itself: it writes any buffered output, and an earlier read may have set EOF.
        errno = 0;
        if (not file->rdbuf()->close())
            file_error("close", *file, errno);
    }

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

    return std::string(std::istreambuf_iterator<char>(*handle), std::istreambuf_iterator<char>());
}

// Handle -> RealWorld -> Integer
extern "C" closure builtin_function_hFileSize(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    auto old_pos = handle->tellg();
    handle->seekg(0, std::ios::end);
    unsigned long length = handle->tellg();
    handle->seekg(old_pos, std::ios::beg);

    return integer(length);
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
    long int pos = (long int)Args.evaluate_slot_to_value(2).as_integer();

    if (seekmode == 0)
    {
        handle->seekg(pos, std::ios::beg);
        handle->seekp(pos, std::ios::beg);
    }
    else if (seekmode == 1)
    {
        handle->seekg(pos, std::ios::cur);
        handle->seekp(pos, std::ios::cur);
    }
    else if (seekmode == 2)
    {
        handle->seekg(pos, std::ios::end);
        handle->seekp(pos, std::ios::end);
    }

    return closure(R::ConstructorApp("()", 0, {}));
}

// Handle -> RealWorld -> Integer
extern "C" closure builtin_function_hTellRaw(OperationArgs& Args)
{
    auto handle = Args.evaluate_slot_to_value(0).as_<Handle>();

    unsigned long pos_read = handle->tellg();
    unsigned long pos_write = handle->tellp();

    return integer( std::max(pos_read, pos_write) );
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

// FilePath -> IO ()
extern "C" closure builtin_function_setCurrentDirectory(OperationArgs& Args)
{
    fs::path dirname = Args.evaluate_slot_to_value(0).as_string();

    fs::current_path(dirname);

    return closure(R::ConstructorApp("()", 0, {}));
}

// FilePath -> FilePath -> IO ()
extern "C" closure builtin_function_copyFileRaw(OperationArgs& Args)
{
    fs::path from_path = Args.evaluate_slot_to_value(0).as_string();
    fs::path to_path = Args.evaluate_slot_to_value(1).as_string();

    fs::copy(from_path, to_path);

    return closure(R::ConstructorApp("()", 0, {}));
}

// FilePath -> FilePath -> IO ()
extern "C" closure builtin_function_removeFileRaw(OperationArgs& Args)
{
    fs::path path = Args.evaluate_slot_to_value(0).as_string();

    if (fs::exists(path) and fs::is_directory(path))
        throw myexception()<<"removeFile: can't remove "<<path<<" because it is a directory";

    fs::remove(path);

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
