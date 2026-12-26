module System.Directory
    (
     createDirectory,
     createDirectoryIfMissing,
     doesPathExist,
     doesDirectoryExist,
     getCurrentDirectory,
     withCurrentDirectory,
     removeFile,
     renameFile,
     renamePath,
     copyFile
    ) where

import System.IO

foreign import vcall @U "File:" createDirectoryRaw :: CPPString -> IO ()

createDirectory dirName = createDirectoryRaw (list_to_string dirName)

foreign import vcall @U "File:" createDirectoryIfMissingRaw :: Int -> CPPString -> IO ()

createDirectoryIfMissing :: Bool -> FilePath -> IO ()
createDirectoryIfMissing createParents dirName =
  createDirectoryIfMissingRaw (if createParents then 1 else 0) (list_to_string dirName)

foreign import vcall @U "File:" doesPathExistRaw :: CPPString -> IO Bool

doesPathExist :: FilePath -> IO Bool
doesPathExist path = doesPathExistRaw (list_to_string path)

foreign import vcall @U "File:" doesDirectoryExistRaw :: CPPString -> IO Bool

doesDirectoryExist :: FilePath -> IO Bool
doesDirectoryExist path = doesDirectoryExistRaw (list_to_string path)

-- removeDirectory :: FilePath -> ()
-- removeDirectoryRecursive :: FilePath -> IO ()
-- removeDirectoryForcibly :: FilePath -> IO ()
-- removePathForcibly :: FilePath -> IO ()
-- renameDirectory :: FilePath -> FilePath -> IO ()
-- listDirectory :: FilePath -> IO [FilePath]
-- getDirectoryContents :: FilePath -> IO [FilePath]

foreign import vcall @R "File:" getCurrentDirectoryRaw :: IO CPPString
getCurrentDirectory = unpack_cpp_string <$> getCurrentDirectoryRaw

foreign import vcall UR "File:" withCurrentDirectoryRaw :: CPPString -> (RealWorld, a) -> (RealWorld, a)

-- Sequence the IO inside the directory change while leaving the action's result lazy.
withCurrentDirectory :: FilePath -> IO a -> IO a
withCurrentDirectory dir action = IO (\s -> s `seq` withCurrentDirectoryRaw (list_to_string dir)
    (case runIO action s of (s', x) -> s' `seq` (s', x)))

foreign import vcall @U "File:" removeFileRaw :: CPPString -> IO ()
removeFile :: FilePath -> IO ()
removeFile path = removeFileRaw (list_to_string path)

foreign import vcall @U "File:" renameFileRaw :: CPPString -> CPPString -> IO ()
renameFile :: FilePath -> FilePath -> IO ()
renameFile fromPath toPath = renameFileRaw (list_to_string fromPath) (list_to_string toPath)              

foreign import vcall @U "File:" renamePathRaw :: CPPString -> CPPString -> IO ()
renamePath :: FilePath -> FilePath -> IO ()
renamePath fromPath toPath = renamePathRaw (list_to_string fromPath) (list_to_string toPath)              

foreign import vcall @U "File:" copyFileRaw :: CPPString -> CPPString -> IO ()
copyFile :: FilePath -> FilePath -> IO ()
copyFile fromPath toPath = copyFileRaw (list_to_string fromPath) (list_to_string toPath)

-- copyFileWithMetadata :: FilePath -> FilePath -> IO ()
-- getFileSize :: FilePath -> IO Integer
-- canonicalizePath :: FilePath -> IO FilePath
-- makeAbsolute :: FilePath -> IO FilePath
-- makeRelativeToCurrentDirectory :: FilePath -> IO FilePath
-- doesFileExist :: FilePath -> IO Bool
-- findExecutable :: String -> IO (Maybe FilePath)
-- findExecutables :: String -> IO [FilePath]
-- findExecutablesInDirectories :: [FilePath] -> String -> IO [FilePath]
-- findFile :: [FilePath] -> String -> IO (Maybe FilePath)
-- findFiles :: [FilePath] -> String -> IO [FilePath]
-- findFileWith :: (FilePath -> IO Bool) -> [FilePath] -> String -> IO (Maybe FilePath)
-- findFilesWith :: (FilePath -> IO Bool) -> [FilePath] -> String -> IO [FilePath]
-- exeExtension :: String

-- createFileLink :: FilePath -> FilePath -> IO ()
-- createDirectoryLink :: FilePath -> FilePath -> IO ()
-- removeDirectoryLink :: FilePath -> IO ()
-- pathIsSymbolicLink :: FilePath -> IO Bool
-- getSymbolicLinkTarget :: FilePath -> IO FilePath
-- data Permissions
-- emptyPermissions :: Permissions
                    

-- readable :: Permissions -> Bool
-- writable :: Permissions -> Bool
-- executable :: Permissions -> Bool
-- searchable :: Permissions -> Bool
-- setOwnerReadable :: Bool -> Permissions -> Permissions
-- setOwnerWritable :: Bool -> Permissions -> Permissions
-- setOwnerExecutable :: Bool -> Permissions -> Permissions
-- setOwnerSearchable :: Bool -> Permissions -> Permissions
-- getPermissions :: FilePath -> IO Permissions
-- setPermissions :: FilePath -> Permissions -> IO ()
-- copyPermissions :: FilePath -> FilePath -> IO ()

                   
-- getAccessTime :: FilePath -> IO UTCTime
-- getModificationTime :: FilePath -> IO UTCTime
-- setAccessTime :: FilePath -> UTCTime -> IO ()

-- setModificationTime :: FilePath -> UTCTime -> IO () 
