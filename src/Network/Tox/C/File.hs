-- | File transfers with friends.
module Network.Tox.C.File
    ( toxFileControl
    , toxFileSeek
    , toxFileGetFileId
    , toxFileById
    , toxFileSend
    , toxFileSendChunk
    ) where

import           Data.ByteString       (ByteString)
import           Data.Word             (Word64)
import qualified FFI.Tox.Tox           as Raw
import           Foreign.C.Enum        (callErrFun, callErrFun_, toCEnum)
import           Network.Tox.C.Marshal (getFixedBytesErr, withBytesLen,
                                        withFixedBytes, withMaybeFixedBytes)
import           Network.Tox.C.Types   (ErrFileById, ErrFileControl, ErrFileGet,
                                        ErrFileSeek, ErrFileSend,
                                        ErrFileSendChunk, FileControl, FileId,
                                        FileKind (..), FileNumber (..),
                                        FriendNumber (..), Tox (..))

-- | Sends a file control command to a friend for a given file transfer.
--
-- * @friendNumber@: The friend number of the friend the file is being
--   transferred to or received from.
-- * @fileNumber@: The friend-specific identifier for the file transfer.
-- * @control@: The control command to send.
toxFileControl
    :: Tox
    -> FriendNumber
    -> FileNumber
    -> FileControl
    -> IO (Either ErrFileControl ())
toxFileControl (Tox tox) (FriendNumber friendNumber) (FileNumber fileNumber)
    control =
    callErrFun_ $
        Raw.tox_file_control tox friendNumber fileNumber (toCEnum control)

-- | Sends a file seek control command to a friend for a given file transfer.
--
-- This function can only be called to resume a file transfer right before
-- TOX_FILE_CONTROL_RESUME is sent.
--
-- * @friendNumber@: The friend number of the friend the file is being
--   received from.
-- * @fileNumber@: The friend-specific identifier for the file transfer.
-- * @position@: The position that the file should be seeked to.
toxFileSeek
    :: Tox -> FriendNumber -> FileNumber -> Word64 -> IO (Either ErrFileSeek ())
toxFileSeek (Tox tox) (FriendNumber friendNumber) (FileNumber fileNumber)
    position =
    callErrFun_ $ Raw.tox_file_seek tox friendNumber fileNumber position

-- | Copy the file id associated to the file transfer to a byte array.
--
-- * @friendNumber@: The friend number of the friend the file is being
--   transferred to or received from.
-- * @fileNumber@: The friend-specific identifier for the file transfer.
toxFileGetFileId
    :: Tox -> FriendNumber -> FileNumber -> IO (Either ErrFileGet FileId)
toxFileGetFileId (Tox tox) (FriendNumber friendNumber) (FileNumber fileNumber) =
    getFixedBytesErr $ Raw.tox_file_get_file_id tox friendNumber fileNumber

-- | Return the file number associated with the specified friend number and File
-- ID.
--
-- * @friendNumber@: The friend number of the friend the file is being sent to
--   or received from.
-- * @fileId@: A memory region of at least
--   'Network.Tox.C.Constants.toxFileIdLength' bytes.
toxFileById
    :: Tox -> FriendNumber -> FileId -> IO (Either ErrFileById FileNumber)
toxFileById (Tox tox) (FriendNumber friendNumber) fileId =
    withFixedBytes fileId $ \fileIdPtr ->
        fmap FileNumber
            <$> callErrFun (Raw.tox_file_by_id tox friendNumber fileIdPtr)

-- | Send a file transmission request.
--
-- Maximum filename length is 'Network.Tox.C.Constants.toxMaxFilenameLength'
-- bytes. The filename should be a plain file name, not a path with directory
-- names.
--
-- If a non-UINT64_MAX file size is provided, both sides can use it to track
-- sending progress. Set file size to UINT64_MAX for streaming data of unknown
-- size.
--
-- File transmission occurs in chunks requested through the @file_chunk_request@
-- event.
--
-- When a friend disconnects, Tox purges all file transfers for that friend.
--
-- If the file contents change during a transfer, the behaviour is unspecified
-- in general. The actual outcome depends on how the file changed and how the
-- client determines file size.
--
-- \- If the file size increased \- in streaming mode (file_size = UINT64_MAX),
-- the behaviour matches expectations. \- in file mode (file_size !=
-- UINT64_MAX), the file_chunk_request callback receives length = 0 when Tox
-- considers the transfer finished. If the client caches the original file size,
-- the transfer terminates normally. If the client re-reads the size, the client
-- assumes the friend cancelled the transfer. \- If the file size decreased \-
-- in streaming mode, the behaviour matches expectations. \- in file mode, the
-- callback returns 0 at the earlier end-of-file. This signals to the friend
-- that the transfer was cancelled. \- If the file contents changed \- before
-- the current read position, the local and remote files will differ after the
-- transfer terminates. \- after the current read position, the file transfer
-- succeeds as expected. \- In either case, both sides treat the transfer as
-- complete and successful.
--
-- * @friendNumber@: Friend number for the recipient.
--
-- * @kind@: Meaning of the file to send.
--
-- * @fileSize@: File size in bytes. Use UINT64_MAX for unknown or streaming
-- sizes.
--
-- * @fileId@: File identifier of length
-- 'Network.Tox.C.Constants.toxFileIdLength' to uniquely identify transfers
-- across Tox restarts. If NULL, the library generates a random identifier that
-- can be read with @tox_file_get_file_id()@.
--
-- * @filename@: File name sent with the request. This does not need to match
-- the actual name. If filename_length is 0, this parameter is ignored and can
-- be NULL.
toxFileSend
    :: Tox
    -> FriendNumber
    -> FileKind
    -> Word64
    -> Maybe FileId
    -> ByteString
    -> IO (Either ErrFileSend FileNumber)
toxFileSend (Tox tox) (FriendNumber friendNumber) (FileKind kind) fileSize
    fileId filename =
    withMaybeFixedBytes fileId $ \fileIdPtr ->
    withBytesLen filename $ \filenamePtr filenameLen ->
        fmap FileNumber
            <$> callErrFun
                (Raw.tox_file_send tox friendNumber kind fileSize fileIdPtr
                    filenamePtr filenameLen)

-- | Send a chunk of file data to a friend.
--
-- This function is called in response to the @file_chunk_request@ callback.
-- The length parameter should be equal to the one received though the
-- callback. If it is zero, the transfer is assumed complete. For files with
-- known size, Tox will know that the transfer is complete after the last byte
-- has been received, so it is not necessary (though not harmful) to send a
-- zero-length chunk to terminate. For streams, Tox will know that the
-- transfer is finished if a chunk with length less than the length requested
-- in the callback is sent.
--
-- * @friendNumber@: The friend number of the receiving friend for this file.
-- * @fileNumber@: The file transfer identifier returned by 'toxFileSend'.
-- * @position@: The file or stream position from which to continue reading.
toxFileSendChunk
    :: Tox
    -> FriendNumber
    -> FileNumber
    -> Word64
    -> ByteString
    -> IO (Either ErrFileSendChunk ())
toxFileSendChunk (Tox tox) (FriendNumber friendNumber) (FileNumber fileNumber)
    position data' =
    withBytesLen data' $ \dataPtr dataLen ->
        callErrFun_ $
            Raw.tox_file_send_chunk tox friendNumber fileNumber position dataPtr
                dataLen
