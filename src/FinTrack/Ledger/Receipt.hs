-- | Receipts: the files that prove an entry.
module FinTrack.Ledger.Receipt
  ( Receipt (..)
  , check
  , formatOf
  , Format (..)
  , mediaType
  , maximumBytes
  , maximumBytesOfOwner
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.ByteString.Base64 qualified as Base64
import Data.List (find)
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1)
import Data.UUID.Types (UUID)

-- | A file and the entry that it proves.
data Receipt = Receipt
  { transaction :: UUID
  , content :: ByteString
  }
  deriving stock (Eq, Show)

-- | The files that prove an entry. None of them runs code in the page that shows it.
data Format
  = Jpeg
  | Png
  | Webp
  | Pdf
  deriving stock (Bounded, Enum, Eq, Show)

-- | The largest file: 2 MB.
maximumBytes :: Int
maximumBytes = 2 * 1024 * 1024

-- | What the files of an owner add up to: 20 MB. With it, the backup of everything still
-- fits in one request.
maximumBytesOfOwner :: Int
maximumBytesOfOwner = 20 * 1024 * 1024

-- | Accepts a file that has one of the formats. A failure has the name of the field.
check :: ByteString -> Either [Text] Format
check content = maybe (Left ["receipt"]) Right (formatOf content)

-- | Tells what a file is from what it has: what the client says about it is never trusted.
formatOf :: ByteString -> Maybe Format
formatOf content = find hasMark [minBound ..]
 where
  hasMark = \case
    Jpeg -> "\xff\xd8\xff" `Bytes.isPrefixOf` content
    Png -> "\x89PNG\r\n\x1a\n" `Bytes.isPrefixOf` content
    -- The size of the file is between the two marks.
    Webp -> "RIFF" `Bytes.isPrefixOf` content && "WEBP" `Bytes.isPrefixOf` Bytes.drop 8 content
    Pdf -> "%PDF-" `Bytes.isPrefixOf` content

-- | The name of the format in HTTP.
mediaType :: Format -> ByteString
mediaType = \case
  Jpeg -> "image/jpeg"
  Png -> "image/png"
  Webp -> "image/webp"
  Pdf -> "application/pdf"

instance ToJSON Receipt where
  toJSON receipt =
    object
      [ "transaction_id" .= receipt.transaction
      , "content" .= decodeLatin1 (Base64.encode receipt.content)
      ]
