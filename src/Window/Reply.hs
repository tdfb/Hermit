{-# LANGUAGE LambdaCase, OverloadedStrings, OverloadedLabels #-}

-- | Putting entries on screen, including a reply as it streams in.
module Window.Reply (addEntry, addText, sealReply, addNote, finish, addThought) where

import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T

import Diff (inOrder)
import Store
import Think
import qualified Transcript as View
import Transcript (ReplyView (..))
import Widgets

import Window.Composer
import Window.Models
import Window.State
import Window.Voice

-- | Append one entry to the screen.
addEntry :: App -> Entry -> IO ()
addEntry app entry = case entry of
  User t _ -> do
    View.addUser (column app) t >>= writeIORef (userRow app) . Just
    writeIORef (replyRow app) Nothing
  Reply m thought t -> do
    source <- newIORef t
    title <- titles app
    view <- View.addReply (column app) (title m, m) source
    writeIORef (replyRow app) (Just (replyButtons view))
    View.showThought view True thought
    unless (T.null t) $ View.fill (replyTo app) (replyBody view) t >> #show (replyCopy view)
    offerReading app view source
  Note t -> View.addNote (column app) t

-- | The reply being streamed, starting one if needed.
liveReply :: App -> Text -> IO Live
liveReply app model = readIORef (live app) >>= \case
  Just current' -> pure current'
  Nothing -> do
    modifyIORef (pending app) (Reply model "" "" :)
    source <- newIORef ""
    title <- titles app
    view <- View.addReply (column app) (title model, model) source
    writeIORef (replyRow app) (Just (replyButtons view))
    shown <- label ""
    set shown [#selectable := True]
    #packStart (replyBody view) shown False False 0
    #show shown
    made <- Live view shown source <$> newIORef "" <*> newIORef ""
    writeIORef (live app) (Just made)
    pure made

addText, addThought :: App -> Text -> Text -> IO ()
addText app model piece = do
  l <- liveReply app model
  modifyIORef (liveRaw l) (<> T.filter (/= '\0') piece)
  update app l
addThought app model piece = do
  l <- liveReply app model
  modifyIORef (liveReasoning l) (<> T.filter (/= '\0') piece)
  update app l

-- | Streamed text is shown as typed until the reply ends, then formatted.
update :: App -> Live -> IO ()
update app l = do
  (inline, answer) <- splitThink <$> readIORef (liveRaw l)
  thought <- (<> inline) <$> readIORef (liveReasoning l)
  writeIORef (liveSource l) answer
  View.showThought (liveView l) (not (T.null answer)) thought
  #setText (liveShown l) (inOrder answer)
  unless (T.null answer) $ #show (replyCopy (liveView l))
  modifyIORef (pending app) $ \es -> case es of
    (Reply m _ _ : rest) -> Reply m thought answer : rest
    _ -> es

-- | The reply being streamed is complete: format it.
sealReply :: App -> IO ()
sealReply app = do
  readIORef (live app) >>= mapM_ (\l -> do
    let view = liveView l
    (inline, _) <- splitThink <$> readIORef (liveRaw l)
    thought <- (<> inline) <$> readIORef (liveReasoning l)
    View.showThought view True thought
    answer <- readIORef (liveSource l)
    unless (T.null answer) $ View.fill (replyTo app) (replyBody view) answer
    offerReading app view (liveSource l)
    #destroy (liveShown l))  -- after adding, so the view doesn't jump
  writeIORef (live app) Nothing

addNote :: App -> Text -> IO ()
addNote app s = do
  sealReply app
  modifyIORef (pending app) (Note s :)
  addEntry app (Note s)

-- | Move the pending reply into the chat and save it.
finish :: App -> IO ()
finish app = do
  new' <- reverse <$> atomicModifyIORef' (pending app) ([],)
  unless (null new') $ do
    c <- readIORef (current app)
    commit app c { chatLog = chatLog c ++ new' }
