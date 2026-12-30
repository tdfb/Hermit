{-# LANGUAGE OverloadedStrings, OverloadedLabels #-}

-- | A small ring that fills as a chat fills the model's context, and says how
-- full it is when clicked.
module Gauge (newGauge) where

import Control.Monad
import Data.GI.Base
import Data.IORef
import Data.Text (Text)
import qualified GI.Cairo.Render as Cairo
import GI.Cairo.Render.Connector (renderWithContext)
import qualified GI.Gdk as Gdk
import qualified GI.Gtk as Gtk

import Widgets

-- | The ring, as a button, and a way to set how full it is (Nothing if not
-- known) and what clicking it says.
newGauge :: IO (Gtk.Button, Maybe Double -> Text -> IO ())
newGauge = do
  area <- new Gtk.DrawingArea [#widthRequest := 20, #heightRequest := 20]
  button <- new Gtk.Button
    [#valign := Gtk.AlignCenter, #marginEnd := 6, #focusOnClick := False]
  styled "flat" button
  #add button area
  note <- label ""
  set note [#maxWidthChars := 36, #margin := 10]
  popover <- new Gtk.Popover [#relativeTo := button, #position := Gtk.PositionTypeTop]
  styled "note-popup" popover
  #add popover note
  _ <- on button #clicked $ #show note >> #popup popover
  level <- newIORef Nothing
  _ <- on area #draw $ \context -> do
    full <- readIORef level
    style <- #getStyleContext area
    width <- fromIntegral <$> #getAllocatedWidth area
    height <- fromIntegral <$> #getAllocatedHeight area
    -- the theme's colours, so the ring suits each theme
    let colour name = do
          (found, rgba) <- Gtk.styleContextLookupColor style name
          if not found then pure (0.5, 0.5, 0.5, 1) else
            (,,,) <$> Gdk.getRGBARed rgba <*> Gdk.getRGBAGreen rgba
                  <*> Gdk.getRGBABlue rgba <*> Gdk.getRGBAAlpha rgba
        paint (r, g, b, a) = Cairo.setSourceRGBA r g b a
    track <- colour "hm_muted"
    ink <- colour "hm_fg"
    -- amber and red mean the same in every theme, added ones included
    let used = case full of
          Just f | f >= 1 -> (0.9, 0.28, 0.3, 1)
                 | f >= 0.8 -> (0.88, 0.54, 0.12, 1)
          _ -> ink
    let x = width / 2
        y = height / 2
        radius = min width height / 2 - 2
        (r', g', b', a') = track
    flip renderWithContext context $ do
      Cairo.setLineWidth 3
      paint (r', g', b', a' * 0.45)
      Cairo.arc x y radius 0 (2 * pi)
      Cairo.stroke
      forM_ full $ \f -> when (f > 0) $ do
        paint used
        -- clockwise from the top; a sliver stays visible when nearly empty
        Cairo.arc x y radius (-pi / 2) (-pi / 2 + 2 * pi * max 0.03 (min 1 f))
        Cairo.stroke
    pure True
  let set' full said = do
        writeIORef level full
        #setText note said
        #queueDraw area
  set' Nothing "Context use shows here after a reply, if the server reports its context length."
  pure (button, set')
