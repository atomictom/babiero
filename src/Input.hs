module Input (handleInput) where

import           Control.Lens
import qualified Graphics.Gloss.Interface.IO.Interact as Interact
import           World

keyDown :: Interact.KeyState -> Bool
keyDown Interact.Up   = False
keyDown Interact.Down = True

process :: Interact.Key -> Interact.KeyState -> PlayerCmds -> PlayerCmds
process (Interact.Char 'a') state input = input { left = keyDown state }
process (Interact.Char 'd') state input = input { right = keyDown state }
process (Interact.Char 'w') state input = input { jump = keyDown state }
process _ _ input                       = input

handleInput :: Interact.Event -> World -> World
handleInput (Interact.EventKey key state _ _) world = commands .~ process key state (world^.commands) $ world
handleInput _ world = world
