module Input (handleInput) where

import qualified Graphics.Gloss.Interface.IO.Interact as Interact
import           World

handleInput :: Interact.Event -> World -> World
handleInput (Interact.EventKey key state _ _) world = world { commands = process key state (commands world) }
  where
    process :: Interact.Key -> Interact.KeyState -> PlayerCmds -> PlayerCmds
    process (Interact.Char 'a') state input = input { left = keyDown state }
    process (Interact.Char 'd') state input = input { right = keyDown state }
    process (Interact.Char 'w') state input = input { jump = keyDown state }
    process _ _ input                       = input
    keyDown :: Interact.KeyState -> Bool
    keyDown Interact.Up   = False
    keyDown Interact.Down = True
handleInput _ world = world
