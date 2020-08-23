module Input (handleInput) where

import           Control.Lens
import qualified Graphics.Gloss.Interface.IO.Interact as Interact
import           World


keyDown :: Interact.KeyState -> Bool
keyDown Interact.Up   = False
keyDown Interact.Down = True

process :: Interact.Key -> Interact.KeyState -> PlayerCmds -> PlayerCmds
process (Interact.Char 'a') state input = input & moveLeft .~  keyDown state
process (Interact.Char 'd') state input = input & moveRight .~ keyDown state
process (Interact.Char 'k') state input = input & respawn .~ keyDown state
process (Interact.Char 'w') state input = input & jump .~ keyDown state
process (Interact.SpecialKey Interact.KeySpace) state input = input & jump .~ keyDown state
process (Interact.MouseButton Interact.LeftButton) state input = input & shoot .~ keyDown state
process _ _ input                       = input

handleInput :: Interact.Event -> World -> World
handleInput (Interact.EventKey key state _ _) world = world & commands .~ process key state (world^.commands)
handleInput (Interact.EventMotion vector) world = world & commands.aim .~ vector
handleInput _ world = world
