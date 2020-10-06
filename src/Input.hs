module Input (handleInput) where

import           Control.Lens
import qualified Graphics.Gloss.Interface.IO.Interact as Interact
import           Menu
import           World

type Vector = (Float, Float)

keyDown :: Interact.KeyState -> Bool
keyDown Interact.Up   = False
keyDown Interact.Down = True

processGameKey :: Interact.Key -> Interact.KeyState -> PlayerCmds -> PlayerCmds
processGameKey (Interact.Char 'a') state input = input & moveLeft .~  keyDown state
processGameKey (Interact.Char 'd') state input = input & moveRight .~ keyDown state
processGameKey (Interact.Char 'k') state input = input & respawn .~ keyDown state
processGameKey (Interact.Char 'w') state input = input & jump .~ keyDown state
processGameKey (Interact.SpecialKey Interact.KeySpace) state input = input & jump .~ keyDown state
processGameKey (Interact.SpecialKey Interact.KeyBackspace) state input = input & fastExit .~ keyDown state
processGameKey (Interact.SpecialKey Interact.KeyEsc) state input = input & pause .~ keyDown state
processGameKey (Interact.MouseButton Interact.LeftButton) state input = input & shoot .~ keyDown state
processGameKey _ _ input                       = input

processGameMotion :: Vector -> World -> World
processGameMotion vector world = world & commands.aim .~ vector

processMenuKey :: Interact.Event -> World -> World
processMenuKey (Interact.EventKey key state _ pos) world = world

process :: Interact.Event -> World -> World
process event@(Interact.EventKey key state _ _) world =
  if world^.paused
     then processMenuKey event world
     else world & commands .~ processGameKey key state (world^.commands)
process (Interact.EventMotion vector) world = processGameMotion vector world
process _ world = world

handleInput :: Interact.Event -> World -> IO World
handleInput event world = return $ process event world
