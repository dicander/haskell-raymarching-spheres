{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE RebindableSyntax     #-}
{-# LANGUAGE TypeFamilies         #-}
{-# LANGUAGE ScopedTypeVariables  #-}
{-# LANGUAGE TypeOperators        #-}
{-# LANGUAGE PatternSynonyms      #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module Main where

-- 1. Standard Prelude
import qualified Prelude as P
import Prelude (IO, Int, Float, Show(..), ($), (.), putStrLn, return, String, (>>=), (>>), Maybe(..), negate)
import Control.Monad (unless, void)
import Foreign.Ptr (Ptr, castPtr)

-- 2. Accelerate
import qualified Data.Array.Accelerate as A
import Data.Array.Accelerate hiding (
    V2, V3, V4, pattern V2, pattern V3, pattern V4,
    min, max, clamp, (++), (==), (/=), (<), (>), (<=), (>=), (&&), (||), not,
    fromIntegral, shiftL, (.|.), even, floor, negate
  )
import Data.Array.Accelerate.Data.Bits ((.|.), shiftL) 

-- 3. Raylib
import qualified Raylib.Core as RL
import qualified Raylib.Core.Textures as RL
import qualified Raylib.Core.Text as RL
import qualified Raylib.Types as RL
import qualified Raylib.Util as RL
import qualified Raylib.Util.Colors as RL

-- 4. Math & Backend
import Data.Array.Accelerate.Linear (V3(..), V2(..)) 
import qualified Data.Array.Accelerate.Linear as L 
import Data.Array.Accelerate.LLVM.Native as CPU
import Data.Array.Accelerate.Array.Unique (unsafeUniqueArrayPtr)
import Data.Array.Accelerate.Sugar.Array (Array(..))
import qualified Data.Array.Accelerate.Representation.Array as R

-- ============================================================================
-- SCENE CONSTANTS
-- ============================================================================

redCenter, blueCenter, greenCenter :: Exp (V3 Float)
redCenter   = constant (V3 1.0 1.0 1.1)
blueCenter  = constant (V3 (-1.2) 1.0 (-0.3))
greenCenter = constant (V3 0.8 1.0 (-1.5))

-- OPPOSING LIGHTS (Left and Right)
lightDir1, lightDir2 :: Exp (V3 Float)
-- Light 1: Coming from the Left/Front
lightDir1 = L.normalize (constant (V3 (-1.0) 0.5 0.5))
-- Light 2: Coming from the Right/Front
lightDir2 = L.normalize (constant (V3 1.0 0.5 0.5))

-- ============================================================================
-- SIGNED DISTANCE FUNCTIONS
-- ============================================================================

sdfSphere :: Exp (V3 Float) -> Exp (V3 Float) -> Exp Float -> Exp Float
sdfSphere p center radius = L.norm (p - center) - radius

sdfFloor :: Exp (V3 Float) -> Exp Float
sdfFloor p = 
  let V3 _ y _ = unlift p :: V3 (Exp Float)
  in y

sceneSDF :: Exp (V3 Float) -> Exp Float
sceneSDF p =
  let d1 = sdfSphere p redCenter 1.0
      d2 = sdfSphere p blueCenter 1.0
      d3 = sdfSphere p greenCenter 1.0
      d4 = sdfFloor p
  in A.min d1 (A.min d2 (A.min d3 d4))

calcNormal :: Exp (V3 Float) -> Exp (V3 Float)
calcNormal p = L.normalize (lift (V3 nx ny nz))
  where
    e = 0.001
    nx = sceneSDF (p + constant (V3 e 0.0 0.0)) - sceneSDF (p - constant (V3 e 0.0 0.0))
    ny = sceneSDF (p + constant (V3 0.0 e 0.0)) - sceneSDF (p - constant (V3 0.0 e 0.0))
    nz = sceneSDF (p + constant (V3 0.0 0.0 e)) - sceneSDF (p - constant (V3 0.0 0.0 e))

-- ============================================================================
-- RAY MARCHING
-- ============================================================================

rayMarch :: Exp (V3 Float) -> Exp (V3 Float) -> Exp Float
rayMarch ro rd =
  let cond state = 
        let (t, d) = unlift state :: (Exp Float, Exp Float)
        in t A.< 60.0 A.&& d A.> 0.001

      step state =
        let (t, _) = unlift state :: (Exp Float, Exp Float)
            p      = ro + (lift t L.*^ rd)
            d      = sceneSDF p
        in lift (t + d, d)

      initial = lift (0.0 :: Float, 1.0 :: Float)
      finalState = A.while cond step initial
      (finalT, _) = unlift finalState :: (Exp Float, Exp Float)
  in finalT

calcShadow :: Exp (V3 Float) -> Exp (V3 Float) -> Exp Float -> Exp Float
calcShadow p lDir k =
  let ro = p + (lDir L.^* 0.02) -- Increased bias slightly to 0.02 to prevent acne on floor
      initial = lift (0.0 :: Float, 1.0 :: Float)
      
      cond state =
         let (t, res) = unlift state :: (Exp Float, Exp Float)
         in t A.< 20.0 A.&& res A.> 0.001
      
      step state = 
         let (t, res) = unlift state :: (Exp Float, Exp Float)
             h = sceneSDF (ro + lDir L.^* t)
             res' = A.min res (k * h / t)
             t'   = t + A.max 0.02 h
         in lift (t', res')
      
      finalState = A.while cond step initial
      (_, shadowFactor) = unlift finalState :: (Exp Float, Exp Float)
  in A.max 0.0 (A.min 1.0 shadowFactor)

-- ============================================================================
-- MATERIALS
-- ============================================================================

getObjColor :: Exp (V3 Float) -> Exp (V3 Float)
getObjColor p =
  let dRed   = sdfSphere p redCenter 1.0
      dBlue  = sdfSphere p blueCenter 1.0
      dGreen = sdfSphere p greenCenter 1.0
      
      cRed   = constant (V3 0.8 0.1 0.1)
      cGreen = constant (V3 0.1 0.8 0.1)
      cBlue  = constant (V3 0.1 0.1 0.8)
      
      V3 px _ pz = unlift p :: V3 (Exp Float)
      fx = A.floor px :: Exp Int
      fz = A.floor pz :: Exp Int
      isCheck = A.even (fx + fz)
      -- High contrast checkerboard
      cFloor  = if isCheck then constant (V3 0.8 0.8 0.8) else constant (V3 0.1 0.1 0.1)

      eps = 0.01
  in if dRed A.< eps then cRed
     else if dBlue A.< eps then cBlue
     else if dGreen A.< eps then cGreen
     else cFloor

getObjReflect :: Exp (V3 Float) -> Exp Float
getObjReflect p =
  let dRed   = sdfSphere p redCenter 1.0
      dBlue  = sdfSphere p blueCenter 1.0
      dGreen = sdfSphere p greenCenter 1.0
      eps = 0.01
  -- Spheres are fairly reflective (0.5), Floor is slightly reflective (0.3)
  in if dRed A.< eps then 0.5
     else if dBlue A.< eps then 0.5
     else if dGreen A.< eps then 0.5
     else 0.3

-- Direct Lighting Calculation (Diffuse + Specular + Shadow)
calculateDirectLight :: Exp (V3 Float) -> Exp (V3 Float) -> Exp (V3 Float) -> Exp (V3 Float) -> Exp (V3 Float)
calculateDirectLight p n viewDir albedo =
    let 
        -- Light 1 (Left)
        diff1 = A.max 0.0 (L.dot n lightDir1)
        shad1 = calcShadow p lightDir1 16.0 
        spec1 = (A.max 0.0 (L.dot (L.normalize (lightDir1 + viewDir)) n)) ** 32.0
        
        -- Reduced intensity to 0.7 to fix "Too Bright"
        col1  = (albedo L.^* diff1 + constant (V3 1.0 1.0 1.0) L.^* spec1) * constant (V3 0.7 0.7 0.6) L.^* shad1

        -- Light 2 (Right)
        diff2 = A.max 0.0 (L.dot n lightDir2)
        shad2 = calcShadow p lightDir2 16.0
        spec2 = (A.max 0.0 (L.dot (L.normalize (lightDir2 + viewDir)) n)) ** 32.0
        
        -- Reduced intensity to 0.6
        col2  = (albedo L.^* diff2 + constant (V3 1.0 1.0 1.0) L.^* spec2) * constant (V3 0.6 0.6 0.7) L.^* shad2

        -- Low ambient to ensure black squares stay dark
        ambient = albedo L.^* 0.02
    in col1 + col2 + ambient

-- ============================================================================
-- KERNEL
-- ============================================================================

packColor :: Exp (V3 Float) -> Exp A.Word32
packColor v = 
  let V3 r g b = unlift v :: V3 (Exp Float)
      -- Gamma Correction
      r_corr = A.sqrt r
      g_corr = A.sqrt g
      b_corr = A.sqrt b
      
      toW8 f = A.fromIntegral (A.floor (A.min (f * 255.0) 255.0) :: Exp Int)
      r' = toW8 r_corr
      g' = toW8 g_corr
      b' = toW8 b_corr
      a' = 255 :: Exp A.Word32
  in r' .|. (g' `shiftL` 8) .|. (b' `shiftL` 16) .|. (a' `shiftL` 24)

-- Render Pixel with 4 Bounces
renderPixel :: Exp Int -> Exp Int -> Exp Float -> Exp DIM2 -> Exp A.Word32
renderPixel width height time ix =
  let Z :. y :. x = unlift ix
      
      wf = A.fromIntegral width  :: Exp Float
      hf = A.fromIntegral height :: Exp Float
      xf = A.fromIntegral x      :: Exp Float
      yf = A.fromIntegral y      :: Exp Float

      uvX = (xf / wf) * 2.0 - 1.0
      uvY = 1.0 - (yf / hf) * 2.0 
      aspect = wf / hf
      
      -- Orbiting Camera
      camX = A.sin (time * 0.2) * 6.0
      camZ = A.cos (time * 0.2) * 6.0
      roInit = lift (V3 camX 4.0 camZ) :: Exp (V3 Float)
      
      ta = constant (V3 0.0 1.0 0.0) 
      ww = L.normalize (ta - roInit)
      uu = L.normalize (L.cross ww (constant (V3 0.0 1.0 0.0)))
      vv = L.cross uu ww
      
      rdInit = L.normalize (uu L.^* (uvX * aspect) + vv L.^* uvY + ww L.^* 1.5)

      -- RECURSIVE RAY TRACING LOOP (Unrolled 4 times via While Loop)
      -- State: (CurrentRO, CurrentRD, AccumulatedColor, AttenuationMask, BounceCount)
      initialState = lift (roInit, rdInit, constant (V3 0.0 0.0 0.0) :: Exp (V3 Float), constant (V3 1.0 1.0 1.0) :: Exp (V3 Float), 0 :: Exp Int)

      -- Loop Condition: Less than 4 bounces AND Attenuation is strong enough to matter
      loopCond state = 
        let (_, _, _, att, i) = unlift state :: (Exp (V3 Float), Exp (V3 Float), Exp (V3 Float), Exp (V3 Float), Exp Int)
        in i A.< 4 A.&& (L.norm att A.> 0.01)

      -- Loop Body: Trace -> Hit -> Accumulate Light -> Reflect
      loopStep state =
        let (ro, rd, accum, att, i) = unlift state :: (Exp (V3 Float), Exp (V3 Float), Exp (V3 Float), Exp (V3 Float), Exp Int)
            
            -- 1. March Ray
            dist = rayMarch ro rd
            
            -- 2. Check Hit
            hitSky = dist A.>= 60.0
            
            -- Sky Color
            skyCol = constant (V3 0.5 0.7 0.9)

            -- Surface Data
            p = ro + (rd L.^* dist)
            n = calcNormal p
            matCol = getObjColor p
            reflectivity = getObjReflect p
            
            -- Calculate Lighting for this hit
            directLight = calculateDirectLight p n (A.negate rd) matCol
            
            -- If we hit sky, add sky color * attenuation and stop (by zeroing attenuation)
            -- If we hit object, add light * attenuation, then attenuate for next bounce
            
            newAccum = if hitSky 
                       then accum + (skyCol * att)
                       else accum + (directLight * att)
            
            newAtt = if hitSky
                     then constant (V3 0.0 0.0 0.0) -- Stop bouncing
                     else att L.^* reflectivity     -- Diminish by reflectivity
            
            -- Prepare next ray
            nextRo = p + n L.^* 0.02 -- Offset to prevent self-intersection
            nextRd = rd - n L.^* (2.0 * L.dot n rd) -- Reflect vector

        in lift (nextRo, nextRd, newAccum, newAtt, i + 1)

      -- Execute Loop
      finalState = A.while loopCond loopStep initialState
      
      (_, _, finalColor, _, _) = unlift finalState :: (Exp (V3 Float), Exp (V3 Float), Exp (V3 Float), Exp (V3 Float), Exp Int)

  in packColor finalColor

-- ============================================================================
-- MAIN LOOP
-- ============================================================================

main :: IO ()
main = do
  let w = 800 :: Int
  let h = 600 :: Int

  window <- RL.initWindow w h "Haskell Raymarching - 4 Bounces"
  RL.setTargetFPS 60

  emptyImg <- RL.genImageColor w h RL.black
  texture  <- RL.loadTextureFromImage emptyImg

  RL.whileWindowOpen0 $ do
    time <- P.realToFrac P.<$> RL.getTime
    
    let arr = CPU.run $ A.generate (constant (Z :. h :. w)) 
                                   (renderPixel (constant w) (constant h) (constant time))

    let (Array reprArray) = arr
    let (R.Array _sh adata) = reprArray
    let ptr = unsafeUniqueArrayPtr adata
    
    RL.updateTexture texture (castPtr ptr)

    RL.drawing $ do
      RL.clearBackground RL.rayWhite
      RL.drawTexture texture 0 0 RL.white
      RL.drawFPS 10 10

  RL.closeWindow (Just window)