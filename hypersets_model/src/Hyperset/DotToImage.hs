{-|
Module      : Hyperset.DotToImage
Description : Module responsible for the conversion from .dot to image format
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.DotToImage where 

import System.Process (callProcess)
import System.Exit (ExitCode)

-- | Converts input.dot -> output.png using dot
dotToPng :: FilePath -> FilePath -> IO ()
dotToPng dotFile outPng = do
    callProcess "dot" ["-Tpng", dotFile, "-o", outPng]