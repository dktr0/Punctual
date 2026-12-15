module Sample where

import Prelude ((*),(-),(+),bind,(<>),($),(/),pure)
import Data.Number as Number
import Data.Either (Either(..))

import Number as Number
import String (namedFunction,namedBinaryFunction)
import SignalInfo (emptySignalInfo)
import Signal (Signal(..),unaryFunction,binaryFunction,Sample,audioOnly,toSample,divSafe,showSafeAudio)
import T (T,assignShader,webGl2)


-- constants and semi-constants

pi :: Sample
pi = toSample Number.pi

twoPi :: Sample
twoPi = (toSample Number.pi) * (toSample 2.0)

audioSampleRate :: Sample
audioSampleRate = Signal { audio: Right "sampleRate", video: Left 0.0, signalInfo: emptySignalInfo }


-- unary functions :: Sample -> Sample

sin :: Sample -> Sample
sin = unaryFunction Number.sin (namedFunction "Math.sin") (namedFunction "sin")

cos :: Sample -> Sample
cos = unaryFunction Number.cos (namedFunction "Math.cos") (namedFunction "cos")

tan :: Sample -> Sample
tan = unaryFunction Number.tan (namedFunction "Math.tan") (namedFunction "tan")

asin :: Sample -> Sample
asin = unaryFunction Number.asin (namedFunction "Math.asin") (namedFunction "asin")

acos :: Sample -> Sample
acos = unaryFunction Number.acos (namedFunction "Math.acos") (namedFunction "acos")

atan :: Sample -> Sample
atan = unaryFunction Number.atan (namedFunction "Math.atan") (namedFunction "atan")

bipolar :: Sample -> Sample
bipolar x = (x * toSample 2.0) - toSample 1.0

unipolar :: Sample -> Sample
unipolar x = (x * toSample 0.5) + toSample 0.5

midicps :: Sample -> Sample
midicps x = toSample 440.0 * (pow (toSample 2.0) ((x - toSample 69.0) / toSample 12.0))

cpsmidi :: Sample -> Sample
cpsmidi x = toSample 69.0 + (toSample 12.0 * (log2 (x / toSample 440.0)))

dbamp :: Sample -> Sample
dbamp x = pow (toSample 10.0) (x / toSample 20.0)

ampdb :: Sample -> Sample
ampdb x = toSample 20.0 * log10 x

abs :: Sample -> Sample
abs = unaryFunction Number.abs (namedFunction "Math.abs") (namedFunction "abs")

log :: Sample -> Sample
log = unaryFunction Number.log (namedFunction "Math.log") (namedFunction "log")

log2 :: Sample -> Sample
log2 = unaryFunction Number.log2 (namedFunction "Math.log2") (namedFunction "log2")

log10 :: Sample -> Sample
log10 = unaryFunction Number.log10 (namedFunction "Math.log10") (\x -> "(log(" <> x <> ")/log(10.))")

ceil :: Sample -> Sample
ceil = unaryFunction Number.ceil (namedFunction "Math.ceil") (namedFunction "ceil")

exp :: Sample -> Sample
exp = unaryFunction Number.exp (namedFunction "Math.exp") (namedFunction "exp")

floor :: Sample -> Sample
floor = unaryFunction Number.floor (namedFunction "Math.floor") (namedFunction "floor")

sign :: Sample -> Sample
sign = unaryFunction Number.sign (namedFunction "Math.sign") (namedFunction "sign")

sqrt :: Sample -> Sample
sqrt = unaryFunction Number.sqrt (namedFunction "Math.sqrt") (namedFunction "sqrt")

fract :: Sample -> Sample
fract = unaryFunction Number.fract (\x -> "Math.abs(" <> x <> "%1)") (namedFunction "fract")


-- unary functions :: Sample -> T Sample
-- the monadic form is required, for example, for functions that require assignment and/or different implentations on WebGL 1 vs 2

cbrt :: Sample -> T Sample 
cbrt y = do
  y' <- assignShader y
  pure $ unaryFunction Number.cbrt (namedFunction "Math.cbrt") (\x -> "(exp(log(abs(" <> x <> "))/3.)*sign(" <> x <> "))") y'

unaryFunctionWebGl1v2 :: (Number -> Number) -> String -> String -> (String -> String) -> Sample -> T Sample
unaryFunctionWebGl1v2 numberF audioF webGl2F webGl1F x = do
  gl2 <- webGl2
  case gl2 of
    true -> pure $ unaryFunction numberF (namedFunction audioF) (namedFunction webGl2F) x
    false -> do
      x' <- assignShader x
      assignShader $ unaryFunction numberF (namedFunction audioF) webGl1F x'

acosh :: Sample -> T Sample
acosh = unaryFunctionWebGl1v2 Number.acosh "Math.acosh" "acosh" (\x -> "log(" <> x <> "+sqrt(" <> x <> "*" <> x <> "-1.))")

asinh :: Sample -> T Sample
asinh = unaryFunctionWebGl1v2 Number.asinh "Math.asinh" "asinh" (\x -> "log(" <> x <> "+sqrt(" <> x <> "*" <> x <> "+1.))")

atanh :: Sample -> T Sample
atanh = unaryFunctionWebGl1v2 Number.atanh "Math.atanh" "atanh" (\x -> "(log((1.+" <> x <> ")/1.-" <> x <> ")/2.)")

cosh :: Sample -> T Sample
cosh = unaryFunctionWebGl1v2 Number.cosh "Math.cosh" "cosh" (\x -> "((exp(" <> x <> ")+exp(" <> x <> "*(-1.)))/2.)")

sinh :: Sample -> T Sample
sinh = unaryFunctionWebGl1v2 Number.sinh "Math.sinh" "sinh" (\x -> "((exp(" <> x <> ")-exp(" <> x <> "*(-1.)))/2.)")

tanh :: Sample -> T Sample
tanh = unaryFunctionWebGl1v2 Number.tanh "Math.tanh" "tanh" (\x -> "(((exp(" <> x <> ")-exp(" <> x <> "*(-1.)))/2.)/((exp(" <> x <> ")+exp(" <> x <> "*(-1.)))/2.))")

trunc :: Sample -> T Sample 
trunc = unaryFunctionWebGl1v2 Number.trunc "Math.trunc" "trunc" (\x -> "(sign(" <> x <> ")*floor(abs(" <> x <> ")))")

round :: Sample -> T Sample
round = unaryFunctionWebGl1v2 Number.round "Math.round" "round" (\x -> "floor(" <> x <> "+0.5)")


-- binary functions :: Sample -> Sample -> Sample

pow :: Sample -> Sample -> Sample
pow = binaryFunction Number.pow (namedBinaryFunction "Math.pow") (namedBinaryFunction "pow")
