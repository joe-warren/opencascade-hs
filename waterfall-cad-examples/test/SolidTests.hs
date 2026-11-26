module SolidTests
( solidTests
) where

import qualified Waterfall.Solid as Solid
import qualified Waterfall.Booleans as Booleans
import qualified Waterfall.Transforms as Transforms
import qualified Waterfall.Revolution as Revolution
import qualified Waterfall.Sweep as Sweep
import qualified Waterfall.TwoD.Shape as TwoD.Shape
import qualified Waterfall.TwoD.Transforms as TwoD.Transforms
import qualified Waterfall.TwoD.Offset as TwoD.Offset
import qualified Waterfall.Offset as Offset
import qualified Waterfall.Path as Path
import qualified Waterfall.BoundingBox.AxisAligned as AABB
import qualified Waterfall.BoundingBox.Oriented as OBB
import Linear (V2 (..), V3 (..), V4 (..), unit, zero, _x, _y, _z, (^*), normalize, identity, outer, (!-!), distance, norm)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import qualified Waterfall.Fillet as Fillet
import Control.Exception (evaluate)
import Data.Function ((&))
import Data.List (sort)
import Data.Maybe (isNothing)
import Control.Monad (void)
import Assertions

solidTests :: TestTree
solidTests = testGroup "Solid"
    [ testGroup "looseParts"
        [ testCase "mempty has no parts" $
            assertEqual "" 0 (length (Solid.looseParts mempty))

        , testCase "emptySolid has no parts" $
            assertEqual "" 0 (length (Solid.looseParts Solid.emptySolid))

        , testCase "a difference that removes everything has no parts" $
            assertEqual "" 0
                (length (Solid.looseParts
                    (Solid.centeredCube `Booleans.difference` Transforms.scale (V3 3 3 3) Solid.centeredCube)))

        , testCase "a single solid is one part" $
            assertEqual "" 1 (length (Solid.looseParts Solid.unitSphere))

        , testCase "overlapping solids fuse into one part" $
            assertEqual "" 1
                (length (Solid.looseParts
                    (Solid.centeredCube <> Transforms.translate (unit _x ^* 0.5) Solid.centeredCube)))

        , testCase "separate solids are separate parts" $
            assertEqual "" 2
                (length (Solid.looseParts
                    (Solid.centeredCube <> Transforms.translate (unit _x ^* 3) Solid.centeredCube)))

        , testCase "parts preserve volume" $
            let parts = Solid.looseParts
                    (Solid.centeredCube <> Transforms.translate (unit _x ^* 3) Solid.centeredCube)
            in assertBool "each part has unit volume" (all ((< 1e-6) . abs . subtract 1 . Solid.volume) parts)
        ]
    , testGroup "revolution"
        [ testCase "revolution of emptyShape has zero volume" $
            let part = Revolution.revolution mempty 
            in assertBool "part has zero volume" (abs (Solid.volume part) < 1e-6)
        ]
    , testGroup "fillet"
        [ testCase "fillet of sphere is noop" $
            let part = Fillet.roundConditionalFillet (Fillet.whenEndpointsNearlyEqual _z 0.1) Solid.unitSphere
            in assertBool "part has correct volume" (abs (Solid.volume part - 4*pi/3) < 1e-4)
        , testCase "different fillet of sphere is noop" $
            let part = Fillet.roundFillet 0.1 Solid.unitSphere
            in assertBool "part has correct volume" (abs (Solid.volume part - 4*pi/3) < 1e-4)
        , testCase "fillet of capsule is noop" $
            let capsule = Solid.unitCylinder <> Solid.unitSphere <> Transforms.translate (unit _z) Solid.unitSphere
                part = Fillet.roundFillet 0.1 capsule
            in assertBool "part has correct volume" (abs (Solid.volume part - 7*pi/3) < 1e-4)
        ]
    , testGroup "volume"
        [ testCase "volume of sphere" $
            assertBool "sphere has correct volume" (abs (Solid.volume Solid.unitSphere - 4*pi/3) < 1e-4)
        , testCase "volume of prism of empty shape" $ 
            assertEqual "volume is zero" 0.0 (Solid.volume . Solid.prism 1.0 . TwoD.Shape.makeShape $ mempty)
        ]
    , testGroup "transforms" 
        [ testCase "scale by zero" .
            assertEqual "volume is zero" 0.0 . Solid.volume . Transforms.scale zero $ Solid.unitCube
        , testCase "scale by vector with zero element" (
            let s = Transforms.scale (V3 1 0 0.5) $ Solid.unitCube
            in (assertEqual "volume is zero" 0.0 . Solid.volume $ s)            
                <> (assertApproxEqual "volume with union is correct" 1e-6 1.0 . Solid.volume . (<> Solid.centeredCube) $ s)
                <> (assertEqual "union has one part" 1 . length . Solid.looseParts . (<> Solid.centeredCube) $ s)
                <> (assertEqual "has no parts" 0 . length . Solid.looseParts $ s)
        )
        , testCase "uScale by zero" .
            assertEqual "volume is zero" 0.0 . Solid.volume . Transforms.uScale 0 $ Solid.unitCube
        , testCase "matTransform by zero matrix" (
            let s = Transforms.matTransform zero Solid.unitCube
            in (assertEqual "volume is zero" 0.0 . Solid.volume $ s)
                <> (assertEqual "has no parts" 0 . length . Solid.looseParts $ s)
        )
        , testCase "matTransform by translation with zero linear part" (
            let s = Transforms.matTransform (V3 (V4 0 0 0 1) (V4 0 0 0 2) (V4 0 0 0 3)) Solid.unitCube
            in (assertEqual "volume is zero" 0.0 . Solid.volume $ s)
                <> (assertEqual "has no parts" 0 . length . Solid.looseParts $ s)
        )
        , testCase "matTransform by singular diagonal matrix" (
            let s = Transforms.matTransform (V3 (V4 1 0 0 0) (V4 0 0 0 0) (V4 0 0 0.5 0)) Solid.unitCube
            in (assertEqual "volume is zero" 0.0 . Solid.volume $ s)
                <> (assertApproxEqual "volume with union is correct" 1e-6 1.0 . Solid.volume . (<> Solid.centeredCube) $ s)
                <> (assertEqual "has no parts" 0 . length . Solid.looseParts $ s)
        )
        , testCase "matTransform by singular matrix that is not axis aligned" (
            let s = Transforms.matTransform (V3 (V4 1 0 0 0) (V4 0 1 0 0) (V4 1 1 0 0)) Solid.unitCube
            in (assertEqual "volume is zero" 0.0 . Solid.volume $ s)
                <> (assertApproxEqual "volume with union is correct" 1e-6 1.0 . Solid.volume . (<> Solid.centeredCube) $ s)
                <> (assertEqual "has no parts" 0 . length . Solid.looseParts $ s)
        )
        , testCase "matTransform by rank one matrix" (
            let s = Transforms.matTransform (V3 (V4 1 1 1 0) (V4 1 1 1 0) (V4 1 1 1 0)) Solid.unitCube
            in (assertEqual "volume is zero" 0.0 . Solid.volume $ s)
                <> (assertApproxEqual "volume with union is correct" 1e-6 1.0 . Solid.volume . (<> Solid.centeredCube) $ s)
                <> (assertEqual "has no parts" 0 . length . Solid.looseParts $ s)
        )
        , testCase "matTransform by projection onto a plane" (
            let n = normalize (V3 1 2 3)
                projection = identity !-! outer n n
                s = Transforms.matTransform (fmap (\(V3 a b c) -> V4 a b c 0) projection) Solid.unitCube
            in (assertApproxEqual "volume with union is correct" 1e-6 1.0 . Solid.volume . (<> Solid.centeredCube) $ s)
                <> (assertEqual "has no parts" 0 . length . Solid.looseParts $ s)
        )
        , testCase "matTransform by shear preserves volume" .
            assertApproxEqual "volume is correct" 1e-6 1.0 . Solid.volume 
                . Transforms.matTransform (V3 (V4 1 1 0 0) (V4 0 1 0 0) (V4 0 0 1 0)) $ Solid.unitCube
        , testCase "matTransform by small invertible matrix is not empty" (
            let s = Transforms.matTransform (V3 (V4 0.001 0 0 0) (V4 0 0.002 0 0) (V4 0 0 0.003 0)) Solid.unitCube
            in (assertApproxEqual "volume is correct" 1e-12 6e-9 . Solid.volume $ s)
                <> (assertEqual "has one part" 1 . length . Solid.looseParts $ s)
        )
        ]
    , testGroup "offset" $ 
        let steinerVolume volume area meanCurvature d = 
                volume + area * d + meanCurvature * d * d + 4 * pi * d * d * d / 3
            stretchedCylinder = Transforms.scale (V3 1 1 3) Solid.unitCylinder
            stretchedHole = Transforms.scale (V3 0.5 0.5 5) Solid.centeredCylinder
            prismHole = Transforms.translate (V3 0 0 (-2.5)) . Solid.prism 5 . TwoD.Transforms.uScale2D 0.5 $ TwoD.Shape.unitCircle
            cubeWithHole = Booleans.difference (Transforms.uScale 3 Solid.centeredCube)
        in  [ testCase "outward offset of a non-uniformly scaled cylinder" $
                let d = 0.5
                    expected = steinerVolume (3 * pi) (8 * pi) (3 * pi + pi * pi) d
                in assertApproxEqual "volume is correct" 1e-3 expected . Solid.volume 
                    . Offset.offset d $ stretchedCylinder
            , testCase "inward offset of a non-uniformly scaled cylinder" .
                assertApproxEqual "volume is correct" 1e-4 (pi * 0.75 * 0.75 * 2.5) . Solid.volume 
                    . Offset.offset (-0.25) $ stretchedCylinder
            , testCase "inward offset of a cube with a non-uniformly scaled through hole" .
                assertApproxEqual "volume is correct" 1e-4 (2.8 * 2.8 * 2.8 - pi * 0.6 * 0.6 * 2.8) . Solid.volume 
                    . Offset.offset (-0.1) $ cubeWithHole stretchedHole
            , testCase "outward offset of a cube with a non-uniformly scaled through hole" $
                let offsetVolume = Solid.volume . Offset.offset 0.1 . cubeWithHole
                in (assertApproxEqual "volume matches the same hole made without scaling" 1e-4 (offsetVolume prismHole) . offsetVolume $ stretchedHole)
                    <> (assertEqual "has one part" 1 . length . Solid.looseParts . Offset.offset 0.1 . cubeWithHole $ stretchedHole)
            ]
    , testGroup "booleans"
        [ testGroup "leave their arguments unchanged" $
            [ testCase name $ do 
                let tor = Solid.torus torRadius 0.5
                    r1 = 0.4998
                    r2 = 0.4999
                    ballVolume r = 4 / 3 * pi * r ^ (3 :: Int)
                    probe r = Solid.volume(tor `Booleans.intersection` ball r)
                    ball r = Solid.unitSphere
                        & Transforms.uScale r
                        & Transforms.translate (unit _x ^* torRadius)  
                before <- evaluate (probe r1)
                void . evaluate . Solid.volume $ (bop tor $ ball 0.5)
                after <- evaluate (probe r2)
                assertApproxEqual "before" 1e-6 (ballVolume r1) before
                assertApproxEqual "after" 1e-6 (ballVolume r2) after
                | (name, torRadius, bop) <- 
                    [ ("intersection", 2, Booleans.intersection)
                    , ("union", 3, Booleans.union)
                    , ("difference", 4, Booleans.difference)
                    , ("intersections", 5, \a b -> Booleans.intersections [a, b])
                    , ("unions", 6, \a b -> Booleans.unions [a, b])
                    ]
            ]
        ]
    , testGroup "Sweep"
        [ testGroup "Should have a correct volume"
            [ testGroup shapeName 
                [ testCase ("axis-" <> axisName) $
                    let path = Path.line zero axis
                        sweeped = Sweep.sweep path shape
                        prismed = Solid.prism 1 shape
                    in assertApproxEqual 
                            "Should be consistent with Prism" 
                            1e-6 
                            (Solid.volume prismed)
                            (Solid.volume sweeped)
                        <> assertApproxEqual 
                            "Should be consistent with area" 
                            5e-3 
                            (TwoD.Shape.area shape)
                            (Solid.volume sweeped)
                | (axisName, axis) <- 
                    [ ("X", unit _x)
                    , ("Y", unit _y)
                    , ("Z", unit _z)
                    ]
                ]
            | (shapeName, shape) <-
                [ ("square", TwoD.Shape.unitSquare)
                , ("offset square", TwoD.Offset.offsetShape 0.2 $ TwoD.Shape.unitSquare)
                , ("negative offset square", TwoD.Offset.offsetShape (-0.2) $ TwoD.Shape.unitSquare)
                , ("offset polygon", TwoD.Offset.offsetShape 0.2 $ TwoD.Shape.unitPolygon 3)
                , ("(offset square) minus circle", 
                    TwoD.Offset.offsetShape 1 TwoD.Shape.unitSquare
                        `Booleans.difference` TwoD.Transforms.uScale2D 0.25 TwoD.Shape.unitCircle
                    )
                , ("offset (square minus circle)", 
                    TwoD.Offset.offsetShape 0.1 (
                        TwoD.Shape.centeredSquare
                            `Booleans.difference` TwoD.Transforms.uScale2D 0.25 TwoD.Shape.unitCircle
                        )
                    )
                , ("(offset square) plus square", 
                    TwoD.Offset.offsetShape 0.1 TwoD.Shape.centeredSquare
                        <> TwoD.Transforms.translate2D (unit _x ^* 4) TwoD.Shape.centeredSquare
                    )
                , ("square minus circle", 
                        TwoD.Shape.centeredSquare
                            `Booleans.difference` TwoD.Transforms.uScale2D 0.25 TwoD.Shape.unitCircle
                    )
                , ("mirror (square minus circle)", 
                    TwoD.Transforms.mirror2D (unit _x) (
                        TwoD.Shape.centeredSquare
                            `Booleans.difference` TwoD.Transforms.uScale2D 0.25 TwoD.Shape.unitCircle
                        )
                    )
                , ("scale (square minus circle)", 
                    TwoD.Transforms.scale2D (V2 1 2) (
                        TwoD.Shape.centeredSquare
                            `Booleans.difference` TwoD.Transforms.uScale2D 0.25 TwoD.Shape.unitCircle
                        )
                    )
                ]
            ]
        ]
    , testGroup "axisAlignedBoundingBox"
        [ testCase "emptySolid has no bounding box" $
            assertEqual "" Nothing (AABB.axisAlignedBoundingBox Solid.emptySolid)

        , testCase "unit cube" $
            case AABB.axisAlignedBoundingBox Solid.unitCube of
                Nothing -> assertFailure "expected a bounding box"
                Just (lo, hi) ->
                    assertApproxEqual "lo is the origin" 1e-6 0 (distance lo zero)
                        <> assertApproxEqual "hi is the opposite corner" 1e-6 0 (distance hi (V3 1 1 1))

        , testCase "translated sphere" $
            case AABB.axisAlignedBoundingBox (Transforms.translate (V3 1 2 3) Solid.unitSphere) of
                Nothing -> assertFailure "expected a bounding box"
                Just (lo, hi) ->
                    assertApproxEqual "lo is correct" 1e-6 0 (distance lo (V3 0 1 2))
                        <> assertApproxEqual "hi is correct" 1e-6 0 (distance hi (V3 2 3 4))

        , testCase "aabbToSolid of rotated cube" $
            let box = Solid.centeredCube
                    & Transforms.rotate (unit _z) (pi/4)
                    & AABB.axisAlignedBoundingBox
                    & foldMap AABB.aabbToSolid
            in assertApproxEqual "volume is 2" 1e-6 2 (Solid.volume box)
        ]
    , testGroup "orientedBoundingBox"
        [ testCase "emptySolid has no bounding box" $
            assertBool "" (isNothing (OBB.orientedBoundingBox Solid.emptySolid))

        , testCase "unit cube" $
            case OBB.orientedBoundingBox Solid.unitCube of
                Nothing -> assertFailure "expected a bounding box"
                Just obb ->
                    assertApproxEqual "center is correct" 1e-6 0 (distance (OBB.obbCenter obb) (V3 0.5 0.5 0.5))
                        <> assertApproxEqual "sides are half the cube" 1e-5 0 (distance (obbSideLengths obb) (V3 0.5 0.5 0.5))

        , testCase "rotated cuboid" $
            case OBB.orientedBoundingBox rotatedCuboid of
                Nothing -> assertFailure "expected a bounding box"
                Just obb ->
                    assertApproxEqual "center is correct" 1e-6 0 (distance (OBB.obbCenter obb) (V3 1 2 3))
                        <> assertApproxEqual "sides follow the cuboid" 1e-5 0 (distance (obbSideLengths obb) (V3 0.5 1 1.5))

        , testCase "obbToSolid of rotated cuboid" $
            let box = foldMap OBB.obbToSolid (OBB.orientedBoundingBox rotatedCuboid)
            in assertApproxEqual "volume is 6" 1e-4 6 (Solid.volume box)
                <> assertApproxEqual "contains the cuboid" 1e-4 6 (Solid.volume (box `Booleans.intersection` rotatedCuboid))
        ]
    ]

rotatedCuboid :: Solid.Solid
rotatedCuboid = Solid.centeredCube
    & Transforms.scale (V3 3 2 1)
    & Transforms.rotate (normalize (V3 1 1 1)) 1
    & Transforms.translate (V3 1 2 3)

obbSideLengths :: OBB.OrientedBoundingBox -> V3 Double
obbSideLengths obb =
    case sort (norm <$> [OBB.obbSideX obb, OBB.obbSideY obb, OBB.obbSideZ obb]) of
        [a, b, c] -> V3 a b c
        _ -> zero
