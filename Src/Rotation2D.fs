namespace Euclid

open System
open System.Runtime.CompilerServices // for [<IsByRefLike; IsReadOnly>] see https://learn.microsoft.com/en-us/dotnet/api/system.type.isbyreflike
open Euclid.UtilEuclid
open System.Runtime.Serialization // for serialization of struct fields only but not properties via  [<DataMember>] attribute. with Newtonsoft.Json or similar
open EuclidErrors
#if !FABLE_COMPILER
open System.Text.Json.Serialization
#endif

/// A struct containing 2 floats, representing a 2D counter-clockwise rotation.
/// It can be applied in World X, Y or Z plane.
/// Internally stored just as a Sine and Cosine value.
/// For arbitrary rotations use Quaternions or 4x4 Matrix.
/// However this module has much better performance than the more general Matrix4x4 or a Quaternion.
/// Note: Never use the struct default constructor Rotation2D() as it will create an invalid zero Rotation2D.
/// Use Rotation2D.createFromRadians, Rotation2D.createFromDegrees, or Rotation2D.createUnchecked instead.
[<Struct; NoEquality; NoComparison>]
[<IsReadOnly>]
//[<IsByRefLike>]
[<DataContract>] // for using DataMember on fields, for Newtonsoft.Json
#if !FABLE_COMPILER
[<JsonConverter(typeof<Rotation2DJsonConverter>)>]
#endif
type Rotation2D =


    /// The Sine component of this rotation.
    /// The range of this field is -1.0 to +1.0
    [<DataMember>] val Sin : float

    /// The Cosine component of this rotation.
    /// The range of this field is -1.0 to +1.0
    [<DataMember>] val Cos : float

    /// Unsafe internal constructor, public only for inlining.
    [<Obsolete("This is not Obsolete, but an unsafe internal constructor. the input is not verified, so it might create invalid geometry. It is exposed as a public member so that it can be inlined. So marked Obsolete instead.") >]
    new (sin, cos) =
        #if DEBUG || CHECKED_EUCLID // CHECKED_EUCLID so checks can still be enabled when using with Fable release mode
            let sum = sin*sin + cos*cos in
            if 0.99999 > sum || sum > 1.00001  then failRot sin cos
        #endif
            {Sin = sin; Cos = cos}


    /// Construct 2D Rotation from sine and corresponding cosine directly.
    /// Input is unchecked and not validated.
    static member inline createUnchecked (sine, cosine) : Rotation2D =
        #nowarn "44"
        Rotation2D (sine, cosine)
        #warnon "44" // re-enable warning for obsolete usage

    /// Construct a 2D rotation from sine and cosine components.
    /// Fails if the components do not form a unit-length pair.
    /// Unlike Quaternion.create, this does not normalize its input, it only validates it.
    static member create (sine:float) (cosine:float) : Rotation2D =
        let lengthSquared = sine*sine + cosine*cosine
        if isNotOne lengthSquared then
            failRot sine cosine
        Rotation2D.createUnchecked(sine, cosine)

    /// Format rotation into string showing angle in degrees as nicely formatted floating point number.
    override r.ToString() : string =
        let deg = atan2 r.Sin r.Cos |> toDegrees |> Format.float
        $"Euclid.Rotation2D of %s{deg}° Degrees."

    /// Format rotation into string showing angle in degrees as nicely formatted floating point number.
    /// But without type name as in r.ToString()
    member r.AsString : string =
        let deg = atan2 r.Sin r.Cos |> toDegrees |> Format.float
        $"%s{deg}° Degrees."

    /// Format rotation into string showing angle in degrees as nicely formatted floating point number.
    /// But without type name as in r.ToString()
    static member inline asString (r:Rotation2D) : string =
        r.AsString

    /// Format Rotation2D into an F# code string that can be used to recreate the rotation.
    member r.AsFSharpCode : string =
        // $"Rotation2D.createFromDegrees({r.Sin |> asinSafe |> toDegrees})"
        let f = Format.floatAsFSharpCode
        $"Rotation2D.createUnchecked({f r.Sin}, {f r.Cos})"

    /// Format Rotation2D into an F# code string that can be used to recreate the rotation.
    static member inline asFSharpCode (r:Rotation2D) : string =
        r.AsFSharpCode

    /// Returns the angle represented by this 2D Rotation in radians.
    /// The returned angle is in the range [-π, π] (-180° to +180°).
    member inline r.AngleInRadians : float =
        atan2 r.Sin r.Cos

    /// Returns the angle represented by this 2D Rotation in radians.
    /// The returned angle is in the range [-π, π] (-180° to +180°).
    static member inline angleInRadians (r:Rotation2D) : float =
        r.AngleInRadians

    /// Returns the angle represented by this 2D Rotation in degrees.
    /// The returned angle is in the range [-180°, +180°].
    member inline r.AngleInDegrees : float =
        r.AngleInRadians |> toDegrees

    /// Returns the angle represented by this 2D Rotation in degrees.
    /// The returned angle is in the range [-180°, +180°].
    static member inline angleInDegrees (r:Rotation2D) : float =
        r.AngleInDegrees

    /// Returns the 2D Rotation in the opposite direction.
    member inline r.Inverse : Rotation2D =
        Rotation2D.createUnchecked (-r.Sin, r.Cos)

    /// Returns the 2D Rotation in the opposite direction.
    static member inline inverse (r:Rotation2D) : Rotation2D =
        r.Inverse

    /// <summary>Combines this rotation with another one.
    /// The resulting rotation will first do this rotation and then the other one, like Quaternion.Then, Matrix.Then and RigidMatrix.Then.
    /// In 2D the rotation angles just add up.</summary>
    /// <param name="ro">The other rotation (applied second).</param>
    /// <returns>A new 2D Rotation that rotates like this one followed by ro.</returns>
    member inline r.Then(ro:Rotation2D) : Rotation2D =
        //use 2x2 matrix multiplication logic for better performance:
        Rotation2D.createUnchecked ( r.Sin*ro.Cos + r.Cos*ro.Sin
                                   , r.Cos*ro.Cos - r.Sin*ro.Sin)

    /// <summary>Combines two rotations for use in a pipeline: 'r |> Rotation2D.andThen ro' first does r and then ro.
    /// Same as r.Then ro.</summary>
    /// <param name="ro">The rotation applied second.</param>
    /// <param name="r">The rotation applied first.</param>
    /// <returns>A new 2D Rotation that rotates like r followed by ro.</returns>
    static member inline andThen (ro:Rotation2D) (r:Rotation2D) : Rotation2D =
        r.Then(ro)

    /// Create a new 2D Rotation that adds a counter-clockwise angle in degrees to the existing one.
    member inline r.AddDegrees(deg:float) : Rotation2D =
        let rad = toRadians deg
        r.Then(Rotation2D.createUnchecked (sin rad, cos rad))

    /// Create a new 2D Rotation that adds a counter-clockwise angle in degrees to the existing one.
    static member inline addDegrees (deg:float) (r:Rotation2D) : Rotation2D =
        r.AddDegrees(deg)

    /// Create a new 2D Rotation that adds a counter-clockwise angle in radians to the existing one.
    member inline r.AddRadians(rad:float) : Rotation2D =
        r.Then(Rotation2D.createUnchecked (sin rad, cos rad))

    /// Create a new 2D Rotation that adds a counter-clockwise angle in radians to the existing one.
    static member inline addRadians (rad:float) (r:Rotation2D) : Rotation2D =
        r.AddRadians(rad)

    /// <summary>Scales AngleInRadians, the signed angle in [-180, 180] degrees.
    /// Negative factors reverse the rotation; factors above one extend it. The factor is not clamped.
    /// Full turns are not retained by Rotation2D: scaling a 270-degree rotation by 0.25 gives -22.5 degrees.
    /// Fails if the factor or scaled angle is NaN or infinite.</summary>
    /// <param name="factor">The finite multiplier applied to the signed angle.</param>
    /// <returns>A new 2D rotation; identity remains identity.</returns>
    member r.ScaleAngle (factor:float) : Rotation2D =
        if isNanInfinity factor then
            EuclidErrors.fail $"Rotation2D.ScaleAngle failed. The factor must be finite: {factor}."
        let angle = r.AngleInRadians * factor
        if isNanInfinity angle then
            EuclidErrors.fail $"Rotation2D.ScaleAngle failed. The scaled angle is not finite for factor {factor} and rotation {r.AsString}."
        Rotation2D.createUnchecked(sin angle, cos angle)

    /// <summary>Scales AngleInRadians, the signed angle in [-180, 180] degrees.
    /// The factor is not clamped. Full turns are not retained by Rotation2D.
    /// Fails if the factor or scaled angle is NaN or infinite.</summary>
    /// <param name="factor">The finite angle multiplier; negative values and values above one are supported.</param>
    /// <param name="rotation">The 2D rotation whose signed angle is scaled.</param>
    /// <returns>A new 2D rotation; identity remains identity.</returns>
    static member inline scaleAngle (factor:float) (rotation:Rotation2D) : Rotation2D =
        rotation.ScaleAngle factor

    /// <summary>Returns half the shortest signed rotation.
    /// For a 180-degree rotation, returns +90 degrees (counter-clockwise)</summary>
    /// <returns>The half rotation.</returns>
    member inline r.Half : Rotation2D =
        let halfCos = sqrt ((1.0 + r.Cos) * 0.5)
        let halfSin = sqrt ((1.0 - r.Cos) * 0.5)
        let halfSinSigned = if r.Sin < 0.0 then -halfSin else halfSin
        Rotation2D.createUnchecked (halfSinSigned, halfCos)

    /// <summary>Returns half the shortest signed rotation.
    /// For a 180-degree rotation, returns +90 degrees (counter-clockwise)</summary>
    /// <param name="rotation">The rotation to halve.</param>
    /// <returns>The half rotation.</returns>
    static member inline half (rotation:Rotation2D) : Rotation2D = rotation.Half

    /// <summary>Spherical linear interpolation from this rotation to another one.
    /// The angle changes at a constant rate along the shortest way from this rotation to finish.
    /// If the two rotations are exactly 180 degrees apart, the way goes counter-clockwise.
    /// Factor 0 returns this rotation and factor 1 returns finish.
    /// The factor is not clamped: negative factors and factors above one extrapolate the rotation.
    /// Fails if the factor is NaN or infinite.</summary>
    /// <param name="finish">The rotation at factor 1.</param>
    /// <param name="factor">The finite interpolation factor.</param>
    /// <returns>A new 2D rotation.</returns>
    member r.Slerp (finish:Rotation2D, factor:float) : Rotation2D =
        let inverse = r.Inverse
        let difference = inverse.Then finish // the rotation from this one to finish, its signed angle is in [-180, 180] degrees
        let step = difference.ScaleAngle factor
        r.Then step

    /// <summary>Spherical linear interpolation between two rotations.
    /// The angle changes at a constant rate along the shortest way from start to finish.
    /// If the two rotations are exactly 180 degrees apart, the way goes counter-clockwise.
    /// Factor 0 returns start and factor 1 returns finish.
    /// The factor is not clamped: negative factors and factors above one extrapolate the rotation.
    /// Fails if the factor is NaN or infinite.</summary>
    /// <param name="start">The rotation at factor 0.</param>
    /// <param name="finish">The rotation at factor 1.</param>
    /// <param name="factor">The finite interpolation factor.</param>
    /// <returns>A new 2D rotation.</returns>
    static member inline slerp (start:Rotation2D) (finish:Rotation2D) (factor:float) : Rotation2D =
        start.Slerp(finish, factor)

    /// <summary>The rotation that leaves points and vectors unchanged.</summary>
    /// <returns>Sine zero and cosine one.</returns>
    static member inline Identity : Rotation2D = Rotation2D.createUnchecked(0., 1.)


    // #endregion
    // #region Static members

    /// Checks if two 2D Rotations are equal within tolerance.
    /// By comparing the fields Sin and Cos each with the given tolerance.
    /// The range of these fields is -1.0 to +1.0
    /// Use Rotation2D.equalsExact to check for an exact match.
    static member inline equalsWithin (tol:float) (a:Rotation2D) (b:Rotation2D)  : bool =
        abs(a.Sin-b.Sin) <= tol &&
        abs(a.Cos-b.Cos) <= tol

    /// Checks if two 2D Rotations are exactly equal.
    /// Compares each field with the = operator, so a NaN value is never equal.
    static member inline equalsExact (a:Rotation2D) (b:Rotation2D) : bool =
        a.Sin = b.Sin &&
        a.Cos = b.Cos

    /// Construct a counter-clockwise 2D Rotation from angle in radians.
    /// Use negative radians for clockwise rotation.
    static member inline createFromRadians rad : Rotation2D =
        Rotation2D.createUnchecked (sin rad, cos rad)

    /// Construct a counter-clockwise 2D Rotation from angle in degrees.
    /// Use negative degrees for clockwise rotation.
    static member inline createFromDegrees deg : Rotation2D =
        let rad = toRadians deg
        Rotation2D.createUnchecked (sin rad, cos rad)

    /// Construct a counter-clockwise 2D Rotation from angle given in its cosine value.
    /// The input must be in the range [-1.0, +1.0].
    /// Note: Only angles in the range [0°, 180°] can be created since acos returns values in [0, π].
    static member inline createFromCosine cos : Rotation2D =
        #if DEBUG || CHECKED_EUCLID
        if cos < -1.0 || cos > 1.0 then fail $"Rotation2D.createFromCosine: input cosine {cos} is out of range [-1.0, +1.0]."
        #endif
        let sin = sqrt (1.0 - cos*cos)
        Rotation2D.createUnchecked (sin, cos)

    /// Construct a counter-clockwise 2D Rotation from angle given in its sine value.
    /// The input must be in the range [-1.0, +1.0].
    /// Note: Only angles in the range [-90°, +90°] can be created since asin returns values in [-π/2, π/2].
    static member inline createFromSine sin : Rotation2D =
        #if DEBUG || CHECKED_EUCLID
        if sin < -1.0 || sin > 1.0 then fail $"Rotation2D.createFromSine: input sine {sin} is out of range [-1.0, +1.0]."
        #endif
        let cos = sqrt (1.0 - sin*sin)
        Rotation2D.createUnchecked (sin, cos)

    /// Construct a 2D Rotation from two unit vectors.
    /// The rotation represents the counter-clockwise angle from vector 'a' to vector 'b'.
    /// Uses the dot product for cosine and cross product for sine.
    static member createFromUnitVcs (a:UnitVc) (b:UnitVc) : Rotation2D =
        let dot = a *** b
        let cross = UnitVc.cross(a, b)
        Rotation2D.createUnchecked (cross, dot)

    /// Construct a 2D Rotation from two 2D vectors.
    /// The rotation represents the counter-clockwise angle from vector 'a' to vector 'b'.
    /// Normalizes both vectors internally and uses dot product for cosine and cross product for sine.
    /// Fails if either vector has near-zero length.
    static member createFromVcs (a:Vc) (b:Vc) : Rotation2D =
        let la = a.Length
        let lb = b.Length
        if isTooTiny la || isTooTiny lb then
            failUnit2 "Rotation2D.createFromVcs" la lb
        let ax = a.X/la
        let ay = a.Y/la
        let bx = b.X/lb
        let by = b.Y/lb
        let dot = ax*bx + ay*by
        let cross = ax*by - ay*bx
        Rotation2D.createUnchecked (cross, dot)

#if !FABLE_COMPILER

/// Serializes a Rotation2D as its sine and cosine components with System.Text.Json.
and internal Rotation2DJsonConverter() =
    inherit JsonConverter<Rotation2D>()

    override _.Write(writer, rotation, options) =
        writer.WriteStartObject()
        JsonConvert.writeFloat writer options "Sin" rotation.Sin
        JsonConvert.writeFloat writer options "Cos" rotation.Cos
        writer.WriteEndObject()

    override _.Read(reader, _, options) =
        JsonConvert.readStartObject &reader "Euclid.Rotation2D"
        let sine = JsonConvert.readFloat &reader options "Euclid.Rotation2D" "Sin"
        let cosine = JsonConvert.readFloat &reader options "Euclid.Rotation2D" "Cos"
        JsonConvert.readEndObject &reader "Euclid.Rotation2D"
        Rotation2D.create sine cosine
#endif

