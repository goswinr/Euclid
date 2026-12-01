namespace Euclid

// Design notes:
// The structs types in this file only have the constructors, the ToString override and operators define in this file.
// For structs that need a checked and unchecked constructor (like unit-vectors) the main 'new' constructor is marked obsolete.
// A 'create' and 'createUnchecked' static member is provided instead.
// All other members are implemented as extension members. see files in folder 'members'.
// This design however makes extension members inaccessible from C#. To fix this all types and all members could be put into one file.
// The types would have to be marked as recursive. This file would be very large and probably have bad editor performance.

open System
open System.Runtime.CompilerServices // for [<IsByRefLike; IsReadOnly>] see https://learn.microsoft.com/en-us/dotnet/api/system.type.isbyreflike
open Euclid.UtilEuclid
open System.Runtime.Serialization // for serialization of struct fields only but not properties via  [<DataMember>] attribute. with Newtonsoft.Json or similar
open EuclidErrors
#if !FABLE_COMPILER
open System.Text.Json.Serialization
#endif


/// A struct containing 3 floats, representing an immutable 3D point. X, Y, and Z.
/// A 3D point represents a location in space, but not direction. (use Vec for that.)
/// (2D Points are called 'Pt' )
[<Struct; NoEquality; NoComparison>] // because its made up from floats
[<IsReadOnly>]
//[<IsByRefLike>]
#if !FABLE_COMPILER
[<DataContract>] // for using DataMember on fields, for Newtonsoft.Json
[<JsonConverter(typeof<PntJsonConverter>)>]
#endif
type Pnt =

    /// The field holding the X part of this 3D point.
    [<DataMember>]
    val X : float

    /// The field holding the Y part of this 3D point.
    [<DataMember>]
    val Y : float

    /// The field holding the Z part of this 3D point.
    [<DataMember>]
    val Z : float

    /// <summary>Create a new 3D point from X, Y, and Z coordinates.</summary>
    /// <remarks>When compiled in DEBUG or with CHECKED_EUCLID symbol defined, this constructor checks for
    /// NaN and Infinity values and raises an exception if any are found.
    /// This check is skipped in release mode for performance reasons.</remarks>
    new (x, y, z) =
        #if DEBUG || CHECKED_EUCLID // CHECKED_EUCLID so checks can still be enabled when using with Fable release mode // with this test all Pnt operations are 2.5 times slower:
            if isNanInfinity x || isNanInfinity y || isNanInfinity z then failNaN3 "Pnt()" x y z
        #endif
            {X=x; Y=y; Z=z}

    /// Format 3D point into string including type name and nice floating point number formatting.
    override p.ToString() : string =
        let x = Format.float p.X
        let y = Format.float p.Y
        let z = Format.float p.Z
        $"Euclid.Pnt: X=%s{x}|Y=%s{y}|Z=%s{z}"

    /// Format 3D point into string with nice floating point number formatting of X, Y and Z
    /// But without full type name as in pnt.ToString()
    member p.AsString : string =
        let x = Format.float p.X
        let y = Format.float p.Y
        let z = Format.float p.Z
        $"X=%s{x}|Y=%s{y}|Z=%s{z}"

    /// Format 3D point into an F# code string that can be used to recreate the point.
    member p.AsFSharpCode : string =
        let f = Format.floatAsFSharpCode
        $"Pnt({f p.X}, {f p.Y}, {f p.Z})"

    /// Subtract one 3D point from another.
    /// 'a-b' returns a new 3D vector from b to a.
    static member inline ( - ) (a:Pnt, b:Pnt) : Vec =
        Vec (a.X - b.X, a.Y - b.Y, a.Z - b.Z)

    /// Subtract a unit-vector from a 3D point. Returns a new 3D point.
    static member inline ( - ) (p:Pnt, v:UnitVec) : Pnt =
        Pnt (p.X - v.X, p.Y - v.Y, p.Z - v.Z)

    /// Subtract a vector from a 3D point. Returns a new 3D point.
    static member inline ( - ) (p:Pnt, v:Vec) : Pnt =
        Pnt (p.X - v.X, p.Y - v.Y, p.Z - v.Z)

    /// Add two 3D points together. Returns a new 3D point.
    static member inline ( + ) (a:Pnt, b:Pnt) : Pnt =
        Pnt (a.X + b.X, a.Y + b.Y, a.Z + b.Z) // required for Seq.average and Pnt.midPnt

    /// Add a vector to a 3D point. Returns a new 3D point.
    static member inline ( + ) (p:Pnt, v:Vec) : Pnt =
        Pnt (p.X + v.X, p.Y + v.Y, p.Z + v.Z)

    /// Add a unit-vector to a 3D point. Returns a new 3D point.
    static member inline ( + ) (p:Pnt, v:UnitVec) : Pnt =
        Pnt (p.X + v.X, p.Y + v.Y, p.Z + v.Z)

    /// Multiplies a 3D point with a scalar, also called scaling a point. Returns a new 3D point.
    static member inline ( * ) (a:Pnt, f:float) : Pnt =
        Pnt (a.X * f, a.Y * f, a.Z * f)

    /// Multiplies a scalar with a 3D point, also called scaling a point. Returns a new 3D point.
    static member inline ( * ) (f:float, a:Pnt) : Pnt =
        Pnt (a.X * f, a.Y * f, a.Z * f)

    /// Divides a 3D point by a scalar. Returns a new 3D point.
    static member inline ( / ) (p:Pnt, f:float) : Pnt =
        if abs f < UtilEuclid.zeroLengthTolerance then failDivide "'/' operator" f p // don't compose error msg directly here to keep inlined code small.
        //p * (1./f) // maybe faster but worse precision
        Pnt (p.X / f, p.Y / f, p.Z / f)

    //-----------------------------------------------------------------------------------------------------
    // These static members can't be extension methods to be useful for Array.sum and Array.average :
    //-----------------------------------------------------------------------------------------------------

    /// Same as Pnt.Origin.
    static member inline Zero : Pnt =
        Pnt (0., 0., 0.)  // needed by 'Array.sum'

    /// Same as Pnt.Zero.
    static member inline Origin : Pnt =
        Pnt (0. , 0., 0.)

    /// Divides the 3D point by an integer.
    /// (This member is needed by Array.average and similar functions)
    static member DivideByInt (pnt:Pnt, i:int) : Pnt = // needed by  'Array.average'
        if i=0 then failDivide "Pnt.DivideByInt" 0.0 pnt
        let d = float i
        Pnt(pnt.X/d, pnt.Y/d, pnt.Z/d)

#if !FABLE_COMPILER

/// Serializes a Pnt as its X, Y, and Z coordinates with System.Text.Json.
and internal PntJsonConverter() =
    inherit JsonConverter<Pnt>()

    override _.Write(writer, p, options) =
        writer.WriteStartObject()
        JsonConvert.writeFloat writer options "X" p.X
        JsonConvert.writeFloat writer options "Y" p.Y
        JsonConvert.writeFloat writer options "Z" p.Z
        writer.WriteEndObject()

    override _.Read(reader, _, options) =
        JsonConvert.readStartObject &reader "Euclid.Pnt"
        let x = JsonConvert.readFloat &reader options "Euclid.Pnt" "X"
        let y = JsonConvert.readFloat &reader options "Euclid.Pnt" "Y"
        let z = JsonConvert.readFloat &reader options "Euclid.Pnt" "Z"
        JsonConvert.readEndObject &reader "Euclid.Pnt"
        Pnt(x, y, z)
#endif


(*
from:
https://learn.microsoft.com/en-us/dotnet/api/system.type.isbyreflike

netstandard2.0 does not support [<IsByRefLike>] nor  [<IsReadOnly>]

[<IsByRefLike>] is another attribute.
We are talking a lot about passing value types using memory location addresses instead of doing deep copies.
Marking struct using this attribute is basically saying "I always want to pass this value by reference".
This of course comes with severe limitations: it cannot be boxed (moved to managed heap) and
for this reason it can never be captured by closures, implement interfaces or be used as field in classes or other non-by-ref structs.

In terms of F# this basically means that this kind of structs are used mostly for code that
is executed right away within the function body, with no computation expressions or other indirections.
This usually qualifies them to hot paths in our code, where CPU intensive work is expected and allocations
are not welcome, like:

for .. in loops - in fact many moderns .NET structures have special variants of GetEnumerator
that doesn't allocate any memory and is implemented as by-ref struct.
F# also understands that pattern - in fact you can define custom
GetEnumerator(): MyEnumerator method for your collection, with MyEnumerator - which can even be a ref struct - having two methods:

Current: 'item and
MoveNext: unit -> bool, and F# will automatically understand how to use it in loops.
You can see an example implementation of it here -
https://github.com/Horusiath/fsharp.core.extensions/blob/62b102e84325e89b0a6c4065b973936c11adee55/src/FSharp.Core.Extensions/Vec.fs#L147
it's a part of implementation of persistent vector data type,
similar to FSharpX persistent vector, but it's 4.5 times faster and not allocating anything on heap when executed in loops.
*)

