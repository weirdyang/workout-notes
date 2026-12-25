module WorkoutNotes.Core.Tests.EmptyNoteTests

open Xunit
open WorkoutNotes.Core

[<Theory>]
[<InlineData("")>]
[<InlineData("2026-12-25 Fri · ")>]
[<InlineData("2026-12-25 Fri · \n")>]
[<InlineData("2026-12-25 Fri\n\n  \n")>]
let ``untouched notes are empty`` (text: string) = Assert.True(Parser.isEmptyNote text)

[<Theory>]
[<InlineData("2026-12-25 Fri · Push day")>]
[<InlineData("2026-12-25 Fri · Squat @100x5\n")>]
[<InlineData("Push day")>]
[<InlineData("2026-12-25 Fri · \nSquat @100x5")>]
let ``anything typed is kept, on the date line too`` (text: string) = Assert.False(Parser.isEmptyNote text)
