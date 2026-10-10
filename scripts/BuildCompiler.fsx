#r "nuget: FSharp.Data, 8.2.0"

open System
open System.IO
open System.Net
open System.Xml.Linq
open System.Xml.XPath
open FSharp.Data
// Loaded by `build.fsx`, after `BuildCommon.fsx`. An error here saying BuildCommon is not defined
// means this file was run on its own; it is a library, so run a pipeline from build.fsx instead.
open BuildCommon

// Keeping the vendored FCS sources up to date: which upstream commit they came from, and fetching a
// file at that commit. `Fantomas.FCS` is a copy of the compiler, so this is how the copy moves.

let deps = repositoryRoot </> ".deps"

let fsharpCompilerHash =
    let xDoc = XElement.Load(repositoryRoot </> "Directory.Build.props")
    xDoc.XPathSelectElements("//FCSCommitHash") |> Seq.head |> (fun xe -> xe.Value)

let updateFileRaw (file: FileInfo) =
    let lines = File.ReadAllLines file.FullName

    let updatedLines =
        lines
        |> Array.map (fun line ->
            if line.StartsWith("namespace FSharp.Build", StringComparison.Ordinal) then
                line.Replace("namespace FSharp.Build", "namespace Fantomas.FCS.Build")
            elif line.Contains("FSharp.Compiler") then
                line.Replace("FSharp.Compiler", "Fantomas.FCS")
            elif line.Contains("[<TailCall>]") then
                line.Replace("[<TailCall>]", "[<Microsoft.FSharp.Core.TailCall>]")
            else
                line
        )

    File.WriteAllLines(file.FullName, updatedLines)

/// GitHub now and then resets the connection during the TLS handshake, or answers with a server error
/// such as "503 Backend.max_conn reached", and a little later the same request works. Any other HTTP
/// error response, such as a 404, is one that asking again will not change.
let private isTransient (ex: WebException) : bool =
    // When the error response has a body, FSharp.Data throws an exception of its own, with a response
    // that has no status code, and the original is the inner exception. Without a body it throws the
    // original itself.
    let original: WebException =
        match ex.InnerException with
        | :? WebException as inner -> inner
        | _ -> ex

    match original.Response with
    | :? HttpWebResponse as response ->
        response.StatusCode >= HttpStatusCode.InternalServerError
        || response.StatusCode = HttpStatusCode.TooManyRequests
    | _ -> original.Status <> WebExceptionStatus.ProtocolError

/// Waits longer after each failed attempt, 50 seconds in total, to give an overloaded server time to
/// recover.
let rec private requestWithRetry
    (attempt: int)
    (url: string)
    (headers: (string * string) array)
    : Async<HttpResponseWithStream>
    =
    async {
        try
            return! Http.AsyncRequestStream(url, headers = headers)
        with :? WebException as ex when isTransient ex && attempt < 5 ->
            let delayInSeconds: int = 5 * attempt
            // The message of an HTTP error response can go on with the whole body, often an HTML page.
            let reason: string = ex.Message.Split '\n' |> Array.head
            // In one write, because the downloads run side by side and `printfn` would mix their lines.
            Console.WriteLine $"Could not download %s{url}: %s{reason} Trying again in %i{delayInSeconds} seconds."
            do! Async.Sleep(TimeSpan.FromSeconds(float delayInSeconds))
            return! requestWithRetry (attempt + 1) url headers
    }

let downloadCompilerFile (commitHash: string) (relativePath: string) : Async<unit> =
    async {
        let file = FileInfo(deps </> commitHash </> relativePath)

        if file.Exists && file.Length <> 0 then
            return ()
        else

        file.Directory.Create()
        let fs: FileStream = file.Create()
        let fileName: string = Path.GetFileName(relativePath)

        let url: string =
            $"https://raw.githubusercontent.com/dotnet/fsharp/%s{commitHash}/%s{relativePath}"

        let! response =
            requestWithRetry 1 url [| "Content-Disposition", $"attachment; filename=\"%s{fileName}\"" |]

        if response.StatusCode <> 200 then
            printfn $"Could not download %s{relativePath}"

        do! Async.AwaitTask(response.ResponseStream.CopyToAsync(fs))
        fs.Close()

        updateFileRaw file
    }
