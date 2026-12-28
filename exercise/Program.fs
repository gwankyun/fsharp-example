// For more information see https://aka.ms/fsharp-console-apps
open System.IO
open Common
open System.Text.Json
open System.Text
open System.Text.RegularExpressions

printfn "Hello from F#"

// 枚舉用法
type Color =
    | Red = 1
    | Green = 2
    | Blue = 3

let testEnum () =
    let red = enum<Color> 1

    let green: Color = enum 2

    printfn $"red: %A{red}"
    printfn $"green: %A{green}"

//type Base() =
//    abstract member F : uint -> unit
//    default u.F() : unit =
//        printfn $"F Base"

//type Derived() =
//    inherit Base()
//    override u.F() =
//        printfn $"F Derived"

//let d : Derived = Derived()

//d.F()

type Entry =
    | DirEntry of path: string
    | FileEntry of path: string

module Entry =
    let path (entry: Entry) =
        match entry with
        | DirEntry path -> path
        | FileEntry path -> path

module Path =
    let getRelativePath relativeTo path = Path.GetRelativePath(relativeTo, path)

module Directory =
    let enumerateDirectories path = Directory.EnumerateDirectories(path)

    let enumerateFiles path = Directory.EnumerateFiles(path)

    let rec innerTraverse entryList dirResult fileResult =
        match entryList with
        | [] -> dirResult, fileResult
        | entry :: rest ->
            match entry with
            | DirEntry path ->
                let dirList = enumerateDirectories path |> Seq.map DirEntry |> Seq.toList
                let fileList = enumerateFiles path |> Seq.map FileEntry |> Seq.toList
                let concat a b = List.concat [ a; b ]
                let rest = concat rest dirList
                let fileResult = concat fileResult fileList
                let dirResult = concat dirResult dirList
                innerTraverse rest dirResult fileResult
            | FileEntry _ -> dirResult, fileResult

    let exists path = Directory.Exists(path)

    /// <summary>遍历指定路径下的所有目录和文件</summary>
    /// <param name="path">要遍历的路径</param>
    /// <returns>返回一个元组，包含目录条目列表和文件条目列表</returns>
    let traverse path =
        match exists path with
        | false -> [], []
        | true -> innerTraverse [ DirEntry(path) ] [] []

module Process =
    /// <summary>启动一个新的进程并执行指定的命令，同时捕获其标准输出。</summary>
    /// <param name="name">要执行的进程的可执行文件的名称。</param>
    /// <param name="args">传递给进程的参数列表。</param>
    /// <returns>进程执行后的标准输出结果。</returns>
    let start name args =
        let proc = new System.Diagnostics.Process()
        let info = proc.StartInfo
        info.FileName <- name

        for a in args do
            info.ArgumentList.Add(a)

        info.UseShellExecute <- false
        info.RedirectStandardOutput <- true

        proc.Start() |> ignore
        let result = proc.StandardOutput.ReadToEnd()
        proc.WaitForExit()
        result

let t2s path =
    let entryList path = Directory.traverse path

    let dirEntryList, fileEntryList = entryList path

    for i in dirEntryList do
        printfn $"d: %A{i}"

    for p in fileEntryList do
        // printfn $"f: %A{i}"
        let i = p |> Entry.path

        Process.start
            "opencc"
            [
                "-i"
                i
                "-c"
                @"C:\local\vcpkg\installed\x64-windows\share\opencc\t2s.json"
                "-o"
                i
            ]
        |> ignore

// t2s @"c:\Users\liangjunquan\Downloads\C++\C++多線程\"

module DirCompare =
    let add path =
        let d, f = Directory.traverse path

        let relativePath p =
            Path.getRelativePath path (Entry.path p)

        let d = d |> List.map relativePath
        let f = f |> List.map relativePath
        d, f


let testTraverse root =
    let root =
        @"C:\Users\liangjunquan\AppData\Roaming\Tencent\WXWork\Update\Umi-OCR_Paddle_v2.1.5\UmiOCR-data\"

    let d, f = Directory.traverse root

    for i in d do
        let rela = Path.getRelativePath root (Entry.path i)
        printfn $"d: %A{rela}"

    printfn "%A" Directory.baseDir

type Config = { t2s: string }

let testConfig config =

    let config = Path.join Directory.baseDir "config.json"


    if File.exists config then
        printfn "config.json exists"
        let configStr = File.readAllText config
        let config = JsonSerializer.Deserialize<Config> configStr
        printfn $"t2s: %A{config.t2s}"
        t2s config.t2s
    else
        printfn "config.json not exists"
        // File.writeAllTextEncoding

let inline (+/) (path1: string) path2 = Path.Join(path1, path2)

module Pattern =
    // let pattern =
    let text = @"(?<text>[^a-z\s]+)"      // 字
    let code = @"(?<code>[a-z]{1,4})"     // 編碼
    let stem = @"(\s+(?<stem>[a-z]{2}))?" // 構詞碼
    // @"^" + text + code + stem + @"$"

    let full =
        let regex = Regex(@"^" + text + code + stem + @"$", RegexOptions.Compiled)
        regex

type CodedWord =
    | Bare of text: string * code: string
    | WithStem of text: string * code: string * stem: string

module CodedWord =
    let text cw =
        match cw with
        | Bare (t, _) -> t
        | WithStem (t, _, _) -> t

    let code cw =
        match cw with
        | Bare (_, c) -> c
        | WithStem (_, c, _) -> c

let (|CodedWord|_|) input =
    let m = Pattern.full.Match input
    match m.Success with
    | true ->
        let value (key: string) = m.Groups.[key].Value
        let r =
            match m.Groups.["stem"].Success with
            | true -> WithStem(value "text", value "code", value "stem")
            | false -> Bare(value "text", value "code")
        Some r
    | false -> None

module Mb =
    let private readOrigin path =
        let data =
            File.readAlllinesEncoding path Encoding.UTF8
            |> Seq.ofArray
            |> Seq.skipWhile (fun x -> x <> "[Text]")
            |> Seq.skip 1
        data

    let toRime path =
        let data = readOrigin path

        let result =
            data
            |> Seq.map (fun x ->
                match x with
                | CodedWord w -> w
                | _ -> failwith $"无法解析: {s}")
        result

    let orginToRime path dest =
        let data = readOrigin path

        // printfn $"%A{data}"

        let dataError =
            data
            |> Seq.filter (fun x -> Pattern.full.IsMatch x |> not )

        // printfn $"%A{dataError}"

        let result =
            data
            |> Seq.map (fun x ->
                match x with
                | CodedWord w -> w
                | _ -> failwith $"无法解析: {s}")
            |> Seq.map (fun x ->
                match x with
                | Bare(text, code) -> $"%s{text}\t%s{code}\t"
                | WithStem(text, code, stem) -> $"%s{text}\t%s{code}\t%s{stem}"
                )

        // 輸出文件
        File.writeAllLinesEncoding
            dest result Encoding.UTF8

    let checkOrigin path =
        let data = readOrigin path

        let dataError =
            data
            |> Seq.filter (fun x -> Pattern.full.IsMatch x |> not )

        printfn $"%A{dataError}"

[<EntryPoint>]
let main argv =
    printfn $"exercice: %A{argv}"

    let checkOrigin path =
        printfn $"path: %s{path}"
        Mb.checkOrigin path

    let path = @"E:\local\zhengma\官方碼表"
    checkOrigin (path +/ @"ZM669.yaml")
    checkOrigin (path +/ @"FTZM9.yaml")

    let basePath = @"E:\local\zhengma\官方碼表\處理後"
    // Mb.orginToRime (basePath +/ @"ZM669.yaml") (basePath +/ @"ZM669.txt")
    // Mb.orginToRime (basePath +/ @"FTZM9.yaml") (basePath +/ @"FTZM9.txt")

    // 過濾一二三級簡碼
    let zm66 = Mb.toRime (basePath +/ @"ZM669.yaml")
    let ftzm = Mb.toRime (basePath +/ @"FTZM9.yaml")

    let s1 =
        Seq.append ftzm zm66
        |> Seq.filter (fun x -> x |> CodedWord.code |> String.length |> (=) 1)

    printfn $"s1: %A{s1}"

    exit 0
