// AI生成：汉字（及中文语境符号）识别模块。
// 重要：.NET 的 \p{Is...} 命名块是冻结的固定清单（实测 .NET 11）——不含任何辅助平面的块
// （扩展B~I），也不含 CJK兼容表意补充。这些块改用等价区间/代理对写法，覆盖范围与 Unicode 块一致。
module HanUtil

open System.Text.RegularExpressions

/// 汉字相关的 BMP 块（单字符部分）；注释掉某行即排除该块
let HanBmp =
    @"["
    // ── 汉字本体：「是不是汉字」通常只保留这一段 ──
    + @"\p{IsCJKUnifiedIdeographs}"                    // 基本区 4E00–9FFF：常用汉字几乎全在这，20,992 字
    + @"\p{IsCJKUnifiedIdeographsExtensionA}"          // 扩展A 3400–4DBF：罕用古字，6,592 字
    + @"\p{IsCJKCompatibilityIdeographs}"              // 兼容表意 F900–FAFF：旧标准收编的变体字，472 字
    // ── 注音：拼读符号，不是字 ──
    + @"\p{IsBopomofo}"                                // 注音 3100–312F：ㄅㄆㄇㄈ
    + @"\p{IsBopomofoExtended}"                        // 注音扩展 31A0–31BF：方言注音 ㄪㄫ
    // ── 部件：构成汉字的零件，不是字 ──
    + @"\p{IsCJKRadicalsSupplement}"                   // 部首补充 2E80–2EF0：⺀⺁⺂
    + @"\p{IsKangxiRadicals}"                          // 康熙部首 2F00–2FDF：一亅丿乙
    + @"\p{IsCJKStrokes}"                              // 笔画 31C0–31EF：㇐㇑㇒
    + @"\p{IsIdeographicDescriptionCharacters}"        // 结构描述符 2FF0–2FFF：⿰⿱，纯组合记号
    // ── 中文标点/符号：常与汉字混排，不是字 ──
    + @"\p{IsCJKSymbolsandPunctuation}"                // CJK标点 3000–303F：，。《》「」〾々，含苏州码含苏州码〡〢〣
    + @"\p{IsEnclosedCJKLettersandMonths}"             // 带圈/括号字 3200–32FF：㊎㈱㊙
    + @"\p{IsCJKCompatibilityForms}"                   // 直排兼容形 FE30–FE4F：︰︱︿
    + @"\p{IsSmallFormVariants}"                       // 小形标点 FE50–FE6F：﹐﹑﹒
    + @"\p{IsVerticalForms}"                           // 直排标点 FE10–FE1F：︐︑
    + @"\p{IsHalfwidthandFullwidthForms}"              // 全角 FF00–FFEF：！？ＡＢ１２（标点+全角字母数字）
    + @"]"

/// 汉字扩展区（辅助平面）：一次匹配完整的两字符代理对；注释掉某行即排除该块
/// 注意 \u 转义只吃 4 位十六进制，辅助平面码点必须写成高低代理对，不能写 \u2F800 这种 5 位形式
let HanSup =
    // 扩展B 20000–2A6DF：生僻字，42,720 字
    @"\uD840[\uDC00-\uDFFF]|[\uD841-\uD868][\uDC00-\uDFFF]|\uD869[\uDC00-\uDEDF]"
    + @"|"
    // 扩展C 2A700–2B73F：4,153 字
    + @"\uD869[\uDF00-\uDFFF]|[\uD86A-\uD86C][\uDC00-\uDFFF]|\uD86D[\uDC00-\uDF3F]"
    + @"|"
    // 扩展D 2B740–2B81F：222 字
    + @"\uD86D[\uDF40-\uDFFF]|\uD86E[\uDC00-\uDC1F]"
    + @"|"
    // 扩展E 2B820–2CEAF：5,762 字
    + @"\uD86E[\uDC20-\uDFFF]|[\uD86F-\uD872][\uDC00-\uDFFF]|\uD873[\uDC00-\uDEAF]"
    + @"|"
    // 扩展F 2CEB0–2EBEF：7,473 字
    + @"\uD873[\uDEB0-\uDFFF]|[\uD874-\uD879][\uDC00-\uDFFF]|\uD87A[\uDC00-\uDFEF]"
    + @"|"
    // 扩展G 30000–3134F：4,939 字
    + @"[\uD880-\uD883][\uDC00-\uDFFF]|\uD884[\uDC00-\uDF4F]"
    + @"|"
    // 扩展H 31350–323AF：4,192 字
    + @"\uD884[\uDF50-\uDFFF]|[\uD885-\uD887][\uDC00-\uDFFF]|\uD888[\uDC00-\uDFAF]"
    + @"|"
    // 扩展I 2EBF0–2EE5F：622 字（Unicode 15.1）
    + @"\uD87A[\uDFF0-\uDFFF]|\uD87B[\uDC00-\uDE5F]"
    + @"|"
    // 兼容表意补充 2F800–2FA1F：汉碑类异体字，542 字（注意：在辅助平面，不在 BMP）
    + @"\uD87E[\uDC00-\uDE1F]"

/// 一个汉字单元：BMP 单字符 或 辅助平面代理对。拼进更大正则时可直接加量词，如 "^" + Han + "+$"
let Han = "(?:" + HanBmp + "|" + HanSup + ")"

// 模块级绑定 = 静态缓存，首次访问时构造（含 Compiled 编译成本），之后复用
let private anyHan = new Regex(Han, RegexOptions.Compiled)
let private hanRunRegex = new Regex(Han + "+", RegexOptions.Compiled)

/// 是否包含任何汉字/中文语境符号
let hasHan (s: string) = anyHan.IsMatch s

/// 整串是否全是汉字/中文语境符号
let isAllHan (s: string) = s.Length > 0 && anyHan.Replace(s, "") = ""

/// 提取所有连续的汉字/符号串
let hanRuns (s: string) =
    hanRunRegex.Matches s |> Seq.map (fun m -> m.Value)
