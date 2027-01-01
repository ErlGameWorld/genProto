/**
 * TypeScript 侧的全量 round-trip 断言，用例集与 test/erl/protoTest.erl 一一对应。
 * 运行：node --experimental-strip-types protoTest.ts
 *
 * 和 codec_test 的分工：
 *   codec_test  只跑跨语言共用的 5 条向量（要跟其它语言对字节、对 json）
 *   protoTest   跑本语言能表达的边界值：各宽度 min/max、空容器、allType 的 56 个
 *               字段全量矩阵、嵌套/同类型多列表
 *
 * 与 Erlang 版只有语言能力上的差异，写用例时必须遵守：
 *   1. int64 字段（v64/uv64）是 bigint，可以精确到 uint64 上限，字面量要带 n。
 *   2. integer 与 number 字段是 number，只有 2^53 的精度，所以极值用
 *      ±9007199254740991（Number.MAX_SAFE_INTEGER），不用 ±2^63。
 *   3. string 字段默认 ""，decode 回来也是 string，直接比。
 *   4. map 默认值是 null，decode 出来一定是 Map（空表也给空 Map），用例里显式给。
 *   5. oneof 压成 [tag, value] | null，未选中就是 null。
 */
import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import {
   ByteArray,
   allType,
   addressBook,
   person,
   phoneNumber,
   test,
   testnull,
   tbinary,
   tbool,
   tdouble,
   tfloat,
   tinteger,
   tint8,
   tint16,
   tint32,
   tint64,
   tlistbool,
   tlistdouble,
   tlistfloat,
   tlistint8,
   tlistint16,
   tlistint32,
   tlistint64,
   tlistinteger,
   tlistnumber,
   tliststring,
   tlistuint8,
   tlistuint16,
   tlistuint32,
   tlistuint64,
   tlistunion,
   tmap,
   tnumber,
   toneof,
   tstring,
   tuint8,
   tuint16,
   tuint32,
   tuint64,
   union,
} from "./protoMsg.ts";

// ============================================================================
// 编解码与断言
// ============================================================================

interface Msg {
   encode(ba: ByteArray): void;
   decode(ba: ByteArray): void;
}

function encodeOf(m: Msg): Uint8Array {
   const ba = new ByteArray();
   m.encode(ba);
   return ba.getBytes();
}

function decodeInto<T extends Msg>(Ctor: new () => T, bytes: Uint8Array, name: string): T {
   const ba = new ByteArray();
   ba.setBytes(bytes, true);
   const m = new Ctor();
   m.decode(ba);
   if (ba.position !== bytes.length) {
      throw new Error(
         `${name}: decoded ${ba.position} of ${bytes.length} bytes (stream misaligned)`,
      );
   }
   return m;
}

function kindOf(v: unknown): string {
   if (v === null) return "null";
   if (v === undefined) return "undefined";
   if (v instanceof Uint8Array) return "Uint8Array";
   if (v instanceof Map) return "Map";
   if (Array.isArray(v)) return "Array";
   if (typeof v === "bigint") return "bigint";
   if (typeof v === "object") return (v as object).constructor?.name ?? "Object";
   return typeof v;
}

function eq(a: unknown, b: unknown, path: string): void {
   const ka = kindOf(a);
   const kb = kindOf(b);
   if (ka !== kb) {
      throw new Error(`${path}: type ${ka} != ${kb}`);
   }
   switch (ka) {
      case "null":
      case "undefined":
         return;
      case "Uint8Array": {
         const x = a as Uint8Array;
         const y = b as Uint8Array;
         if (x.length !== y.length) {
            throw new Error(`${path}: bytes length ${x.length} != ${y.length}`);
         }
         for (let i = 0; i < x.length; i++) {
            if (x[i] !== y[i]) {
               throw new Error(`${path}[${i}]: ${x[i]} != ${y[i]}`);
            }
         }
         return;
      }
      case "Map": {
         const x = a as Map<unknown, unknown>;
         const y = b as Map<unknown, unknown>;
         if (x.size !== y.size) {
            throw new Error(`${path}: map size ${x.size} != ${y.size}`);
         }
         for (const [k, v] of x) {
            if (!y.has(k)) {
               throw new Error(`${path}: missing key ${String(k)}`);
            }
            eq(v, y.get(k), `${path}[${String(k)}]`);
         }
         return;
      }
      case "Array": {
         const x = a as unknown[];
         const y = b as unknown[];
         if (x.length !== y.length) {
            throw new Error(`${path}: array length ${x.length} != ${y.length}`);
         }
         for (let i = 0; i < x.length; i++) {
            eq(x[i], y[i], `${path}[${i}]`);
         }
         return;
      }
      case "bigint":
      case "number":
      case "string":
      case "boolean":
         if (a !== b) {
            throw new Error(`${path}: ${String(a)} != ${String(b)}`);
         }
         return;
      default: {
         // 生成的 record 类：同构造名 + 同字段集合 + 逐字段相等
         const x = a as Record<string, unknown>;
         const y = b as Record<string, unknown>;
         const kx = Object.keys(x).sort();
         const ky = Object.keys(y).sort();
         if (kx.join(",") !== ky.join(",")) {
            throw new Error(`${path}: fields [${kx}] != [${ky}]`);
         }
         for (const k of kx) {
            eq(x[k], y[k], `${path}.${k}`);
         }
         return;
      }
   }
}

function runCase<T extends Msg>(name: string, Ctor: new () => T, term: T): void {
   const bytes = encodeOf(term);
   const back = decodeInto(Ctor, bytes, name);
   eq(term, back, name);
   console.log(`  [ts round-trip] ${name.padEnd(24)} ${String(bytes.length).padStart(4)} B ok`);
}

function runCases<T extends Msg>(
   group: string,
   Ctor: new () => T,
   cases: Array<[string, T]>,
): number {
   for (const [name, term] of cases) {
      runCase(name, Ctor, term);
   }
   void group;
   return cases.length;
}

// ============================================================================
// 用例集合
// ============================================================================

// --- 标量：每种宽度都取 min/max，验证符号位和位宽没写反 ---------------------
function scalarCases(): number {
   let n = 0;

   n += runCases("tbool", tbool, [
      ["tbool_true", Object.assign(new tbool(), { flag: true })],
      ["tbool_false", Object.assign(new tbool(), { flag: false })],
   ]);

   n += runCases("tint8", tint8, [
      ["tint8_minmax", Object.assign(new tint8(), { int1: -128, int2: 127 })],
   ]);
   n += runCases("tuint8", tuint8, [
      ["tuint8_minmax", Object.assign(new tuint8(), { int1: 0, int2: 255 })],
   ]);
   n += runCases("tint16", tint16, [
      ["tint16_minmax", Object.assign(new tint16(), { int1: -32768, int2: 32767 })],
   ]);
   n += runCases("tuint16", tuint16, [
      ["tuint16_minmax", Object.assign(new tuint16(), { int1: 0, int2: 65535 })],
   ]);

   // 10 个同类型字段，值全不同：能抓出「临时变量复用导致串字段」
   n += runCases("tint32", tint32, [
      [
         "tint32_10fields",
         Object.assign(new tint32(), {
            int1: -2147483648, int2: 2147483647, int3: -1, int4: 0, int5: 1,
            int6: -128, int7: 127, int8: 65536, int9: -65536, int10: 678665,
         }),
      ],
   ]);
   n += runCases("tuint32", tuint32, [
      ["tuint32_minmax", Object.assign(new tuint32(), { int1: 0, int2: 4294967295 })],
   ]);
   n += runCases("tint64", tint64, [
      [
         "tint64_minmax",
         Object.assign(new tint64(), {
            int1: -9223372036854775808n, int2: 9223372036854775807n,
         }),
      ],
   ]);
   n += runCases("tuint64", tuint64, [
      [
         "tuint64_minmax",
         Object.assign(new tuint64(), { int1: 0n, int2: 18446744073709551615n }),
      ],
   ]);

   // 变长整数（zigzag），和大端定宽是两套编码：8/16/32/64 四个位宽都走一遍
   // integer 在 TS 是 number，64 位那档只能用安全整数
   n += runCases("tinteger", tinteger, [
      [
         "tinteger_zigzag",
         Object.assign(new tinteger(), {
            int1: -9007199254740991, int2: 9007199254740991, int3: -1, int4: 0,
            int5: 1, int6: -128, int7: 127, int8: 65536,
         }),
      ],
   ]);

   // number：整数/浮点自适应。float1 走 32 位分支，float2 超 float32 上界走 64 位
   n += runCases("tnumber", tnumber, [
      [
         "tnumber_both_branch",
         Object.assign(new tnumber(), {
            int1: -9007199254740991, int2: 9007199254740991, int3: -1, int4: 0,
            int5: 1, int6: 2147483647, int7: -2147483648, int8: 128,
            float1: 1.5, float2: 1.0e300,
         }),
      ],
   ]);

   n += runCases("tfloat", tfloat, [
      ["tfloat_exact", Object.assign(new tfloat(), { int1: 1.5, int2: -2.25 })],
   ]);
   n += runCases("tdouble", tdouble, [
      ["tdouble", Object.assign(new tdouble(), { int1: 3.141592653589793, int2: -1.0e300 })],
   ]);
   n += runCases("tstring", tstring, [
      ["tstring_empty_cjk", Object.assign(new tstring(), { int1: "", int2: "这是一个测试" })],
   ]);

   return n;
}

// --- 列表：空列表 + 边界元素，验证 16 位长度前缀和元素编码 -------------------
function listCases(): number {
   let n = 0;

   n += runCases("tlistbool", tlistbool, [
      ["tlistbool", Object.assign(new tlistbool(), { int1: [true, false, true, false] })],
   ]);
   n += runCases("tlistint8", tlistint8, [
      ["tlistint8", Object.assign(new tlistint8(), { int1: [-128, -1, 0, 127] })],
   ]);
   n += runCases("tlistuint8", tlistuint8, [
      ["tlistuint8", Object.assign(new tlistuint8(), { int1: [0, 1, 127, 255] })],
   ]);
   n += runCases("tlistint16", tlistint16, [
      ["tlistint16", Object.assign(new tlistint16(), { int1: [-32768, 0, 32767] })],
   ]);
   n += runCases("tlistuint16", tlistuint16, [
      ["tlistuint16", Object.assign(new tlistuint16(), { int1: [0, 65535] })],
   ]);
   n += runCases("tlistint32", tlistint32, [
      ["tlistint32_empty", Object.assign(new tlistint32(), { int1: [] })],
      [
         "tlistint32_full",
         Object.assign(new tlistint32(), { int1: [-2147483648, -1, 0, 1, 2147483647] }),
      ],
   ]);
   n += runCases("tlistuint32", tlistuint32, [
      ["tlistuint32", Object.assign(new tlistuint32(), { int1: [0, 4294967295] })],
   ]);
   n += runCases("tlistint64", tlistint64, [
      [
         "tlistint64",
         Object.assign(new tlistint64(), { int1: [-9223372036854775808n, 9223372036854775807n] }),
      ],
   ]);
   n += runCases("tlistuint64", tlistuint64, [
      ["tlistuint64", Object.assign(new tlistuint64(), { int1: [0n, 18446744073709551615n] })],
   ]);
   n += runCases("tlistinteger", tlistinteger, [
      [
         "tlistinteger",
         Object.assign(new tlistinteger(), {
            int1: [-9007199254740991, -1, 0, 9007199254740991],
         }),
      ],
   ]);
   n += runCases("tlistnumber", tlistnumber, [
      [
         "tlistnumber",
         Object.assign(new tlistnumber(), { int1: [-128, 0, 127, 1.5, 1.0e300] }),
      ],
   ]);
   n += runCases("tlistfloat", tlistfloat, [
      ["tlistfloat", Object.assign(new tlistfloat(), { int1: [1.5, -2.25, 65536.0, 0.5] })],
   ]);
   n += runCases("tlistdouble", tlistdouble, [
      ["tlistdouble", Object.assign(new tlistdouble(), { int1: [3.141592653589793, -1.0e300] })],
   ]);
   n += runCases("tliststring", tliststring, [
      ["tliststring", Object.assign(new tliststring(), { int1: ["", "abc", "汉字"] })],
   ]);
   n += runCases("tlistunion", tlistunion, [
      [
         "tlistunion",
         Object.assign(new tlistunion(), {
            int1: [
               Object.assign(new union(), { test: "", type: 0 }),
               Object.assign(new union(), { test: "x", type: 1 }),
            ],
         }),
      ],
   ]);

   return n;
}

// --- 结构：空 record / 嵌套 / 同类型双列表 / binary / map / oneof ------------
function structCases(): number {
   let n = 0;

   n += runCases("test", test, [
      ["test_one_field", Object.assign(new test(), { aa: "hello" })],
   ]);

   const leaf = (aa: string, type: number): phoneNumber =>
      Object.assign(new phoneNumber(), { number: Object.assign(new test(), { aa }), type });

   n += runCases("phoneNumber", phoneNumber, [
      ["phoneNumber", leaf("123456789", 2)],
   ]);

   n += runCases("person", person, [
      [
         "person_nested",
         Object.assign(new person(), {
            name: "Alice", id: 10000, email: "a@b.c",
            phone: [leaf("111", 1), leaf("222", 2)],
         }),
      ],
   ]);

   // 两个 list[person]：内容故意不同，验证同类型多列表不串值
   n += runCases("addressBook", addressBook, [
      [
         "addressBook_two_lists",
         Object.assign(new addressBook(), {
            person: [
               Object.assign(new person(), {
                  name: "Alice", id: 1, email: "", phone: [leaf("1", 1)],
               }),
            ],
            other: [
               Object.assign(new person(), { name: "Bob", id: 2, email: "b@b", phone: [] }),
               Object.assign(new person(), { name: "Cid", id: 3, email: "", phone: [] }),
            ],
         }),
      ],
   ]);

   n += runCases("testnull", testnull, [["testnull_empty", new testnull()]]);

   n += runCases("tbinary", tbinary, [
      ["tbinary_empty", Object.assign(new tbinary(), { data: new Uint8Array(), chunks: [] })],
      [
         "tbinary_full",
         Object.assign(new tbinary(), {
            data: new Uint8Array([0, 1, 2, 255]),
            chunks: [new Uint8Array(), new Uint8Array([120]), new Uint8Array([1, 2, 3])],
         }),
      ],
   ]);

   n += runCases("tmap", tmap, [
      [
         "tmap_empty",
         Object.assign(new tmap(), {
            attrs: new Map<string, number>(),
            names: new Map<number, string>(),
            phones: new Map<string, phoneNumber>(),
         }),
      ],
      [
         "tmap_full",
         Object.assign(new tmap(), {
            attrs: new Map<string, number>([["a", 1], ["b", -1]]),
            names: new Map<number, string>([[1, "x"], [-1, "y"]]),
            phones: new Map<string, phoneNumber>([["p", leaf("n", 7)]]),
         }),
      ],
   ]);

   n += runCases("toneof", toneof, [
      [
         "toneof_all_nil",
         Object.assign(new toneof(), { reason: 0, item: null, item2: null, tip: "" }),
      ],
      [
         "toneof_scalar",
         Object.assign(new toneof(), {
            reason: 1, item: [1, 100] as [number, any], item2: null, tip: "hi",
         }),
      ],
      [
         "toneof_string",
         Object.assign(new toneof(), {
            reason: 2, item: null, item2: [2, "c1"] as [number, any], tip: "",
         }),
      ],
      [
         "toneof_record",
         Object.assign(new toneof(), {
            reason: 3, item: [3, leaf("138", 2)] as [number, any], item2: null, tip: "ok",
         }),
      ],
   ]);

   return n;
}

// --- allType：56 个字段一次覆盖全部标量与列表 -------------------------------
// 三个方向：全默认 / 全最小 / 全最大。另外单独一条只改浮点，验证浮点分支
// 不带动别的字段。
const INT_TS_MIN = -9007199254740991; // integer / number 只有 2^53，不用 -2^63
const INT_TS_MAX = 9007199254740991;

function allTypeMin(): allType {
   return Object.assign(new allType(), {
      flag: false,
      v8: -128, uv8: 0, v16: -32768, uv16: 0,
      v32: -2147483648, uv32: 0,
      v64: -9223372036854775808n, uv64: 0n,
      inte8: -128, uinte8: 0, inte16: -32768, uinte16: 0,
      inte32: -2147483648, uinte32: 0,
      inte64: INT_TS_MIN, uinte64: 0,
      num8: -128, unum8: 0, num16: -32768, unum16: 0,
      num32: -2147483648, unum32: 0,
      num64: INT_TS_MIN, unum64: 0,
      numfloat: 0, numdouble: 0,
      f32: -1.5, f64: -1.0e300,
      string1: "", string2: "",
      uval: Object.assign(new union(), { test: "", type: -2147483648 }),
      lbool: [false],
      lint8: [-128], luint8: [0],
      lint16: [-32768], luint16: [0],
      lint32: [-2147483648], luint32: [0],
      lint64: [-9223372036854775808n], luint64: [0n],
      linte8: [-128], linte16: [-32768],
      linte32: [-2147483648], linte64: [INT_TS_MIN],
      lnum8: [-128], lnum16: [-32768],
      lnum32: [-2147483648], lnum64: [INT_TS_MIN],
      lnfloat32: [-1.5], lnfloat64: [-1.0e300],
      lfloat: [-1.5], ldouble: [-1.0e300],
      lstring: [""],
      lunion: [Object.assign(new union(), { test: "", type: 0 })],
   });
}

function allTypeMax(): allType {
   return Object.assign(new allType(), {
      flag: true,
      v8: 127, uv8: 255, v16: 32767, uv16: 65535,
      v32: 2147483647, uv32: 4294967295,
      v64: 9223372036854775807n, uv64: 9223372036854775807n,
      inte8: 127, uinte8: 255, inte16: 32767, uinte16: 65535,
      inte32: 2147483647, uinte32: 4294967295,
      inte64: INT_TS_MAX, uinte64: INT_TS_MAX,
      num8: 127, unum8: 255, num16: 32767, unum16: 65535,
      num32: 2147483647, unum32: 4294967295,
      num64: INT_TS_MAX, unum64: INT_TS_MAX,
      numfloat: 1.5, numdouble: 1.0e300,
      f32: 1.5, f64: 1.0e300,
      string1: "this is a test!!!!", string2: "这是一个测试",
      uval: Object.assign(new union(), { test: "u", type: 2147483647 }),
      lbool: [true, false],
      lint8: [127], luint8: [255],
      lint16: [32767], luint16: [65535],
      lint32: [2147483647], luint32: [4294967295],
      lint64: [9223372036854775807n], luint64: [9223372036854775807n],
      linte8: [127], linte16: [32767],
      linte32: [2147483647], linte64: [INT_TS_MAX],
      lnum8: [127], lnum16: [32767],
      lnum32: [2147483647], lnum64: [INT_TS_MAX],
      lnfloat32: [1.5], lnfloat64: [1.0e300],
      lfloat: [1.5], ldouble: [1.0e300],
      lstring: ["abc", "汉字"],
      lunion: [
         Object.assign(new union(), { test: "a", type: 1 }),
         Object.assign(new union(), { test: "", type: 0 }),
      ],
   });
}

function allTypeZero(): allType {
   return new allType();
}

function allTypeFloats(): allType {
   return Object.assign(new allType(), {
      f32: 1.5, f64: -1.0e300,
      numfloat: 0.1, numdouble: 1.0e300,
      lfloat: [1.5], ldouble: [-1.0e300],
      lnfloat32: [1.5], lnfloat64: [-1.0e300],
   });
}

function allTypeCases(): number {
   return runCases("allType", allType, [
      ["allType_zero", allTypeZero()],
      ["allType_min", allTypeMin()],
      ["allType_max", allTypeMax()],
      ["allType_floats", allTypeFloats()],
   ]);
}

// ============================================================================
// 导出 allType 的实际字节，供 compare_proto_vectors 做四语言比对
// ============================================================================

function bytesToHex(bytes: Uint8Array): string {
   return Array.from(bytes)
      .map((b) => b.toString(16).padStart(2, "0"))
      .join("");
}

function exportProtoVectors(): void {
   const here = dirname(fileURLToPath(import.meta.url));
   const cases: Array<[string, allType]> = [
      ["allType_zero", allTypeZero()],
      ["allType_min", allTypeMin()],
      ["allType_max", allTypeMax()],
      ["allType_floats", allTypeFloats()],
   ];
   const doc = {
      lang: "ts",
      cases: cases.map(([name, m]) => ({ name, body_hex: bytesToHex(encodeOf(m)) })),
   };
   const path = join(here, "..", "vectors", "proto_ts.json");
   writeFileSync(path, JSON.stringify(doc, null, 2) + "\n");
   console.log(`  [export] ${path} (${cases.length} cases)`);
}

// ============================================================================
// 跨语言解码：解其它语言编出的字节，dump 出来给 compare_xdecode 对照
// ============================================================================
//
// compare_proto_vectors 只证明「同一份数据四语言编出的字节一样」，推不出
// 「A 写的 B 能读懂」。这里每种语言都去解另外三语言的字节，把解出来的数据 dump
// 成 JSON，再由 compare_xdecode.ts 逐字段对照。
//
// dump 里刻意不出现裸 JSON number：整数写成 "i:123"（JS 的 number 只有 2^53，
// uint64 会失真），浮点写成 "d:<double 位模式 hex>"（避开各语言浮点格式化差异）。

function doubleHex(v: number): string {
   const buf = new ArrayBuffer(8);
   new DataView(buf).setFloat64(0, v, false);
   return Array.from(new Uint8Array(buf))
      .map((b) => b.toString(16).padStart(2, "0"))
      .join("");
}

function dumpValue(v: unknown): unknown {
   if (v === null || v === undefined) return null;
   if (typeof v === "boolean") return v;
   if (typeof v === "bigint") return "i:" + v.toString();
   if (typeof v === "number") {
      // 按「数学值」判，不按运行时类型：1e300 也是 Number.isInteger() === true，
      // 但转成 BigInt 会把精度问题变成一串 300 位数字。
      return Number.isInteger(v) && Math.abs(v) <= Number.MAX_SAFE_INTEGER
         ? "i:" + BigInt(v).toString()
         : "d:" + doubleHex(v);
   }
   if (typeof v === "string") return "s:" + v;
   if (Array.isArray(v)) return v.map(dumpValue);
   if (typeof v === "object") {
      const src = v as Record<string, unknown>;
      const out: Record<string, unknown> = {};
      for (const key of Object.keys(src).sort()) {
         // msgId 是生成器附加的协议号，不属于线上数据，Erl/C# 那边没有这个字段
         if (key === "msgId") continue;
         out[key] = dumpValue(src[key]);
      }
      return out;
   }
   throw new Error(`dumpValue: unsupported ${typeof v}`);
}

function hexToBytes(hex: string): Uint8Array {
   const out = new Uint8Array(hex.length / 2);
   for (let i = 0; i < out.length; i++) {
      out[i] = parseInt(hex.slice(i * 2, i * 2 + 2), 16);
   }
   return out;
}

function sameBytes(a: Uint8Array, b: Uint8Array): boolean {
   if (a.length !== b.length) return false;
   for (let i = 0; i < a.length; i++) if (a[i] !== b[i]) return false;
   return true;
}

function crossDecode(): void {
   const here = dirname(fileURLToPath(import.meta.url));
   const vectorsDir = join(here, "..", "vectors");
   const sources: Array<{ lang: string; cases: Array<{ name: string; body_hex: string }> }> = [];
   for (const lang of ["erl", "ts", "cs", "lua"]) {
      const path = join(vectorsDir, `proto_${lang}.json`);
      if (!existsSync(path)) continue;
      sources.push(JSON.parse(readFileSync(path, "utf8")));
   }

   const cases = ["allType_zero", "allType_min", "allType_max", "allType_floats"].map((name) => {
      const decoded: Record<string, unknown> = {};
      for (const src of sources) {
         const found = src.cases.find((c) => c.name === name);
         if (!found) continue;
         const bytes = hexToBytes(found.body_hex);
         const msg = decodeInto(allType, bytes, `${name}<-${src.lang}`);
         // 解完再编回去必须一字不差：能拦住「漏读某字段、编码时也刚好不写它」这种互补 bug
         const again = encodeOf(msg);
         if (!sameBytes(again, bytes)) {
            throw new Error(
               `${name}: re-encode after decoding ${src.lang} bytes differs ` +
                  `(${again.length} vs ${bytes.length} bytes)`,
            );
         }
         decoded[src.lang] = dumpValue(msg);
      }
      return { name, decoded };
   });

   const path = join(vectorsDir, "xdecode_ts.json");
   writeFileSync(path, JSON.stringify({ lang: "ts", cases }, null, 2) + "\n");
   console.log(`  [xdecode] ts <- ${sources.length} source(s), ${cases.length} cases`);
}

function main(): void {
   if (process.argv.includes("--cross")) {
      crossDecode();
      return;
   }
   console.log("protoTest.ts");
   const total = scalarCases() + listCases() + structCases() + allTypeCases();
   exportProtoVectors();
   console.log(`protoTest.ts: ${total} cases all ok`);
}

main();
