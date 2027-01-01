/**
 * 四语言「A 编码 -> B 解码」一致性检查。
 *
 * 前一步 compare_proto_vectors 只证明「同一份数据，四语言编出的字节一样」。
 * 那推不出「A 写的字节 B 能读懂」——字节一样但解码器理解不同，线上还是会串味。
 *
 * 所以每种语言的 protoTest 都额外跑一遍 cross 模式：
 *   读取 vectors/proto_<lang>.json 里四种语言编出的字节 -> 用自己的 decode 解
 *   -> 把解出来的数据 dump 成 JSON 写进 vectors/xdecode_<lang>.json
 * 这里把 4 x 4 = 16 个组合（4 个解码器 x 4 份源字节）逐字段对照，全部必须相同。
 *
 * dump 里没有裸 JSON number，避免跨语言比不了：
 *   整数   -> "i:123"           （JS 的 number 只有 2^53，uint64 会失真）
 *   浮点   -> "d:<16 位 hex>"    （double 位模式，避开各语言浮点格式化差异）
 *   字符串 -> "s:..."，bool 用原生 true/false，未设置 -> null
 *
 * 运行：node --experimental-strip-types compare_xdecode.ts
 * 某个语言的运行时没装时，对应的 xdecode json 不存在，跳过该语言。
 */
import { existsSync, readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

interface Doc {
   lang: string;
   cases: Array<{ name: string; decoded: Record<string, unknown> }>;
}

const here = dirname(fileURLToPath(import.meta.url));
const vectorsDir = join(here, "vectors");
const langs = ["erl", "ts", "cs", "lua"] as const;

const docs: Doc[] = [];
const missing: string[] = [];

for (const lang of langs) {
   const path = join(vectorsDir, `xdecode_${lang}.json`);
   if (!existsSync(path)) {
      missing.push(lang);
      continue;
   }
   docs.push(JSON.parse(readFileSync(path, "utf8")) as Doc);
}

if (docs.length < 2) {
   console.log(`compare_xdecode: need at least 2 languages, got ${docs.length}`);
   console.log("  (run `protoTest --cross` for each language first)");
   process.exit(1);
}

if (missing.length > 0) {
   console.log(`  [xdecode] skipped (no dump): ${missing.join(", ")}`);
}

const names = docs[0].cases.map((c) => c.name);
let failed = 0;
let cells = 0;

for (const name of names) {
   const entries: Array<{ consumer: string; source: string; dump: unknown }> = [];
   for (const doc of docs) {
      const found = doc.cases.find((c) => c.name === name);
      if (!found) continue;
      for (const [source, dump] of Object.entries(found.decoded)) {
         entries.push({ consumer: doc.lang, source, dump });
      }
   }
   if (entries.length === 0) {
      failed++;
      console.log(`  [xdecode] ${name.padEnd(16)} no dump at all`);
      continue;
   }

   // 基准优先取「自己解自己」的那格：它同时被 round-trip 用例验证过，最可信
   const base = entries.find((e) => e.consumer === e.source) ?? entries[0];
   const diffs: string[] = [];

   for (const e of entries) {
      if (e === base) continue;
      cells++;
      const d = firstDiff(base.dump, e.dump, "");
      if (d) diffs.push(`${e.consumer} decoding ${e.source}${d}`);
   }

   if (diffs.length === 0) {
      console.log(
         `  [xdecode] ${name.padEnd(16)} ${docs.length}x${docs.length}=${entries.length} cells identical`,
      );
   } else {
      failed++;
      console.log(`  [xdecode] ${name.padEnd(16)} MISMATCH (base ${base.consumer} decoding ${base.source})`);
      for (const d of diffs) console.log(`      ${d}`);
   }
}

console.log(
   failed === 0
      ? `compare_xdecode: ${names.length} cases, ${cells} cross-decode cells identical`
      : `compare_xdecode: ${failed}/${names.length} cases differ`,
);

process.exit(failed === 0 ? 0 : 1);

/** 返回第一处差异（带字段路径），完全相同时返回 null。 */
function firstDiff(a: unknown, b: unknown, path: string): string | null {
   if (a === b) return null;
   if (a === null || b === null) {
      return ` ${path || "<root>"}: ${JSON.stringify(a)} != ${JSON.stringify(b)}`;
   }
   if (typeof a !== typeof b) {
      return ` ${path || "<root>"}: type ${typeof a} != ${typeof b}`;
   }
   if (typeof a !== "object" || typeof b !== "object") {
      return ` ${path || "<root>"}: ${JSON.stringify(a)} != ${JSON.stringify(b)}`;
   }
   const arrA = Array.isArray(a);
   const arrB = Array.isArray(b);
   if (arrA !== arrB) {
      return ` ${path || "<root>"}: ${arrA ? "array" : "object"} vs ${arrB ? "array" : "object"}`;
   }
   if (arrA && arrB) {
      const la = a as unknown[];
      const lb = b as unknown[];
      if (la.length !== lb.length) {
         return ` ${path}: length ${la.length} != ${lb.length}`;
      }
      for (let i = 0; i < la.length; i++) {
         const d = firstDiff(la[i], lb[i], `${path}[${i}]`);
         if (d) return d;
      }
      return null;
   }
   const oa = a as Record<string, unknown>;
   const ob = b as Record<string, unknown>;
   for (const k of Object.keys(oa)) {
      if (!(k in ob)) return ` ${path}.${k}: missing on the other side`;
   }
   for (const k of Object.keys(ob)) {
      if (!(k in oa)) return ` ${path}.${k}: missing on the other side`;
   }
   for (const k of Object.keys(oa)) {
      const d = firstDiff(oa[k], ob[k], `${path}.${k}`);
      if (d) return d;
   }
   return null;
}
