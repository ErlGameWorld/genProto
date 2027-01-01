/**
 * 四语言 allType 字节一致性检查。
 *
 * 各语言的 protoTest 会把 allType 的四条用例（全默认 / 全最小 / 全最大 / 只改浮点，
 * 合计覆盖 56 个字段的全部类型）编码成 hex，写进 test/vectors/proto_<lang>.json。
 * 这里逐字节比对：同一份协议、同一份用例，四种语言必须产生完全相同的 body。
 *
 * 为什么单独做这件事：round-trip 只能证明「自己写的自己能读」，证明不了
 * 「A 语言写的 B 语言能读」。integer / number 这种带 tag 的变长类型最容易各写各的，
 * 曾经的 C# 就直接写定宽 int64 / double，自己 round-trip 完全正常，跟别人对不上。
 *
 * 运行：node --experimental-strip-types compare_proto_vectors.ts
 * 某个语言的运行时没装时，对应的 json 不存在，跳过该语言（不算失败）。
 */
import { existsSync, readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

interface Doc {
   lang: string;
   cases: Array<{ name: string; body_hex: string }>;
}

const here = dirname(fileURLToPath(import.meta.url));
const vectorsDir = join(here, "vectors");
const langs = ["erl", "ts", "cs", "lua"] as const;

const docs: Doc[] = [];
const missing: string[] = [];

for (const lang of langs) {
   const path = join(vectorsDir, `proto_${lang}.json`);
   if (!existsSync(path)) {
      missing.push(lang);
      continue;
   }
   docs.push(JSON.parse(readFileSync(path, "utf8")) as Doc);
}

if (docs.length < 2) {
   console.log(`compare_proto_vectors: need at least 2 languages, got ${docs.length}`);
   console.log("  (run the protoTest suites first)");
   process.exit(1);
}

if (missing.length > 0) {
   console.log(`  [compare] skipped (no vectors): ${missing.join(", ")}`);
}

const base = docs[0];
let failed = 0;
let checked = 0;

for (const baseCase of base.cases) {
   const name = baseCase.name;
   const bodyBytes = baseCase.body_hex.length / 2;
   const diff: string[] = [];

   for (const doc of docs.slice(1)) {
      const other = doc.cases.find((c) => c.name === name);
      if (!other) {
         diff.push(`${doc.lang}: missing case`);
         continue;
      }
      if (other.body_hex.toLowerCase() !== baseCase.body_hex.toLowerCase()) {
         diff.push(`${doc.lang}: ${firstDiff(baseCase.body_hex, other.body_hex)}`);
      }
   }

   checked++;
   if (diff.length === 0) {
      console.log(`  [compare] ${name.padEnd(16)} ${String(bodyBytes).padStart(4)} B ${docs.map((d) => d.lang).join(" ")} identical`);
   } else {
      failed++;
      console.log(`  [compare] ${name.padEnd(16)} ${String(bodyBytes).padStart(4)} B MISMATCH`);
      for (const d of diff) console.log(`      ${d}`);
   }
}

console.log(
   failed === 0
      ? `compare_proto_vectors: ${checked} cases identical across ${docs.length} languages`
      : `compare_proto_vectors: ${failed}/${checked} cases differ`,
);

process.exit(failed === 0 ? 0 : 1);

/** 找到第一处不同，回报字节偏移和各自的字节，便于定位字段。 */
function firstDiff(a: string, b: string): string {
   const n = Math.min(a.length, b.length);
   let i = 0;
   while (i < n && a[i] === b[i]) i++;
   if (i === n && a.length !== b.length) {
      return `length ${a.length / 2} != ${b.length / 2} bytes, first extra at byte ${i / 2}`;
   }
   const byteIdx = Math.floor(i / 2);
   const start = Math.max(0, byteIdx - 4) * 2;
   return `first diff at byte ${byteIdx}: ${a.slice(start, start + 16)} != ${b.slice(start, start + 16)}`;
}
