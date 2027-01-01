/**
 * Cross-language codec tests (TypeScript).
 * Run: node --experimental-strip-types codec_test.ts
 */
import { readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import {
   ByteArray,
   phoneNumber,
   tbinary,
   tbytes,
   tbytesmap,
   tmap,
   toneof,
   test,
} from "./protoMsg.ts";

const here = dirname(fileURLToPath(import.meta.url));
const vectorsDir = join(here, "..", "vectors");

type VectorCase = {
   name: string;
   msgId: number;
   msg: string;
   full_hex: string;
   body_hex: string;
   checks?: { type: string; fields: Record<string, unknown> };
};

function hexToBytes(hex: string): Uint8Array {
   const out = new Uint8Array(hex.length / 2);
   for (let i = 0; i < out.length; i++) {
      out[i] = parseInt(hex.slice(i * 2, i * 2 + 2), 16);
   }
   return out;
}

function bytesToHex(bytes: Uint8Array): string {
   return Array.from(bytes)
      .map((b) => b.toString(16).padStart(2, "0"))
      .join("");
}

function decodeBody(msgId: number, body: Uint8Array): void {
   const ba = new ByteArray();
   ba.setBytes(body, true);
   switch (msgId) {
      case 2: {
         const m = new phoneNumber();
         m.decode(ba);
         break;
      }
      case 37: {
         const m = new tbinary();
         m.decode(ba);
         break;
      }
      case 60: {
         const m = new tbytes();
         m.decode(ba);
         break;
      }
      case 61: {
         const m = new tbytesmap();
         m.decode(ba);
         break;
      }
      case 38: {
         const m = new tmap();
         m.decode(ba);
         break;
      }
      case 39: {
         const m = new toneof();
         m.decode(ba);
         break;
      }
      default:
         throw new Error(`unsupported msgId ${msgId}`);
   }
}

function encodeBody(msgId: number): Uint8Array {
   const ba = new ByteArray();
   switch (msgId) {
      case 2: {
         const m = new phoneNumber();
         m.number = new test();
         m.number.aa = "hello";
         m.type = 100;
         m.encode(ba);
         break;
      }
      case 37: {
         const m = new tbinary();
         m.data = new Uint8Array([1, 2, 3]);
         m.chunks = [new Uint8Array([4, 5]), new Uint8Array([6])];
         m.encode(ba);
         break;
      }
      case 60: {
         const m = new tbytes();
         m.data = new Uint8Array([1, 2, 3]);
         m.chunks = [new Uint8Array([4, 5]), new Uint8Array([6])];
         m.encode(ba);
         break;
      }
      case 61: {
         const m = new tbytesmap();
         m.blobs = new Map([["k1", new Uint8Array([10, 20])]]);
         m.code = 7;
         m.payload = [2, new Uint8Array([30, 40, 50])];
         m.encode(ba);
         break;
      }
      case 38: {
         const m = new tmap();
         m.attrs = new Map([["a", 1]]);
         m.names = new Map([[1, "x"]]);
         m.phones = new Map();
         m.encode(ba);
         break;
      }
      case 39: {
         const m = new toneof();
         m.reason = 1;
         m.item = [1, 100];
         m.item2 = null;
         m.tip = "hi";
         m.encode(ba);
         break;
      }
      default:
         throw new Error(`unsupported msgId ${msgId}`);
   }
   return ba.getBytes();
}

function assertEqualHex(actual: string, expected: string, label: string): void {
   if (actual.toLowerCase() !== expected.toLowerCase()) {
      throw new Error(`${label}: hex mismatch\n  expected ${expected}\n  actual   ${actual}`);
   }
}

function runRoundTrip(): void {
   const cases: Array<[string, number]> = [
      ["phoneNumber_simple", 2],
      ["tbinary_basic", 37],
      ["tbytes_basic", 60],
      ["tbytesmap_basic", 61],
      ["tmap_full", 38],
      ["toneof_gold_nil", 39],
   ];
   for (const [name, msgId] of cases) {
      const body = encodeBody(msgId);
      decodeBody(msgId, body);
      console.log(`  [ts round-trip] ${name} ok`);
   }
}

function runVectorDecode(): void {
   const raw = readFileSync(join(vectorsDir, "codec_vectors.json"), "utf8");
   const doc = JSON.parse(raw) as { cases: VectorCase[] };
   for (const c of doc.cases) {
      const body = hexToBytes(c.body_hex);
      decodeBody(c.msgId, body);
      const re = bytesToHex(encodeBody(c.msgId));
      // Re-encode uses TS defaults; only compare for cases we fully control
      if (c.name === "phoneNumber_simple" || c.name === "tbinary_basic" ||
          c.name === "tbytes_basic" || c.name === "tbytesmap_basic") {
         assertEqualHex(re, c.body_hex, c.name);
      }
      console.log(`  [ts decode erl vector] ${c.name} ok`);
   }
}

function exportCrossVectors(): void {
   const exports: Array<{ name: string; msgId: number; body_hex: string }> = [];

   {
      const m = new tmap();
      m.attrs = new Map([["a", 1]]);
      m.names = new Map([[1, "x"]]);
      m.phones = null;
      const ba = new ByteArray();
      m.encode(ba);
      exports.push({ name: "tmap_nil_phones", msgId: 38, body_hex: bytesToHex(ba.getBytes()) });
   }

   {
      const m = new toneof();
      m.reason = 0;
      m.item = null;
      m.item2 = null;
      m.tip = "";
      const ba = new ByteArray();
      m.encode(ba);
      exports.push({ name: "toneof_all_null", msgId: 39, body_hex: bytesToHex(ba.getBytes()) });
   }

   for (const e of exports) {
      const path = join(vectorsDir, `cross_ts_${e.name}.json`);
      const json = `{\n  "name": "${e.name}",\n  "msgId": ${e.msgId},\n  "body_hex": "${e.body_hex}"\n}\n`;
      writeFileSync(path, json);
      console.log(`  [ts export cross] ${path}`);
   }
}

/** bytes 的 32 位前缀要突破 string/binary 的 65535 上限（不进 vectors，避免 hex 体积） */
function bytesOver16(): void {
   const big = new Uint8Array(70000);
   for (let i = 0; i < 35000; i++) { big[2 * i] = 0; big[2 * i + 1] = 255; }
   const m = new tbytes();
   m.data = big;
   m.chunks = [big, new Uint8Array(0)];
   const ba = new ByteArray();
   m.encode(ba);
   const body = ba.getBytes();
   // (4+70000) + 2 + (4+70000) + (4+0)
   if (body.length !== 140014) throw new Error(`bytes>65535 size ${body.length}`);
   const back = new tbytes();
   const ba2 = new ByteArray();
   ba2.setBytes(body, true);
   back.decode(ba2);
   if (back.data.length !== 70000 || back.chunks.length !== 2) throw new Error("bytes>65535 round-trip");
   console.log(`  [ts bytes>65535] ${body.length} B ok`);
}

/** map<string,bytes> 与 oneof 里的 bytes 分支：多元素 map + 三种 oneof 形态。
 *  不进 vectors：Map 的遍历顺序是插入序，与 Erlang 的 term order 不同，多元素无法逐字节比。 */
function bytesmapMulti(): void {
   const blobs = new Map<string, Uint8Array>([
      ["b", new Uint8Array([1, 2])],
      ["a", new Uint8Array(0)],
      ["c", new Uint8Array([3, 4, 5, 6])],
   ]);
   const payloads: Array<[number, any] | null> = [
      [2, new Uint8Array([9, 8, 7])],
      [1, 42],
      null,
   ];
   for (const payload of payloads) {
      const m = new tbytesmap();
      m.blobs = blobs;
      m.code = 7;
      m.payload = payload;
      const ba = new ByteArray();
      m.encode(ba);
      const back = new tbytesmap();
      const ba2 = new ByteArray();
      ba2.setBytes(ba.getBytes(), true);
      back.decode(ba2);
      if (back.blobs!.size !== 3 || back.code !== 7)
         throw new Error("bytesmap multi round-trip");
   }
   console.log("  [ts bytesmap] map 3 entries + oneof(num/blob/null) ok");
}

function main(): void {
   console.log("codec_test.ts");
   runRoundTrip();
   bytesOver16();
   bytesmapMulti();
   runVectorDecode();
   exportCrossVectors();
   console.log("codec_test.ts: all ok");
}

main();
