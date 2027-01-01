// genProto 自动生成, 请勿手动修改 | 内容指纹 03818609
// 模块 3_bench -> pbBench：本文件由 genProto 按 mpdf 模块拆分生成
import type { ByteArray, ProtoMessage } from "./protoMsg.ts";
import { comboLeaf } from "./pbCombo.ts";
import { phoneNumber } from "./pbTest.ts";

/**
 * 基准测试用的叶子记录：比 comboLeaf 多一个 binary，方便压字节串编解码
 */
export class benchLeaf {
	public static readonly PROTO_ID = 53;
	public msgId: number = 53;
		public id: number = 0;                       // 叶节点编号
		public tag: string = "";                     // 叶节点标签
		public blob: Uint8Array = new Uint8Array();  // 附加二进制数据

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.id);
			byteArray.write_string(this.tag);
			byteArray.write_binary(this.blob);
	}

	public decode(byteArray: ByteArray): void {
			this.id = byteArray.read_int32();
			this.tag = byteArray.read_string();
			this.blob = byteArray.read_binary();
	}
}

export class tBenchScalar {
	public static readonly PROTO_ID = 54;
	public msgId: number = 54;
		public a1: number = 0;                     // int32 第 1 个
		public a2: number = 0;                     // int32 第 2 个
		public a3: number = 0;                     // int32 第 3 个
		public a4: number = 0;                     // int32 第 4 个
		public a5: number = 0;                     // int32 第 5 个
		public a6: number = 0;                     // int32 第 6 个
		public a7: number = 0;                     // int32 第 7 个
		public a8: number = 0;                     // int32 第 8 个
		public b1: bigint = 0n;                    // int64 第 1 个
		public b2: bigint = 0n;                    // int64 第 2 个
		public b3: bigint = 0n;                    // int64 第 3 个
		public b4: bigint = 0n;                    // int64 第 4 个
		public s1: string = "";                    // 字符串 第 1 个
		public s2: string = "";                    // 字符串 第 2 个
		public s3: string = "";                    // 字符串 第 3 个
		public s4: string = "";                    // 字符串 第 4 个
		public p1: Uint8Array = new Uint8Array();  // binary 第 1 个
		public p2: Uint8Array = new Uint8Array();  // binary 第 2 个
		public p3: Uint8Array = new Uint8Array();  // binary 第 3 个
		public p4: Uint8Array = new Uint8Array();  // binary 第 4 个
		public f1: boolean = false;                // 布尔第 1 个
		public f2: boolean = false;                // 布尔第 2 个
		public f3: number = 0;                     // 单精度
		public f4: number = 0;                     // 双精度

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.a1);
			byteArray.write_int32(this.a2);
			byteArray.write_int32(this.a3);
			byteArray.write_int32(this.a4);
			byteArray.write_int32(this.a5);
			byteArray.write_int32(this.a6);
			byteArray.write_int32(this.a7);
			byteArray.write_int32(this.a8);
			byteArray.write_int64(this.b1);
			byteArray.write_int64(this.b2);
			byteArray.write_int64(this.b3);
			byteArray.write_int64(this.b4);
			byteArray.write_string(this.s1);
			byteArray.write_string(this.s2);
			byteArray.write_string(this.s3);
			byteArray.write_string(this.s4);
			byteArray.write_binary(this.p1);
			byteArray.write_binary(this.p2);
			byteArray.write_binary(this.p3);
			byteArray.write_binary(this.p4);
			byteArray.write_bool(this.f1);
			byteArray.write_bool(this.f2);
			byteArray.write_float(this.f3);
			byteArray.write_double(this.f4);
	}

	public decode(byteArray: ByteArray): void {
			this.a1 = byteArray.read_int32();
			this.a2 = byteArray.read_int32();
			this.a3 = byteArray.read_int32();
			this.a4 = byteArray.read_int32();
			this.a5 = byteArray.read_int32();
			this.a6 = byteArray.read_int32();
			this.a7 = byteArray.read_int32();
			this.a8 = byteArray.read_int32();
			this.b1 = byteArray.read_int64();
			this.b2 = byteArray.read_int64();
			this.b3 = byteArray.read_int64();
			this.b4 = byteArray.read_int64();
			this.s1 = byteArray.read_string();
			this.s2 = byteArray.read_string();
			this.s3 = byteArray.read_string();
			this.s4 = byteArray.read_string();
			this.p1 = byteArray.read_binary();
			this.p2 = byteArray.read_binary();
			this.p3 = byteArray.read_binary();
			this.p4 = byteArray.read_binary();
			this.f1 = byteArray.read_bool();
			this.f2 = byteArray.read_bool();
			this.f3 = byteArray.read_float();
			this.f4 = byteArray.read_double();
	}
}

export class tBenchList {
	public static readonly PROTO_ID = 55;
	public msgId: number = 55;
		public scores: number[] = [];      // 大 int32 列表
		public labels: string[] = [];      // 字符串列表
		public chunks: Uint8Array[] = [];  // binary 列表
		public items: benchLeaf[] = [];    // 记录列表（本文件的叶子）
		public extras: comboLeaf[] = [];   // 记录列表（2_combo 的叶子）

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.scores, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.labels, (item) => byteArray.write_string(item));
			byteArray.write_list(this.chunks, (item) => byteArray.write_binary(item));
			byteArray.write_list(this.items, (item) => item.encode(byteArray));
			byteArray.write_list(this.extras, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			this.scores = byteArray.read_list(() => byteArray.read_int32());
			this.labels = byteArray.read_list(() => byteArray.read_string());
			this.chunks = byteArray.read_list(() => byteArray.read_binary());
			this.items = byteArray.read_list(() => {
				const item = new benchLeaf();
				item.decode(byteArray);
				return item;
			});
			this.extras = byteArray.read_list(() => {
				const item = new comboLeaf();
				item.decode(byteArray);
				return item;
			});
	}
}

export class tBenchMap {
	public static readonly PROTO_ID = 56;
	public msgId: number = 56;
		public attrs: Map<string, number> | null = null;        // string -> int32
		public rev: Map<number, string> | null = null;          // int32 -> string
		public lookup: Map<string, benchLeaf> | null = null;    // string -> 记录
		public phones: Map<string, phoneNumber> | null = null;  // string -> 记录（0_test 的）
		public tags: Map<string, string> | null = null;         // string -> string

	public encode(byteArray: ByteArray): void {
			byteArray.write_map(this.attrs, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.rev, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.lookup, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.phones, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.tags, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_string(v);
			});
	}

	public decode(byteArray: ByteArray): void {
			this.attrs = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.rev = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.lookup = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new benchLeaf();
				__v.decode(byteArray);
				return __v;
			});
			this.phones = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new phoneNumber();
				__v.decode(byteArray);
				return __v;
			});
			this.tags = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
	}
}

export class tBenchOneof {
	public static readonly PROTO_ID = 57;
	public msgId: number = 57;
		public seq: number = 0;                       // 序号，固定字段
		public reward: [number, any] | null = null;   // 奖励 [1=gold, 2=coupon, 3=leaf, 4=phone]
		public meta: [number, any] | null = null;     // 元信息 [1=code, 2=note]
		public payload: [number, any] | null = null;  // 载荷 [1=raw, 2=text, 3=blob]
		public tip: string = "";                      // 提示语，验证 oneof 之后的字段偏移

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.seq);
			if (!this.reward) {
				byteArray.write_uint8(0);
			} else {
				switch (this.reward[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.reward[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.reward[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						this.reward[1].encode(byteArray);
						break;
					case 4:
						byteArray.write_uint8(4);
						this.reward[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			if (!this.meta) {
				byteArray.write_uint8(0);
			} else {
				switch (this.meta[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.meta[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.meta[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			if (!this.payload) {
				byteArray.write_uint8(0);
			} else {
				switch (this.payload[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_binary(this.payload[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.payload[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						this.payload[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_string(this.tip);
	}

	public decode(byteArray: ByteArray): void {
			this.seq = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.reward = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.reward = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.reward = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = new benchLeaf();
						__ov.decode(byteArray);
						this.reward = [3, __ov];
						break;
					}
					case 4:
					{
						let __ov: any;
						__ov = new phoneNumber();
						__ov.decode(byteArray);
						this.reward = [4, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.meta = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.meta = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.meta = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.payload = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_binary();
						this.payload = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.payload = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = new benchLeaf();
						__ov.decode(byteArray);
						this.payload = [3, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.tip = byteArray.read_string();
	}
}

export class tBenchNested {
	public static readonly PROTO_ID = 58;
	public msgId: number = 58;
		public root: benchLeaf | null = null;       // 单条记录
		public contact: phoneNumber | null = null;  // 另一模块的单条记录
		public leaf: comboLeaf | null = null;       // 第三模块的单条记录
		public children: benchLeaf[] = [];          // 记录列表
		public contacts: phoneNumber[] = [];        // 记录列表

	public encode(byteArray: ByteArray): void {
			if (this.root) {
				byteArray.write_uint8(1);
				this.root.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.contact) {
				byteArray.write_uint8(1);
				this.contact.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.leaf) {
				byteArray.write_uint8(1);
				this.leaf.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_list(this.children, (item) => item.encode(byteArray));
			byteArray.write_list(this.contacts, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			const hasroot = byteArray.read_uint8() > 0;
			if (hasroot) {
				this.root = new benchLeaf();
				this.root.decode(byteArray);
			} else {
				this.root = null;
			}
			const hascontact = byteArray.read_uint8() > 0;
			if (hascontact) {
				this.contact = new phoneNumber();
				this.contact.decode(byteArray);
			} else {
				this.contact = null;
			}
			const hasleaf = byteArray.read_uint8() > 0;
			if (hasleaf) {
				this.leaf = new comboLeaf();
				this.leaf.decode(byteArray);
			} else {
				this.leaf = null;
			}
			this.children = byteArray.read_list(() => {
				const item = new benchLeaf();
				item.decode(byteArray);
				return item;
			});
			this.contacts = byteArray.read_list(() => {
				const item = new phoneNumber();
				item.decode(byteArray);
				return item;
			});
	}
}

/**
 * 所有类别混在一个协议里，是基准测试的主载荷
 */
export class tBenchHeavy {
	public static readonly PROTO_ID = 59;
	public msgId: number = 59;
		public seq: number = 0;                                 // 序号
		public title: string = "";                              // 标题
		public root: benchLeaf | null = null;                   // 单条记录
		public items: benchLeaf[] = [];                         // 记录列表
		public scores: number[] = [];                           // 标量列表
		public labels: string[] = [];                           // 字符串列表
		public chunks: Uint8Array[] = [];                       // binary 列表
		public attrs: Map<string, number> | null = null;        // string -> int32
		public rev: Map<number, string> | null = null;          // int32 -> string
		public lookup: Map<string, benchLeaf> | null = null;    // string -> 记录
		public phones: Map<string, phoneNumber> | null = null;  // string -> 记录
		public reward: [number, any] | null = null;             // 奖励 [1=gold, 2=coupon, 3=leaf, 4=phone]
		public meta: [number, any] | null = null;               // 元信息 [1=code, 2=note]
		public payload: Uint8Array = new Uint8Array();          // 大块二进制
		public extras: comboLeaf[] = [];                        // 记录列表（2_combo 的叶子）

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.seq);
			byteArray.write_string(this.title);
			if (this.root) {
				byteArray.write_uint8(1);
				this.root.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_list(this.items, (item) => item.encode(byteArray));
			byteArray.write_list(this.scores, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.labels, (item) => byteArray.write_string(item));
			byteArray.write_list(this.chunks, (item) => byteArray.write_binary(item));
			byteArray.write_map(this.attrs, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.rev, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.lookup, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.phones, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			if (!this.reward) {
				byteArray.write_uint8(0);
			} else {
				switch (this.reward[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.reward[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.reward[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						this.reward[1].encode(byteArray);
						break;
					case 4:
						byteArray.write_uint8(4);
						this.reward[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			if (!this.meta) {
				byteArray.write_uint8(0);
			} else {
				switch (this.meta[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.meta[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.meta[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_binary(this.payload);
			byteArray.write_list(this.extras, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			this.seq = byteArray.read_int32();
			this.title = byteArray.read_string();
			const hasroot = byteArray.read_uint8() > 0;
			if (hasroot) {
				this.root = new benchLeaf();
				this.root.decode(byteArray);
			} else {
				this.root = null;
			}
			this.items = byteArray.read_list(() => {
				const item = new benchLeaf();
				item.decode(byteArray);
				return item;
			});
			this.scores = byteArray.read_list(() => byteArray.read_int32());
			this.labels = byteArray.read_list(() => byteArray.read_string());
			this.chunks = byteArray.read_list(() => byteArray.read_binary());
			this.attrs = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.rev = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.lookup = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new benchLeaf();
				__v.decode(byteArray);
				return __v;
			});
			this.phones = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new phoneNumber();
				__v.decode(byteArray);
				return __v;
			});
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.reward = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.reward = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.reward = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = new benchLeaf();
						__ov.decode(byteArray);
						this.reward = [3, __ov];
						break;
					}
					case 4:
					{
						let __ov: any;
						__ov = new phoneNumber();
						__ov.decode(byteArray);
						this.reward = [4, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.meta = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.meta = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.meta = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.payload = byteArray.read_binary();
			this.extras = byteArray.read_list(() => {
				const item = new comboLeaf();
				item.decode(byteArray);
				return item;
			});
	}
}

export const MESSAGES: Record<number, new () => ProtoMessage> = {
	53: benchLeaf,
	54: tBenchScalar,
	55: tBenchList,
	56: tBenchMap,
	57: tBenchOneof,
	58: tBenchNested,
	59: tBenchHeavy,
};
