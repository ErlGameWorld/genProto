// genProto 自动生成, 请勿手动修改 | 内容指纹 041e1d35
// 模块 2_combo -> pbCombo：本文件由 genProto 按 mpdf 模块拆分生成
import type { ByteArray, ProtoMessage } from "./protoMsg.ts";
import { phoneNumber } from "./pbTest.ts";
import { union } from "./pbTest.ts";

/**
 * 最底层的叶子记录，被 list / map / oneof 到处嵌套引用
 */
export class comboLeaf {
	public static readonly PROTO_ID = 41;
	public msgId: number = 41;
		public id: number = 0;    // 叶节点编号
		public tag: string = "";  // 叶节点标签

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.id);
			byteArray.write_string(this.tag);
	}

	public decode(byteArray: ByteArray): void {
			this.id = byteArray.read_int32();
			this.tag = byteArray.read_string();
	}
}

/**
 * 中间层节点：单条记录 + 记录列表 + 标量 map 混排
 */
export class comboNode {
	public static readonly PROTO_ID = 42;
	public msgId: number = 42;
		public head: comboLeaf | null = null;             // 头结点
		public leaves: comboLeaf[] = [];                  // 子叶列表
		public index: Map<string, number> | null = null;  // 名称 -> 序号

	public encode(byteArray: ByteArray): void {
			if (this.head) {
				byteArray.write_uint8(1);
				this.head.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_list(this.leaves, (item) => item.encode(byteArray));
			byteArray.write_map(this.index, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
	}

	public decode(byteArray: ByteArray): void {
			const hashead = byteArray.read_uint8() > 0;
			if (hashead) {
				this.head = new comboLeaf();
				this.head.decode(byteArray);
			} else {
				this.head = null;
			}
			this.leaves = byteArray.read_list(() => {
				const item = new comboLeaf();
				item.decode(byteArray);
				return item;
			});
			this.index = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
	}
}

/**
 * 再包一层：记录里套记录，验证多层嵌套的编解码顺序
 */
export class comboWrap {
	public static readonly PROTO_ID = 43;
	public msgId: number = 43;
		public name: string = "";                       // 包装名
		public node: comboNode | null = null;           // 内层节点
		public rev: Map<number, string> | null = null;  // 序号 -> 名称（与 node.index 反向）

	public encode(byteArray: ByteArray): void {
			byteArray.write_string(this.name);
			if (this.node) {
				byteArray.write_uint8(1);
				this.node.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_map(this.rev, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
	}

	public decode(byteArray: ByteArray): void {
			this.name = byteArray.read_string();
			const hasnode = byteArray.read_uint8() > 0;
			if (hasnode) {
				this.node = new comboNode();
				this.node.decode(byteArray);
			} else {
				this.node = null;
			}
			this.rev = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
	}
}

/**
 * 八种标量键值组合 + 两种 record 值，验证 map 编解码对 key/value 类型都成立
 */
export class tMapMatrix {
	public static readonly PROTO_ID = 44;
	public msgId: number = 44;
		public s_i: Map<string, number> | null = null;         // string -> int32
		public i_s: Map<number, string> | null = null;         // int32 -> string
		public s_s: Map<string, string> | null = null;         // string -> string
		public i_i: Map<number, number> | null = null;         // int32 -> int32
		public i64_i: Map<bigint, number> | null = null;       // int64 -> int32
		public u_s: Map<number, string> | null = null;         // uint32 -> string
		public s_b: Map<string, Uint8Array> | null = null;     // string -> binary
		public i_b: Map<number, Uint8Array> | null = null;     // int32 -> binary
		public s_rec: Map<string, phoneNumber> | null = null;  // string -> record（0_test 的）
		public i_leaf: Map<number, comboLeaf> | null = null;   // int32 -> record（本文件的）

	public encode(byteArray: ByteArray): void {
			byteArray.write_map(this.s_i, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.i_s, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.s_s, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.i_i, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.i64_i, (k) => {
				byteArray.write_int64(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.u_s, (k) => {
				byteArray.write_uint32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.s_b, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.i_b, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.s_rec, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.i_leaf, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				v.encode(byteArray);
			});
	}

	public decode(byteArray: ByteArray): void {
			this.s_i = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.i_s = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.s_s = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.i_i = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.i64_i = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int64();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.u_s = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_uint32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.s_b = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.i_b = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.s_rec = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new phoneNumber();
				__v.decode(byteArray);
				return __v;
			});
			this.i_leaf = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = new comboLeaf();
				__v.decode(byteArray);
				return __v;
			});
	}
}

/**
 * 每种元素类型一个字段，含标量 / 字符串 / binary / record
 */
export class tListMatrix {
	public static readonly PROTO_ID = 45;
	public msgId: number = 45;
		public lb: boolean[] = [];                         // bool 列表
		public li8: number[] = [];                         // int8 列表
		public lu8: number[] = [];                         // uint8 列表
		public li16: number[] = [];                        // int16 列表
		public lu16: number[] = [];                        // uint16 列表
		public li32: number[] = [];                        // int32 列表
		public lu32: number[] = [];                        // uint32 列表
		public li64: bigint[] = [];                        // int64 列表
		public lu64: bigint[] = [];                        // uint64 列表
		public lint: number[] = [];                        // 变长整数列表
		public lnum: number[] = [];                        // number 列表
		public lflt: number[] = [];                        // 单精度列表
		public ldbl: number[] = [];                        // 双精度列表
		public lstr: string[] = [];                        // 字符串列表
		public lbin: Uint8Array[] = [];                    // binary 列表
		public luni: union[] = [];                         // record 列表（0_test 的 union）
		public lph: phoneNumber[] = [];                    // record 列表
		public lleaf: comboLeaf[] = [];                    // record 列表（本文件的）
		public lnode: comboNode[] = [];                    // 列表元素本身是复合记录
		public lli32_1: number[] = [];                     // 同类型第 1 组
		public lli32_2: number[] = [];                     // 同类型第 2 组
		public lli32_3: number[] = [];                     // 同类型第 3 组
		public lmap_1: Map<string, number> | null = null;  // 同名 map 第 1 组
		public lmap_2: Map<string, number> | null = null;  // 同名 map 第 2 组
		public lmap_3: Map<string, number> | null = null;  // 同名 map 第 3 组

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.lb, (item) => byteArray.write_bool(item));
			byteArray.write_list(this.li8, (item) => byteArray.write_int8(item));
			byteArray.write_list(this.lu8, (item) => byteArray.write_uint8(item));
			byteArray.write_list(this.li16, (item) => byteArray.write_int16(item));
			byteArray.write_list(this.lu16, (item) => byteArray.write_uint16(item));
			byteArray.write_list(this.li32, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.lu32, (item) => byteArray.write_uint32(item));
			byteArray.write_list(this.li64, (item) => byteArray.write_int64(item));
			byteArray.write_list(this.lu64, (item) => byteArray.write_uint64(item));
			byteArray.write_list(this.lint, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.lnum, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lflt, (item) => byteArray.write_float(item));
			byteArray.write_list(this.ldbl, (item) => byteArray.write_double(item));
			byteArray.write_list(this.lstr, (item) => byteArray.write_string(item));
			byteArray.write_list(this.lbin, (item) => byteArray.write_binary(item));
			byteArray.write_list(this.luni, (item) => item.encode(byteArray));
			byteArray.write_list(this.lph, (item) => item.encode(byteArray));
			byteArray.write_list(this.lleaf, (item) => item.encode(byteArray));
			byteArray.write_list(this.lnode, (item) => item.encode(byteArray));
			byteArray.write_list(this.lli32_1, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.lli32_2, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.lli32_3, (item) => byteArray.write_int32(item));
			byteArray.write_map(this.lmap_1, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.lmap_2, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.lmap_3, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
	}

	public decode(byteArray: ByteArray): void {
			this.lb = byteArray.read_list(() => byteArray.read_bool());
			this.li8 = byteArray.read_list(() => byteArray.read_int8());
			this.lu8 = byteArray.read_list(() => byteArray.read_uint8());
			this.li16 = byteArray.read_list(() => byteArray.read_int16());
			this.lu16 = byteArray.read_list(() => byteArray.read_uint16());
			this.li32 = byteArray.read_list(() => byteArray.read_int32());
			this.lu32 = byteArray.read_list(() => byteArray.read_uint32());
			this.li64 = byteArray.read_list(() => byteArray.read_int64());
			this.lu64 = byteArray.read_list(() => byteArray.read_uint64());
			this.lint = byteArray.read_list(() => byteArray.read_integer());
			this.lnum = byteArray.read_list(() => byteArray.read_number());
			this.lflt = byteArray.read_list(() => byteArray.read_float());
			this.ldbl = byteArray.read_list(() => byteArray.read_double());
			this.lstr = byteArray.read_list(() => byteArray.read_string());
			this.lbin = byteArray.read_list(() => byteArray.read_binary());
			this.luni = byteArray.read_list(() => {
				const item = new union();
				item.decode(byteArray);
				return item;
			});
			this.lph = byteArray.read_list(() => {
				const item = new phoneNumber();
				item.decode(byteArray);
				return item;
			});
			this.lleaf = byteArray.read_list(() => {
				const item = new comboLeaf();
				item.decode(byteArray);
				return item;
			});
			this.lnode = byteArray.read_list(() => {
				const item = new comboNode();
				item.decode(byteArray);
				return item;
			});
			this.lli32_1 = byteArray.read_list(() => byteArray.read_int32());
			this.lli32_2 = byteArray.read_list(() => byteArray.read_int32());
			this.lli32_3 = byteArray.read_list(() => byteArray.read_int32());
			this.lmap_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.lmap_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.lmap_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
	}
}

/**
 * 9 种分支类型共用一个 oneof，验证 tag 派发和未选中分支不占字节
 */
export class tOneofMatrix {
	public static readonly PROTO_ID = 46;
	public msgId: number = 46;
		public payload: [number, any] | null = null;  // 载荷：9 个分支里最多一个有效 [1=flag, 2=num, 3=text, 4=raw, 5=phone, 6=leaf, 7=node, 8=ids, 9=tags]

	public encode(byteArray: ByteArray): void {
			if (!this.payload) {
				byteArray.write_uint8(0);
			} else {
				switch (this.payload[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_bool(this.payload[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_int32(this.payload[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						byteArray.write_string(this.payload[1]);
						break;
					case 4:
						byteArray.write_uint8(4);
						byteArray.write_binary(this.payload[1]);
						break;
					case 5:
						byteArray.write_uint8(5);
						this.payload[1].encode(byteArray);
						break;
					case 6:
						byteArray.write_uint8(6);
						this.payload[1].encode(byteArray);
						break;
					case 7:
						byteArray.write_uint8(7);
						this.payload[1].encode(byteArray);
						break;
					case 8:
						byteArray.write_uint8(8);
						byteArray.write_list(this.payload[1], (item) => byteArray.write_int32(item));
						break;
					case 9:
						byteArray.write_uint8(9);
						byteArray.write_list(this.payload[1], (item) => byteArray.write_string(item));
						break;
					default: throw new Error('invalid oneof');
				}
			}
	}

	public decode(byteArray: ByteArray): void {
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.payload = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_bool();
						this.payload = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.payload = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.payload = [3, __ov];
						break;
					}
					case 4:
					{
						let __ov: any;
						__ov = byteArray.read_binary();
						this.payload = [4, __ov];
						break;
					}
					case 5:
					{
						let __ov: any;
						__ov = new phoneNumber();
						__ov.decode(byteArray);
						this.payload = [5, __ov];
						break;
					}
					case 6:
					{
						let __ov: any;
						__ov = new comboLeaf();
						__ov.decode(byteArray);
						this.payload = [6, __ov];
						break;
					}
					case 7:
					{
						let __ov: any;
						__ov = new comboNode();
						__ov.decode(byteArray);
						this.payload = [7, __ov];
						break;
					}
					case 8:
					{
						let __ov: any;
						__ov = byteArray.read_list(() => byteArray.read_int32());
						this.payload = [8, __ov];
						break;
					}
					case 9:
					{
						let __ov: any;
						__ov = byteArray.read_list(() => byteArray.read_string());
						this.payload = [9, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
	}
}

/**
 * map 值 / record / oneof / 三条同类型列表混在一起，验证深层嵌套的偏移
 */
export class tNestDeep {
	public static readonly PROTO_ID = 47;
	public msgId: number = 47;
		public ms_leaf: Map<string, comboLeaf> | null = null;  // string -> 叶记录
		public wrap: comboWrap | null = null;                  // 三层记录嵌套
		public nested: [number, any] | null = null;            // 嵌套二选一 [1=as_node, 2=as_leaf]
		public lwrap_1: comboWrap[] = [];                      // 复合记录列表第 1 组
		public lwrap_2: comboWrap[] = [];                      // 复合记录列表第 2 组
		public lwrap_3: comboWrap[] = [];                      // 复合记录列表第 3 组

	public encode(byteArray: ByteArray): void {
			byteArray.write_map(this.ms_leaf, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			if (this.wrap) {
				byteArray.write_uint8(1);
				this.wrap.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (!this.nested) {
				byteArray.write_uint8(0);
			} else {
				switch (this.nested[0]) {
					case 1:
						byteArray.write_uint8(1);
						this.nested[1].encode(byteArray);
						break;
					case 2:
						byteArray.write_uint8(2);
						this.nested[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_list(this.lwrap_1, (item) => item.encode(byteArray));
			byteArray.write_list(this.lwrap_2, (item) => item.encode(byteArray));
			byteArray.write_list(this.lwrap_3, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			this.ms_leaf = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new comboLeaf();
				__v.decode(byteArray);
				return __v;
			});
			const haswrap = byteArray.read_uint8() > 0;
			if (haswrap) {
				this.wrap = new comboWrap();
				this.wrap.decode(byteArray);
			} else {
				this.wrap = null;
			}
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.nested = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = new comboNode();
						__ov.decode(byteArray);
						this.nested = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = new comboLeaf();
						__ov.decode(byteArray);
						this.nested = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.lwrap_1 = byteArray.read_list(() => {
				const item = new comboWrap();
				item.decode(byteArray);
				return item;
			});
			this.lwrap_2 = byteArray.read_list(() => {
				const item = new comboWrap();
				item.decode(byteArray);
				return item;
			});
			this.lwrap_3 = byteArray.read_list(() => {
				const item = new comboWrap();
				item.decode(byteArray);
				return item;
			});
	}
}

/**
 * 标量 / 字符串 / map / list / oneof 三轮交替，专门抓「临时变量跨字段复用」
 */
export class tInterleave {
	public static readonly PROTO_ID = 48;
	public msgId: number = 48;
		public n1: number = 0;                         // 第一轮 int32
		public s1: string = "";                        // 第一轮 string
		public m1: Map<string, number> | null = null;  // 第一轮 map
		public l1: number[] = [];                      // 第一轮 list
		public o1: [number, any] | null = null;        // 第一轮 oneof [1=a, 2=b]
		public n2: number = 0;                         // 第二轮 int32
		public s2: string = "";                        // 第二轮 string
		public m2: Map<string, number> | null = null;  // 第二轮 map
		public l2: number[] = [];                      // 第二轮 list
		public o2: [number, any] | null = null;        // 第二轮 oneof（与 o1 分支同名） [1=a, 2=b]
		public n3: number = 0;                         // 第三轮 int32
		public s3: string = "";                        // 第三轮 string
		public m3: Map<string, number> | null = null;  // 第三轮 map
		public l3: number[] = [];                      // 第三轮 list
		public o3: [number, any] | null = null;        // 第三轮 oneof [1=a, 2=b]
		public b1: Uint8Array = new Uint8Array();      // binary 第 1 组
		public b2: Uint8Array = new Uint8Array();      // binary 第 2 组
		public b3: Uint8Array = new Uint8Array();      // binary 第 3 组

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.n1);
			byteArray.write_string(this.s1);
			byteArray.write_map(this.m1, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_list(this.l1, (item) => byteArray.write_int32(item));
			if (!this.o1) {
				byteArray.write_uint8(0);
			} else {
				switch (this.o1[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.o1[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.o1[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_int32(this.n2);
			byteArray.write_string(this.s2);
			byteArray.write_map(this.m2, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_list(this.l2, (item) => byteArray.write_int32(item));
			if (!this.o2) {
				byteArray.write_uint8(0);
			} else {
				switch (this.o2[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.o2[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.o2[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_int32(this.n3);
			byteArray.write_string(this.s3);
			byteArray.write_map(this.m3, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_list(this.l3, (item) => byteArray.write_int32(item));
			if (!this.o3) {
				byteArray.write_uint8(0);
			} else {
				switch (this.o3[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.o3[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.o3[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_binary(this.b1);
			byteArray.write_binary(this.b2);
			byteArray.write_binary(this.b3);
	}

	public decode(byteArray: ByteArray): void {
			this.n1 = byteArray.read_int32();
			this.s1 = byteArray.read_string();
			this.m1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.l1 = byteArray.read_list(() => byteArray.read_int32());
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.o1 = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.o1 = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.o1 = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.n2 = byteArray.read_int32();
			this.s2 = byteArray.read_string();
			this.m2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.l2 = byteArray.read_list(() => byteArray.read_int32());
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.o2 = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.o2 = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.o2 = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.n3 = byteArray.read_int32();
			this.s3 = byteArray.read_string();
			this.m3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.l3 = byteArray.read_list(() => byteArray.read_int32());
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.o3 = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.o3 = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.o3 = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.b1 = byteArray.read_binary();
			this.b2 = byteArray.read_binary();
			this.b3 = byteArray.read_binary();
	}
}

/**
 * 相邻 oneof 中间夹标量，验证 OneofTag 与各分支临时变量在多个 oneof 之间不串
 */
export class tMultiOneof {
	public static readonly PROTO_ID = 49;
	public msgId: number = 49;
		public a: [number, any] | null = null;  // 1 号 oneof [1=x, 2=y]
		public g1: number = 0;                  // 分隔标量
		public b: [number, any] | null = null;  // 2 号 oneof，多一个 binary 分支 [1=x, 2=y, 3=z]
		public g2: number = 0;                  // 分隔标量
		public c: [number, any] | null = null;  // 3 号 oneof，含 record 分支 [1=x, 2=p]
		public g3: number = 0;                  // 分隔标量
		public d: [number, any] | null = null;  // 4 号 oneof，含 record 与列表分支 [1=l, 2=ids]
		public g4: number = 0;                  // 分隔标量
		public e: [number, any] | null = null;  // 5 号 oneof [1=s, 2=x]

	public encode(byteArray: ByteArray): void {
			if (!this.a) {
				byteArray.write_uint8(0);
			} else {
				switch (this.a[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.a[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.a[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_int32(this.g1);
			if (!this.b) {
				byteArray.write_uint8(0);
			} else {
				switch (this.b[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.b[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.b[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						byteArray.write_binary(this.b[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_int32(this.g2);
			if (!this.c) {
				byteArray.write_uint8(0);
			} else {
				switch (this.c[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.c[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						this.c[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_int32(this.g3);
			if (!this.d) {
				byteArray.write_uint8(0);
			} else {
				switch (this.d[0]) {
					case 1:
						byteArray.write_uint8(1);
						this.d[1].encode(byteArray);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_list(this.d[1], (item) => byteArray.write_int32(item));
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_int32(this.g4);
			if (!this.e) {
				byteArray.write_uint8(0);
			} else {
				switch (this.e[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_string(this.e[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_int32(this.e[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
	}

	public decode(byteArray: ByteArray): void {
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.a = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.a = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.a = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.g1 = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.b = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.b = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.b = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = byteArray.read_binary();
						this.b = [3, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.g2 = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.c = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.c = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = new phoneNumber();
						__ov.decode(byteArray);
						this.c = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.g3 = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.d = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = new comboLeaf();
						__ov.decode(byteArray);
						this.d = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_list(() => byteArray.read_int32());
						this.d = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.g4 = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.e = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.e = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.e = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
	}
}

/**
 * 全部留空时的编码，验证长度前缀写 0 而不是跳过
 */
export class tEmptyEdge {
	public static readonly PROTO_ID = 50;
	public msgId: number = 50;
		public empty_map: Map<string, number> | null = null;  // 空 map
		public empty_list: number[] = [];                     // 空 int32 列表
		public empty_strs: string[] = [];                     // 空字符串列表
		public empty_bin: Uint8Array = new Uint8Array();      // 空 binary
		public empty_str: string = "";                        // 空字符串
		public none: [number, any] | null = null;             // 未选中的 oneof [1=x, 2=y]
		public empty_phone: phoneNumber | null = null;        // 全默认值的 record
		public empty_leaf: comboLeaf | null = null;           // 全默认值的 record

	public encode(byteArray: ByteArray): void {
			byteArray.write_map(this.empty_map, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_list(this.empty_list, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.empty_strs, (item) => byteArray.write_string(item));
			byteArray.write_binary(this.empty_bin);
			byteArray.write_string(this.empty_str);
			if (!this.none) {
				byteArray.write_uint8(0);
			} else {
				switch (this.none[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.none[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.none[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			if (this.empty_phone) {
				byteArray.write_uint8(1);
				this.empty_phone.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.empty_leaf) {
				byteArray.write_uint8(1);
				this.empty_leaf.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
	}

	public decode(byteArray: ByteArray): void {
			this.empty_map = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.empty_list = byteArray.read_list(() => byteArray.read_int32());
			this.empty_strs = byteArray.read_list(() => byteArray.read_string());
			this.empty_bin = byteArray.read_binary();
			this.empty_str = byteArray.read_string();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.none = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.none = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.none = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			const hasempty_phone = byteArray.read_uint8() > 0;
			if (hasempty_phone) {
				this.empty_phone = new phoneNumber();
				this.empty_phone.decode(byteArray);
			} else {
				this.empty_phone = null;
			}
			const hasempty_leaf = byteArray.read_uint8() > 0;
			if (hasempty_leaf) {
				this.empty_leaf = new comboLeaf();
				this.empty_leaf.decode(byteArray);
			} else {
				this.empty_leaf = null;
			}
	}
}

/**
 * 三组同类型字段挨在一起，验证同名类型的临时变量按组递增
 */
export class tScalarRun {
	public static readonly PROTO_ID = 51;
	public msgId: number = 51;
		public a1: number = 0;                         // int32 第 1 组
		public a2: number = 0;                         // int32 第 2 组
		public a3: number = 0;                         // int32 第 3 组
		public b1: string = "";                        // string 第 1 组
		public b2: string = "";                        // string 第 2 组
		public b3: string = "";                        // string 第 3 组
		public c1: Map<string, number> | null = null;  // map 第 1 组
		public c2: Map<string, number> | null = null;  // map 第 2 组
		public c3: Map<string, number> | null = null;  // map 第 3 组

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.a1);
			byteArray.write_int32(this.a2);
			byteArray.write_int32(this.a3);
			byteArray.write_string(this.b1);
			byteArray.write_string(this.b2);
			byteArray.write_string(this.b3);
			byteArray.write_map(this.c1, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.c2, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.c3, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
	}

	public decode(byteArray: ByteArray): void {
			this.a1 = byteArray.read_int32();
			this.a2 = byteArray.read_int32();
			this.a3 = byteArray.read_int32();
			this.b1 = byteArray.read_string();
			this.b2 = byteArray.read_string();
			this.b3 = byteArray.read_string();
			this.c1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.c2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.c3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
	}
}

/**
 * --- [TEST-VAR] tRepeatAll - 必须放在本文件最后 ------------------------------
 * 同一个协议里每种类型至少出现 3 次（相邻 + 隔开），专门压生成代码的索引计数器：
 * Len1/Len2…、LeftBin3/4…、V1/V2…、MapBin…
 * 下面的分组注释就是这些字段的说明：每组都表示「同一类型重复 N 次」。
 */
export class tRepeatAll {
	public static readonly PROTO_ID = 52;
	public msgId: number = 52;
		public b1: boolean = false;
		public b2: boolean = false;
		public b3: boolean = false;
		public i32_1: number = 0;
		public i32_2: number = 0;
		public i32_3: number = 0;
		public gap_a: string = "";                  // 分隔字段
		public i32_4: number = 0;
		public i8_1: number = 0;
		public i8_2: number = 0;
		public u8_1: number = 0;
		public i8_3: number = 0;
		public u8_2: number = 0;
		public u8_3: number = 0;
		public i16_1: number = 0;
		public i16_2: number = 0;
		public i16_3: number = 0;
		public u16_1: number = 0;
		public gap_b: string = "";                  // 分隔字段
		public u16_2: number = 0;
		public u16_3: number = 0;
		public i32_5: number = 0;
		public i32_6: number = 0;
		public i32_7: number = 0;
		public u32_1: number = 0;
		public u32_2: number = 0;
		public u32_3: number = 0;
		public i64_1: bigint = 0n;
		public i64_2: bigint = 0n;
		public gap_c: string = "";                  // 分隔字段
		public i64_3: bigint = 0n;
		public u64_1: bigint = 0n;
		public u64_2: bigint = 0n;
		public u64_3: bigint = 0n;
		public inte_1: number = 0;
		public inte_2: number = 0;
		public inte_3: number = 0;
		public num_1: number = 0;
		public gap_d: string = "";                  // 分隔字段
		public num_2: number = 0;
		public num_3: number = 0;
		public flt_1: number = 0;
		public flt_2: number = 0;
		public flt_3: number = 0;
		public dbl_1: number = 0;
		public dbl_2: number = 0;
		public dbl_3: number = 0;
		public str_1: string = "";
		public str_2: string = "";
		public str_3: string = "";
		public gap_e: number = 0;                   // 分隔字段
		public str_4: string = "";
		public bin_1: Uint8Array = new Uint8Array();
		public bin_2: Uint8Array = new Uint8Array();
		public bin_3: Uint8Array = new Uint8Array();
		public uni_1: union | null = null;
		public uni_2: union | null = null;
		public uni_3: union | null = null;
		public li32_1: number[] = [];
		public li32_2: number[] = [];
		public li32_3: number[] = [];
		public lstr_1: string[] = [];
		public gap_f: number = 0;                   // 分隔字段
		public lstr_2: string[] = [];
		public lstr_3: string[] = [];
		public lbin_1: Uint8Array[] = [];
		public lbin_2: Uint8Array[] = [];
		public lbin_3: Uint8Array[] = [];
		public lbool_1: boolean[] = [];
		public lbool_2: boolean[] = [];
		public lbool_3: boolean[] = [];
		public lint_1: number[] = [];
		public lint_2: number[] = [];
		public lint_3: number[] = [];
		public lnum_1: number[] = [];
		public lnum_2: number[] = [];
		public lnum_3: number[] = [];
		public lph_1: phoneNumber[] = [];
		public lph_2: phoneNumber[] = [];
		public gap_g: string = "";                  // 分隔字段
		public lph_3: phoneNumber[] = [];
		public lleaf_1: comboLeaf[] = [];
		public lleaf_2: comboLeaf[] = [];
		public lleaf_3: comboLeaf[] = [];
		public ms_i_1: Map<string, number> | null = null;
		public ms_i_2: Map<string, number> | null = null;
		public ms_i_3: Map<string, number> | null = null;
		public mi_s_1: Map<number, string> | null = null;
		public gap_h: number = 0;                   // 分隔字段
		public mi_s_2: Map<number, string> | null = null;
		public mi_s_3: Map<number, string> | null = null;
		public ms_s_1: Map<string, string> | null = null;
		public ms_s_2: Map<string, string> | null = null;
		public ms_s_3: Map<string, string> | null = null;
		public mi_i_1: Map<number, number> | null = null;
		public mi_i_2: Map<number, number> | null = null;
		public mi_i_3: Map<number, number> | null = null;
		public ms_b_1: Map<string, Uint8Array> | null = null;
		public ms_b_2: Map<string, Uint8Array> | null = null;
		public ms_b_3: Map<string, Uint8Array> | null = null;
		public mi_b_1: Map<number, Uint8Array> | null = null;
		public mi_b_2: Map<number, Uint8Array> | null = null;
		public mi_b_3: Map<number, Uint8Array> | null = null;
		public ms_p_1: Map<string, phoneNumber> | null = null;
		public ms_p_2: Map<string, phoneNumber> | null = null;
		public ms_p_3: Map<string, phoneNumber> | null = null;
		public mi_l_1: Map<number, comboLeaf> | null = null;
		public mi_l_2: Map<number, comboLeaf> | null = null;
		public mi_l_3: Map<number, comboLeaf> | null = null;
		public pick1: [number, any] | null = null;  // 注释pick1 [1=gold, 2=coupon, 3=voucher]
		public gap_i: number = 0;                   // 分隔字段
		public pick2: [number, any] | null = null;  // 奖励二（与 pick1 分支名重复） [1=gold, 2=coupon, 3=phone]
		public gap_j: string = "";                  // 分隔字段
		public pick3: [number, any] | null = null;  // 奖励三 [1=gold, 2=leaf, 3=ids]
		public ph_1: phoneNumber | null = null;
		public ph_2: phoneNumber | null = null;
		public gap_k: string = "";                  // 分隔字段
		public ph_3: phoneNumber | null = null;
		public leaf_1: comboLeaf | null = null;
		public leaf_2: comboLeaf | null = null;
		public leaf_3: comboLeaf | null = null;
		public node_1: comboNode | null = null;
		public node_2: comboNode | null = null;
		public node_3: comboNode | null = null;
		public wrap_1: comboWrap | null = null;
		public wrap_2: comboWrap | null = null;
		public wrap_3: comboWrap | null = null;

	public encode(byteArray: ByteArray): void {
			byteArray.write_bool(this.b1);
			byteArray.write_bool(this.b2);
			byteArray.write_bool(this.b3);
			byteArray.write_int32(this.i32_1);
			byteArray.write_int32(this.i32_2);
			byteArray.write_int32(this.i32_3);
			byteArray.write_string(this.gap_a);
			byteArray.write_int32(this.i32_4);
			byteArray.write_int8(this.i8_1);
			byteArray.write_int8(this.i8_2);
			byteArray.write_uint8(this.u8_1);
			byteArray.write_int8(this.i8_3);
			byteArray.write_uint8(this.u8_2);
			byteArray.write_uint8(this.u8_3);
			byteArray.write_int16(this.i16_1);
			byteArray.write_int16(this.i16_2);
			byteArray.write_int16(this.i16_3);
			byteArray.write_uint16(this.u16_1);
			byteArray.write_string(this.gap_b);
			byteArray.write_uint16(this.u16_2);
			byteArray.write_uint16(this.u16_3);
			byteArray.write_int32(this.i32_5);
			byteArray.write_int32(this.i32_6);
			byteArray.write_int32(this.i32_7);
			byteArray.write_uint32(this.u32_1);
			byteArray.write_uint32(this.u32_2);
			byteArray.write_uint32(this.u32_3);
			byteArray.write_int64(this.i64_1);
			byteArray.write_int64(this.i64_2);
			byteArray.write_string(this.gap_c);
			byteArray.write_int64(this.i64_3);
			byteArray.write_uint64(this.u64_1);
			byteArray.write_uint64(this.u64_2);
			byteArray.write_uint64(this.u64_3);
			byteArray.write_integer(this.inte_1);
			byteArray.write_integer(this.inte_2);
			byteArray.write_integer(this.inte_3);
			byteArray.write_number(this.num_1);
			byteArray.write_string(this.gap_d);
			byteArray.write_number(this.num_2);
			byteArray.write_number(this.num_3);
			byteArray.write_float(this.flt_1);
			byteArray.write_float(this.flt_2);
			byteArray.write_float(this.flt_3);
			byteArray.write_double(this.dbl_1);
			byteArray.write_double(this.dbl_2);
			byteArray.write_double(this.dbl_3);
			byteArray.write_string(this.str_1);
			byteArray.write_string(this.str_2);
			byteArray.write_string(this.str_3);
			byteArray.write_int32(this.gap_e);
			byteArray.write_string(this.str_4);
			byteArray.write_binary(this.bin_1);
			byteArray.write_binary(this.bin_2);
			byteArray.write_binary(this.bin_3);
			if (this.uni_1) {
				byteArray.write_uint8(1);
				this.uni_1.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.uni_2) {
				byteArray.write_uint8(1);
				this.uni_2.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.uni_3) {
				byteArray.write_uint8(1);
				this.uni_3.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_list(this.li32_1, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.li32_2, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.li32_3, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.lstr_1, (item) => byteArray.write_string(item));
			byteArray.write_int32(this.gap_f);
			byteArray.write_list(this.lstr_2, (item) => byteArray.write_string(item));
			byteArray.write_list(this.lstr_3, (item) => byteArray.write_string(item));
			byteArray.write_list(this.lbin_1, (item) => byteArray.write_binary(item));
			byteArray.write_list(this.lbin_2, (item) => byteArray.write_binary(item));
			byteArray.write_list(this.lbin_3, (item) => byteArray.write_binary(item));
			byteArray.write_list(this.lbool_1, (item) => byteArray.write_bool(item));
			byteArray.write_list(this.lbool_2, (item) => byteArray.write_bool(item));
			byteArray.write_list(this.lbool_3, (item) => byteArray.write_bool(item));
			byteArray.write_list(this.lint_1, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.lint_2, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.lint_3, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.lnum_1, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lnum_2, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lnum_3, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lph_1, (item) => item.encode(byteArray));
			byteArray.write_list(this.lph_2, (item) => item.encode(byteArray));
			byteArray.write_string(this.gap_g);
			byteArray.write_list(this.lph_3, (item) => item.encode(byteArray));
			byteArray.write_list(this.lleaf_1, (item) => item.encode(byteArray));
			byteArray.write_list(this.lleaf_2, (item) => item.encode(byteArray));
			byteArray.write_list(this.lleaf_3, (item) => item.encode(byteArray));
			byteArray.write_map(this.ms_i_1, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.ms_i_2, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.ms_i_3, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.mi_s_1, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_int32(this.gap_h);
			byteArray.write_map(this.mi_s_2, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.mi_s_3, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.ms_s_1, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.ms_s_2, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.ms_s_3, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.mi_i_1, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.mi_i_2, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.mi_i_3, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.ms_b_1, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.ms_b_2, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.ms_b_3, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.mi_b_1, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.mi_b_2, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.mi_b_3, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_binary(v);
			});
			byteArray.write_map(this.ms_p_1, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.ms_p_2, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.ms_p_3, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.mi_l_1, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.mi_l_2, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				v.encode(byteArray);
			});
			byteArray.write_map(this.mi_l_3, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				v.encode(byteArray);
			});
			if (!this.pick1) {
				byteArray.write_uint8(0);
			} else {
				switch (this.pick1[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.pick1[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.pick1[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						byteArray.write_binary(this.pick1[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_int32(this.gap_i);
			if (!this.pick2) {
				byteArray.write_uint8(0);
			} else {
				switch (this.pick2[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.pick2[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.pick2[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						this.pick2[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_string(this.gap_j);
			if (!this.pick3) {
				byteArray.write_uint8(0);
			} else {
				switch (this.pick3[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.pick3[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						this.pick3[1].encode(byteArray);
						break;
					case 3:
						byteArray.write_uint8(3);
						byteArray.write_list(this.pick3[1], (item) => byteArray.write_int32(item));
						break;
					default: throw new Error('invalid oneof');
				}
			}
			if (this.ph_1) {
				byteArray.write_uint8(1);
				this.ph_1.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.ph_2) {
				byteArray.write_uint8(1);
				this.ph_2.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_string(this.gap_k);
			if (this.ph_3) {
				byteArray.write_uint8(1);
				this.ph_3.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.leaf_1) {
				byteArray.write_uint8(1);
				this.leaf_1.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.leaf_2) {
				byteArray.write_uint8(1);
				this.leaf_2.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.leaf_3) {
				byteArray.write_uint8(1);
				this.leaf_3.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.node_1) {
				byteArray.write_uint8(1);
				this.node_1.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.node_2) {
				byteArray.write_uint8(1);
				this.node_2.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.node_3) {
				byteArray.write_uint8(1);
				this.node_3.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.wrap_1) {
				byteArray.write_uint8(1);
				this.wrap_1.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.wrap_2) {
				byteArray.write_uint8(1);
				this.wrap_2.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			if (this.wrap_3) {
				byteArray.write_uint8(1);
				this.wrap_3.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
	}

	public decode(byteArray: ByteArray): void {
			this.b1 = byteArray.read_bool();
			this.b2 = byteArray.read_bool();
			this.b3 = byteArray.read_bool();
			this.i32_1 = byteArray.read_int32();
			this.i32_2 = byteArray.read_int32();
			this.i32_3 = byteArray.read_int32();
			this.gap_a = byteArray.read_string();
			this.i32_4 = byteArray.read_int32();
			this.i8_1 = byteArray.read_int8();
			this.i8_2 = byteArray.read_int8();
			this.u8_1 = byteArray.read_uint8();
			this.i8_3 = byteArray.read_int8();
			this.u8_2 = byteArray.read_uint8();
			this.u8_3 = byteArray.read_uint8();
			this.i16_1 = byteArray.read_int16();
			this.i16_2 = byteArray.read_int16();
			this.i16_3 = byteArray.read_int16();
			this.u16_1 = byteArray.read_uint16();
			this.gap_b = byteArray.read_string();
			this.u16_2 = byteArray.read_uint16();
			this.u16_3 = byteArray.read_uint16();
			this.i32_5 = byteArray.read_int32();
			this.i32_6 = byteArray.read_int32();
			this.i32_7 = byteArray.read_int32();
			this.u32_1 = byteArray.read_uint32();
			this.u32_2 = byteArray.read_uint32();
			this.u32_3 = byteArray.read_uint32();
			this.i64_1 = byteArray.read_int64();
			this.i64_2 = byteArray.read_int64();
			this.gap_c = byteArray.read_string();
			this.i64_3 = byteArray.read_int64();
			this.u64_1 = byteArray.read_uint64();
			this.u64_2 = byteArray.read_uint64();
			this.u64_3 = byteArray.read_uint64();
			this.inte_1 = byteArray.read_integer();
			this.inte_2 = byteArray.read_integer();
			this.inte_3 = byteArray.read_integer();
			this.num_1 = byteArray.read_number();
			this.gap_d = byteArray.read_string();
			this.num_2 = byteArray.read_number();
			this.num_3 = byteArray.read_number();
			this.flt_1 = byteArray.read_float();
			this.flt_2 = byteArray.read_float();
			this.flt_3 = byteArray.read_float();
			this.dbl_1 = byteArray.read_double();
			this.dbl_2 = byteArray.read_double();
			this.dbl_3 = byteArray.read_double();
			this.str_1 = byteArray.read_string();
			this.str_2 = byteArray.read_string();
			this.str_3 = byteArray.read_string();
			this.gap_e = byteArray.read_int32();
			this.str_4 = byteArray.read_string();
			this.bin_1 = byteArray.read_binary();
			this.bin_2 = byteArray.read_binary();
			this.bin_3 = byteArray.read_binary();
			const hasuni_1 = byteArray.read_uint8() > 0;
			if (hasuni_1) {
				this.uni_1 = new union();
				this.uni_1.decode(byteArray);
			} else {
				this.uni_1 = null;
			}
			const hasuni_2 = byteArray.read_uint8() > 0;
			if (hasuni_2) {
				this.uni_2 = new union();
				this.uni_2.decode(byteArray);
			} else {
				this.uni_2 = null;
			}
			const hasuni_3 = byteArray.read_uint8() > 0;
			if (hasuni_3) {
				this.uni_3 = new union();
				this.uni_3.decode(byteArray);
			} else {
				this.uni_3 = null;
			}
			this.li32_1 = byteArray.read_list(() => byteArray.read_int32());
			this.li32_2 = byteArray.read_list(() => byteArray.read_int32());
			this.li32_3 = byteArray.read_list(() => byteArray.read_int32());
			this.lstr_1 = byteArray.read_list(() => byteArray.read_string());
			this.gap_f = byteArray.read_int32();
			this.lstr_2 = byteArray.read_list(() => byteArray.read_string());
			this.lstr_3 = byteArray.read_list(() => byteArray.read_string());
			this.lbin_1 = byteArray.read_list(() => byteArray.read_binary());
			this.lbin_2 = byteArray.read_list(() => byteArray.read_binary());
			this.lbin_3 = byteArray.read_list(() => byteArray.read_binary());
			this.lbool_1 = byteArray.read_list(() => byteArray.read_bool());
			this.lbool_2 = byteArray.read_list(() => byteArray.read_bool());
			this.lbool_3 = byteArray.read_list(() => byteArray.read_bool());
			this.lint_1 = byteArray.read_list(() => byteArray.read_integer());
			this.lint_2 = byteArray.read_list(() => byteArray.read_integer());
			this.lint_3 = byteArray.read_list(() => byteArray.read_integer());
			this.lnum_1 = byteArray.read_list(() => byteArray.read_number());
			this.lnum_2 = byteArray.read_list(() => byteArray.read_number());
			this.lnum_3 = byteArray.read_list(() => byteArray.read_number());
			this.lph_1 = byteArray.read_list(() => {
				const item = new phoneNumber();
				item.decode(byteArray);
				return item;
			});
			this.lph_2 = byteArray.read_list(() => {
				const item = new phoneNumber();
				item.decode(byteArray);
				return item;
			});
			this.gap_g = byteArray.read_string();
			this.lph_3 = byteArray.read_list(() => {
				const item = new phoneNumber();
				item.decode(byteArray);
				return item;
			});
			this.lleaf_1 = byteArray.read_list(() => {
				const item = new comboLeaf();
				item.decode(byteArray);
				return item;
			});
			this.lleaf_2 = byteArray.read_list(() => {
				const item = new comboLeaf();
				item.decode(byteArray);
				return item;
			});
			this.lleaf_3 = byteArray.read_list(() => {
				const item = new comboLeaf();
				item.decode(byteArray);
				return item;
			});
			this.ms_i_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.ms_i_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.ms_i_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.mi_s_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.gap_h = byteArray.read_int32();
			this.mi_s_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.mi_s_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.ms_s_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.ms_s_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.ms_s_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
				return __v;
			});
			this.mi_i_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.mi_i_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.mi_i_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_int32();
				return __v;
			});
			this.ms_b_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.ms_b_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.ms_b_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.mi_b_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.mi_b_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.mi_b_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_binary();
				return __v;
			});
			this.ms_p_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new phoneNumber();
				__v.decode(byteArray);
				return __v;
			});
			this.ms_p_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new phoneNumber();
				__v.decode(byteArray);
				return __v;
			});
			this.ms_p_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = new phoneNumber();
				__v.decode(byteArray);
				return __v;
			});
			this.mi_l_1 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = new comboLeaf();
				__v.decode(byteArray);
				return __v;
			});
			this.mi_l_2 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = new comboLeaf();
				__v.decode(byteArray);
				return __v;
			});
			this.mi_l_3 = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = new comboLeaf();
				__v.decode(byteArray);
				return __v;
			});
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.pick1 = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.pick1 = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.pick1 = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = byteArray.read_binary();
						this.pick1 = [3, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.gap_i = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.pick2 = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.pick2 = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.pick2 = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = new phoneNumber();
						__ov.decode(byteArray);
						this.pick2 = [3, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.gap_j = byteArray.read_string();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.pick3 = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.pick3 = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = new comboLeaf();
						__ov.decode(byteArray);
						this.pick3 = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = byteArray.read_list(() => byteArray.read_int32());
						this.pick3 = [3, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			const hasph_1 = byteArray.read_uint8() > 0;
			if (hasph_1) {
				this.ph_1 = new phoneNumber();
				this.ph_1.decode(byteArray);
			} else {
				this.ph_1 = null;
			}
			const hasph_2 = byteArray.read_uint8() > 0;
			if (hasph_2) {
				this.ph_2 = new phoneNumber();
				this.ph_2.decode(byteArray);
			} else {
				this.ph_2 = null;
			}
			this.gap_k = byteArray.read_string();
			const hasph_3 = byteArray.read_uint8() > 0;
			if (hasph_3) {
				this.ph_3 = new phoneNumber();
				this.ph_3.decode(byteArray);
			} else {
				this.ph_3 = null;
			}
			const hasleaf_1 = byteArray.read_uint8() > 0;
			if (hasleaf_1) {
				this.leaf_1 = new comboLeaf();
				this.leaf_1.decode(byteArray);
			} else {
				this.leaf_1 = null;
			}
			const hasleaf_2 = byteArray.read_uint8() > 0;
			if (hasleaf_2) {
				this.leaf_2 = new comboLeaf();
				this.leaf_2.decode(byteArray);
			} else {
				this.leaf_2 = null;
			}
			const hasleaf_3 = byteArray.read_uint8() > 0;
			if (hasleaf_3) {
				this.leaf_3 = new comboLeaf();
				this.leaf_3.decode(byteArray);
			} else {
				this.leaf_3 = null;
			}
			const hasnode_1 = byteArray.read_uint8() > 0;
			if (hasnode_1) {
				this.node_1 = new comboNode();
				this.node_1.decode(byteArray);
			} else {
				this.node_1 = null;
			}
			const hasnode_2 = byteArray.read_uint8() > 0;
			if (hasnode_2) {
				this.node_2 = new comboNode();
				this.node_2.decode(byteArray);
			} else {
				this.node_2 = null;
			}
			const hasnode_3 = byteArray.read_uint8() > 0;
			if (hasnode_3) {
				this.node_3 = new comboNode();
				this.node_3.decode(byteArray);
			} else {
				this.node_3 = null;
			}
			const haswrap_1 = byteArray.read_uint8() > 0;
			if (haswrap_1) {
				this.wrap_1 = new comboWrap();
				this.wrap_1.decode(byteArray);
			} else {
				this.wrap_1 = null;
			}
			const haswrap_2 = byteArray.read_uint8() > 0;
			if (haswrap_2) {
				this.wrap_2 = new comboWrap();
				this.wrap_2.decode(byteArray);
			} else {
				this.wrap_2 = null;
			}
			const haswrap_3 = byteArray.read_uint8() > 0;
			if (haswrap_3) {
				this.wrap_3 = new comboWrap();
				this.wrap_3.decode(byteArray);
			} else {
				this.wrap_3 = null;
			}
	}
}

export const MESSAGES: Record<number, new () => ProtoMessage> = {
	41: comboLeaf,
	42: comboNode,
	43: comboWrap,
	44: tMapMatrix,
	45: tListMatrix,
	46: tOneofMatrix,
	47: tNestDeep,
	48: tInterleave,
	49: tMultiOneof,
	50: tEmptyEdge,
	51: tScalarRun,
	52: tRepeatAll,
};
