// genProto 自动生成, 请勿手动修改 | 内容指纹 395b7aa5
// 模块 0_test -> pbTest：本文件由 genProto 按 mpdf 模块拆分生成
import type { ByteArray, ProtoMessage } from "./protoMsg.ts";

/**
 * 测试协议 注释可以用 %% 也可以用 //
 */
export class test {
	public static readonly PROTO_ID = 1;
	public msgId: number = 1;
		public aa: string = "";  // 唯一字段：验证只有一个成员的最小协议

	public encode(byteArray: ByteArray): void {
			byteArray.write_string(this.aa);
	}

	public decode(byteArray: ByteArray): void {
			this.aa = byteArray.read_string();
	}
}

/**
 * phoneNumber info
 * 被 person / tmap / toneof 反复引用的叶子记录，是「嵌套 record」的最小样例
 */
export class phoneNumber {
	public static readonly PROTO_ID = 2;
	public msgId: number = 2;
		public number: test | null = null;  // 电话号码
		public type: number = 0;            // 类型

	public encode(byteArray: ByteArray): void {
			if (this.number) {
				byteArray.write_uint8(1);
				this.number.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_int32(this.type);
	}

	public decode(byteArray: ByteArray): void {
			const hasnumber = byteArray.read_uint8() > 0;
			if (hasnumber) {
				this.number = new test();
				this.number.decode(byteArray);
			} else {
				this.number = null;
			}
			this.type = byteArray.read_int32();
	}
}

/**
 * person info
 * 注释 tttttt33 辅导费
 * 1111 tttttt33 辅导费
 */
export class person {
	public static readonly PROTO_ID = 3;
	public msgId: number = 3;
		public name: string = "";          // 名字
		public id: number = 0;             // 错误码 其他注释辅导费
		public email: string = "";         // fdfd tttttt33 辅导费
		public phone: phoneNumber[] = [];  // list of phoneNumber

	public encode(byteArray: ByteArray): void {
			byteArray.write_string(this.name);
			byteArray.write_int32(this.id);
			byteArray.write_string(this.email);
			byteArray.write_list(this.phone, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			this.name = byteArray.read_string();
			this.id = byteArray.read_int32();
			this.email = byteArray.read_string();
			this.phone = byteArray.read_list(() => {
				const item = new phoneNumber();
				item.decode(byteArray);
				return item;
			});
	}
}

/**
 * addressBook info
 * 两个 list[person]：验证 record 列表，以及同类型多列表不串值
 */
export class addressBook {
	public static readonly PROTO_ID = 4;
	public msgId: number = 4;
		public person: person[] = [];  // 人员列表
		public other: person[] = [];   // 第二个人员列表（内容与上一字段独立）

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.person, (item) => item.encode(byteArray));
			byteArray.write_list(this.other, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			this.person = byteArray.read_list(() => {
				const item = new person();
				item.decode(byteArray);
				return item;
			});
			this.other = byteArray.read_list(() => {
				const item = new person();
				item.decode(byteArray);
				return item;
			});
	}
}

/**
 * 被 allType / tlistunion 复用的普通记录，字段故意做成「一复杂一简单」
 */
export class union {
	public static readonly PROTO_ID = 5;
	public msgId: number = 5;
		public test: string = "";  // 字符串载荷
		public type: number = 0;   // 类型标记，配合 test 判断载荷怎么解释

	public encode(byteArray: ByteArray): void {
			byteArray.write_string(this.test);
			byteArray.write_int32(this.type);
	}

	public decode(byteArray: ByteArray): void {
			this.test = byteArray.read_string();
			this.type = byteArray.read_int32();
	}
}

/**
 * 布尔标量
 */
export class tbool {
	public static readonly PROTO_ID = 6;
	public msgId: number = 6;
		public flag: boolean = false;  // 真 / 假

	public encode(byteArray: ByteArray): void {
			byteArray.write_bool(this.flag);
	}

	public decode(byteArray: ByteArray): void {
			this.flag = byteArray.read_bool();
	}
}

/**
 * int8（有符号 1 字节）
 */
export class tint8 {
	public static readonly PROTO_ID = 7;
	public msgId: number = 7;
		public int1: number = 0;  // int8 值1
		public int2: number = 0;  // int8 值2（验证同类型多字段互不影响）

	public encode(byteArray: ByteArray): void {
			byteArray.write_int8(this.int1);
			byteArray.write_int8(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_int8();
			this.int2 = byteArray.read_int8();
	}
}

/**
 * uint8（无符号 1 字节）
 */
export class tuint8 {
	public static readonly PROTO_ID = 8;
	public msgId: number = 8;
		public int1: number = 0;  // uint8 值1
		public int2: number = 0;  // uint8 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_uint8(this.int1);
			byteArray.write_uint8(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_uint8();
			this.int2 = byteArray.read_uint8();
	}
}

/**
 * int16（有符号 2 字节，大端）
 */
export class tint16 {
	public static readonly PROTO_ID = 9;
	public msgId: number = 9;
		public int1: number = 0;  // int16 值1
		public int2: number = 0;  // int16 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_int16(this.int1);
			byteArray.write_int16(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_int16();
			this.int2 = byteArray.read_int16();
	}
}

/**
 * uint16（无符号 2 字节，大端）
 */
export class tuint16 {
	public static readonly PROTO_ID = 10;
	public msgId: number = 10;
		public int1: number = 0;  // uint16 值1
		public int2: number = 0;  // uint16 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_uint16(this.int1);
			byteArray.write_uint16(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_uint16();
			this.int2 = byteArray.read_uint16();
	}
}

/**
 * int32 ×10：连续同类型字段，验证临时变量按字段递增而不是复用
 */
export class tint32 {
	public static readonly PROTO_ID = 11;
	public msgId: number = 11;
		public int1: number = 0;   // int32 值1
		public int2: number = 0;   // int32 值2
		public int3: number = 0;   // int32 值3
		public int4: number = 0;   // int32 值4
		public int5: number = 0;   // int32 值5
		public int6: number = 0;   // int32 值6
		public int7: number = 0;   // int32 值7
		public int8: number = 0;   // int32 值8
		public int9: number = 0;   // int32 值9
		public int10: number = 0;  // int32 值10

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.int1);
			byteArray.write_int32(this.int2);
			byteArray.write_int32(this.int3);
			byteArray.write_int32(this.int4);
			byteArray.write_int32(this.int5);
			byteArray.write_int32(this.int6);
			byteArray.write_int32(this.int7);
			byteArray.write_int32(this.int8);
			byteArray.write_int32(this.int9);
			byteArray.write_int32(this.int10);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_int32();
			this.int2 = byteArray.read_int32();
			this.int3 = byteArray.read_int32();
			this.int4 = byteArray.read_int32();
			this.int5 = byteArray.read_int32();
			this.int6 = byteArray.read_int32();
			this.int7 = byteArray.read_int32();
			this.int8 = byteArray.read_int32();
			this.int9 = byteArray.read_int32();
			this.int10 = byteArray.read_int32();
	}
}

/**
 * uint32（无符号 4 字节）
 */
export class tuint32 {
	public static readonly PROTO_ID = 12;
	public msgId: number = 12;
		public int1: number = 0;  // uint32 值1
		public int2: number = 0;  // uint32 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_uint32(this.int1);
			byteArray.write_uint32(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_uint32();
			this.int2 = byteArray.read_uint32();
	}
}

/**
 * int64（有符号 8 字节）
 */
export class tint64 {
	public static readonly PROTO_ID = 13;
	public msgId: number = 13;
		public int1: bigint = 0n;  // int64 值1
		public int2: bigint = 0n;  // int64 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_int64(this.int1);
			byteArray.write_int64(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_int64();
			this.int2 = byteArray.read_int64();
	}
}

/**
 * uint64（无符号 8 字节）
 */
export class tuint64 {
	public static readonly PROTO_ID = 14;
	public msgId: number = 14;
		public int1: bigint = 0n;  // uint64 值1
		public int2: bigint = 0n;  // uint64 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_uint64(this.int1);
			byteArray.write_uint64(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_uint64();
			this.int2 = byteArray.read_uint64();
	}
}

/**
 * integer ×8：变长整数（zigzag），和大端定宽的 intN 是两套编码
 */
export class tinteger {
	public static readonly PROTO_ID = 15;
	public msgId: number = 15;
		public int1: number = 0;  // 变长整数 值1
		public int2: number = 0;  // 变长整数 值2
		public int3: number = 0;  // 变长整数 值3
		public int4: number = 0;  // 变长整数 值4
		public int5: number = 0;  // 变长整数 值5
		public int6: number = 0;  // 变长整数 值6
		public int7: number = 0;  // 变长整数 值7
		public int8: number = 0;  // 变长整数 值8

	public encode(byteArray: ByteArray): void {
			byteArray.write_integer(this.int1);
			byteArray.write_integer(this.int2);
			byteArray.write_integer(this.int3);
			byteArray.write_integer(this.int4);
			byteArray.write_integer(this.int5);
			byteArray.write_integer(this.int6);
			byteArray.write_integer(this.int7);
			byteArray.write_integer(this.int8);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_integer();
			this.int2 = byteArray.read_integer();
			this.int3 = byteArray.read_integer();
			this.int4 = byteArray.read_integer();
			this.int5 = byteArray.read_integer();
			this.int6 = byteArray.read_integer();
			this.int7 = byteArray.read_integer();
			this.int8 = byteArray.read_integer();
	}
}

/**
 * number ×10：数值类型，整数/浮点自适应，和 integer 的区别在浮点也能装
 */
export class tnumber {
	public static readonly PROTO_ID = 16;
	public msgId: number = 16;
		public int1: number = 0;    // number 值1
		public int2: number = 0;    // number 值2
		public int3: number = 0;    // number 值3
		public int4: number = 0;    // number 值4
		public int5: number = 0;    // number 值5
		public int6: number = 0;    // number 值6
		public int7: number = 0;    // number 值7
		public int8: number = 0;    // number 值8
		public float1: number = 0;  // number 里存的浮点值1
		public float2: number = 0;  // number 里存的浮点值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_number(this.int1);
			byteArray.write_number(this.int2);
			byteArray.write_number(this.int3);
			byteArray.write_number(this.int4);
			byteArray.write_number(this.int5);
			byteArray.write_number(this.int6);
			byteArray.write_number(this.int7);
			byteArray.write_number(this.int8);
			byteArray.write_number(this.float1);
			byteArray.write_number(this.float2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_number();
			this.int2 = byteArray.read_number();
			this.int3 = byteArray.read_number();
			this.int4 = byteArray.read_number();
			this.int5 = byteArray.read_number();
			this.int6 = byteArray.read_number();
			this.int7 = byteArray.read_number();
			this.int8 = byteArray.read_number();
			this.float1 = byteArray.read_number();
			this.float2 = byteArray.read_number();
	}
}

/**
 * float（4 字节单精度）
 */
export class tfloat {
	public static readonly PROTO_ID = 17;
	public msgId: number = 17;
		public int1: number = 0;  // 单精度 值1
		public int2: number = 0;  // 单精度 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_float(this.int1);
			byteArray.write_float(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_float();
			this.int2 = byteArray.read_float();
	}
}

/**
 * double（8 字节双精度）
 */
export class tdouble {
	public static readonly PROTO_ID = 18;
	public msgId: number = 18;
		public int1: number = 0;  // 双精度 值1
		public int2: number = 0;  // 双精度 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_double(this.int1);
			byteArray.write_double(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_double();
			this.int2 = byteArray.read_double();
	}
}

/**
 * string：2 字节长度前缀 + UTF-8 字节，空串和非空都要能往返
 */
export class tstring {
	public static readonly PROTO_ID = 19;
	public msgId: number = 19;
		public int1: string = "";  // 字符串 值1
		public int2: string = "";  // 字符串 值2

	public encode(byteArray: ByteArray): void {
			byteArray.write_string(this.int1);
			byteArray.write_string(this.int2);
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_string();
			this.int2 = byteArray.read_string();
	}
}

/**
 * list[bool]
 */
export class tlistbool {
	public static readonly PROTO_ID = 20;
	public msgId: number = 20;
		public int1: boolean[] = [];  // 布尔列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_bool(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_bool());
	}
}

/**
 * list[int8]
 */
export class tlistint8 {
	public static readonly PROTO_ID = 21;
	public msgId: number = 21;
		public int1: number[] = [];  // int8 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_int8(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_int8());
	}
}

/**
 * list[uint8]
 */
export class tlistuint8 {
	public static readonly PROTO_ID = 22;
	public msgId: number = 22;
		public int1: number[] = [];  // uint8 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_uint8(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_uint8());
	}
}

/**
 * list[int16]
 */
export class tlistint16 {
	public static readonly PROTO_ID = 23;
	public msgId: number = 23;
		public int1: number[] = [];  // int16 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_int16(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_int16());
	}
}

/**
 * list[uint16]
 */
export class tlistuint16 {
	public static readonly PROTO_ID = 24;
	public msgId: number = 24;
		public int1: number[] = [];  // uint16 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_uint16(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_uint16());
	}
}

/**
 * list[int32]
 */
export class tlistint32 {
	public static readonly PROTO_ID = 25;
	public msgId: number = 25;
		public int1: number[] = [];  // int32 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_int32(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_int32());
	}
}

/**
 * list[uint32]
 */
export class tlistuint32 {
	public static readonly PROTO_ID = 26;
	public msgId: number = 26;
		public int1: number[] = [];  // uint32 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_uint32(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_uint32());
	}
}

/**
 * list[int64]
 */
export class tlistint64 {
	public static readonly PROTO_ID = 27;
	public msgId: number = 27;
		public int1: bigint[] = [];  // int64 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_int64(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_int64());
	}
}

/**
 * list[uint64]
 */
export class tlistuint64 {
	public static readonly PROTO_ID = 28;
	public msgId: number = 28;
		public int1: bigint[] = [];  // uint64 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_uint64(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_uint64());
	}
}

/**
 * list[integer]
 */
export class tlistinteger {
	public static readonly PROTO_ID = 29;
	public msgId: number = 29;
		public int1: number[] = [];  // 变长整数列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_integer(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_integer());
	}
}

/**
 * list[number]
 */
export class tlistnumber {
	public static readonly PROTO_ID = 30;
	public msgId: number = 30;
		public int1: number[] = [];  // number 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_number(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_number());
	}
}

/**
 * list[float]
 */
export class tlistfloat {
	public static readonly PROTO_ID = 31;
	public msgId: number = 31;
		public int1: number[] = [];  // 单精度列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_float(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_float());
	}
}

/**
 * list[double]
 */
export class tlistdouble {
	public static readonly PROTO_ID = 32;
	public msgId: number = 32;
		public int1: number[] = [];  // 双精度列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_double(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_double());
	}
}

/**
 * list[string]
 */
export class tliststring {
	public static readonly PROTO_ID = 33;
	public msgId: number = 33;
		public int1: string[] = [];  // 字符串列表（含空串）

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => byteArray.write_string(item));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => byteArray.read_string());
	}
}

/**
 * list[union]：元素是 record，验证列表嵌套记录
 */
export class tlistunion {
	public static readonly PROTO_ID = 34;
	public msgId: number = 34;
		public int1: union[] = [];  // union 记录列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_list(this.int1, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			this.int1 = byteArray.read_list(() => {
				const item = new union();
				item.decode(byteArray);
				return item;
			});
	}
}

/**
 * 测试所有类型数据
 * 56 个字段一次覆盖全部标量与列表类型，主要防「某个类型少写/多写导致后面整体错位」
 */
export class allType {
	public static readonly PROTO_ID = 35;
	public msgId: number = 35;
		public flag: boolean = false;      // 标量 布尔
		public v8: number = 0;             // 标量 有符号 8 位
		public uv8: number = 0;            // 标量 无符号 8 位
		public v16: number = 0;            // 标量 有符号 16 位
		public uv16: number = 0;           // 标量 无符号 16 位
		public v32: number = 0;            // 标量 有符号 32 位
		public uv32: number = 0;           // 标量 无符号 32 位
		public v64: bigint = 0n;           // 标量 有符号 64 位
		public uv64: bigint = 0n;          // 标量 无符号 64 位
		public inte8: number = 0;          // 变长整数，值域同 int8
		public uinte8: number = 0;         // 变长整数，值域同 uint8
		public inte16: number = 0;         // 变长整数，值域同 int16
		public uinte16: number = 0;        // 变长整数，值域同 uint16
		public inte32: number = 0;         // 变长整数，值域同 int32
		public uinte32: number = 0;        // 变长整数，值域同 uint32
		public inte64: number = 0;         // 变长整数，值域同 int64
		public uinte64: number = 0;        // 变长整数，值域同 uint64
		public num8: number = 0;           // 数值，整数形态，值域同 int8
		public unum8: number = 0;          // 数值，整数形态，值域同 uint8
		public num16: number = 0;          // 数值，整数形态，值域同 int16
		public unum16: number = 0;         // 数值，整数形态，值域同 uint16
		public num32: number = 0;          // 数值，整数形态，值域同 int32
		public unum32: number = 0;         // 数值，整数形态，值域同 uint32
		public num64: number = 0;          // 数值，整数形态，值域同 int64
		public unum64: number = 0;         // 数值，整数形态，值域同 uint64
		public numfloat: number = 0;       // 数值，浮点形态
		public numdouble: number = 0;      // 数值，双精度浮点形态
		public f32: number = 0;            // 标量 单精度
		public f64: number = 0;            // 标量 双精度
		public string1: string = "";       // 英文
		public string2: string = "";       // 汉字
		public uval: union | null = null;  // 嵌套 record
		public lbool: boolean[] = [];      // bool 列表
		public lint8: number[] = [];       // int8 列表
		public luint8: number[] = [];      // uint8 列表
		public lint16: number[] = [];      // int16 列表
		public luint16: number[] = [];     // uint16 列表
		public lint32: number[] = [];      // int32 列表
		public luint32: number[] = [];     // uint32 列表
		public lint64: bigint[] = [];      // int64 列表
		public luint64: bigint[] = [];     // uint64 列表
		public linte8: number[] = [];      // 变长整数列表，值域同 int8
		public linte16: number[] = [];     // 变长整数列表，值域同 int16
		public linte32: number[] = [];     // 变长整数列表，值域同 int32
		public linte64: number[] = [];     // 变长整数列表，值域同 int64
		public lnum8: number[] = [];       // 数值列表，整数形态，值域同 int8
		public lnum16: number[] = [];      // 数值列表，整数形态，值域同 int16
		public lnum32: number[] = [];      // 数值列表，整数形态，值域同 int32
		public lnum64: number[] = [];      // 数值列表，整数形态，值域同 int64
		public lnfloat32: number[] = [];   // 数值列表，浮点形态（单精度量级）
		public lnfloat64: number[] = [];   // 数值列表，浮点形态（双精度量级）
		public lfloat: number[] = [];      // 单精度列表
		public ldouble: number[] = [];     // 双精度列表
		public lstring: string[] = [];     // 字符串列表
		public lunion: union[] = [];       // record 列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_bool(this.flag);
			byteArray.write_int8(this.v8);
			byteArray.write_uint8(this.uv8);
			byteArray.write_int16(this.v16);
			byteArray.write_uint16(this.uv16);
			byteArray.write_int32(this.v32);
			byteArray.write_uint32(this.uv32);
			byteArray.write_int64(this.v64);
			byteArray.write_uint64(this.uv64);
			byteArray.write_integer(this.inte8);
			byteArray.write_integer(this.uinte8);
			byteArray.write_integer(this.inte16);
			byteArray.write_integer(this.uinte16);
			byteArray.write_integer(this.inte32);
			byteArray.write_integer(this.uinte32);
			byteArray.write_integer(this.inte64);
			byteArray.write_integer(this.uinte64);
			byteArray.write_number(this.num8);
			byteArray.write_number(this.unum8);
			byteArray.write_number(this.num16);
			byteArray.write_number(this.unum16);
			byteArray.write_number(this.num32);
			byteArray.write_number(this.unum32);
			byteArray.write_number(this.num64);
			byteArray.write_number(this.unum64);
			byteArray.write_number(this.numfloat);
			byteArray.write_number(this.numdouble);
			byteArray.write_float(this.f32);
			byteArray.write_double(this.f64);
			byteArray.write_string(this.string1);
			byteArray.write_string(this.string2);
			if (this.uval) {
				byteArray.write_uint8(1);
				this.uval.encode(byteArray);
			} else {
				byteArray.write_uint8(0);
			}
			byteArray.write_list(this.lbool, (item) => byteArray.write_bool(item));
			byteArray.write_list(this.lint8, (item) => byteArray.write_int8(item));
			byteArray.write_list(this.luint8, (item) => byteArray.write_uint8(item));
			byteArray.write_list(this.lint16, (item) => byteArray.write_int16(item));
			byteArray.write_list(this.luint16, (item) => byteArray.write_uint16(item));
			byteArray.write_list(this.lint32, (item) => byteArray.write_int32(item));
			byteArray.write_list(this.luint32, (item) => byteArray.write_uint32(item));
			byteArray.write_list(this.lint64, (item) => byteArray.write_int64(item));
			byteArray.write_list(this.luint64, (item) => byteArray.write_uint64(item));
			byteArray.write_list(this.linte8, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.linte16, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.linte32, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.linte64, (item) => byteArray.write_integer(item));
			byteArray.write_list(this.lnum8, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lnum16, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lnum32, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lnum64, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lnfloat32, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lnfloat64, (item) => byteArray.write_number(item));
			byteArray.write_list(this.lfloat, (item) => byteArray.write_float(item));
			byteArray.write_list(this.ldouble, (item) => byteArray.write_double(item));
			byteArray.write_list(this.lstring, (item) => byteArray.write_string(item));
			byteArray.write_list(this.lunion, (item) => item.encode(byteArray));
	}

	public decode(byteArray: ByteArray): void {
			this.flag = byteArray.read_bool();
			this.v8 = byteArray.read_int8();
			this.uv8 = byteArray.read_uint8();
			this.v16 = byteArray.read_int16();
			this.uv16 = byteArray.read_uint16();
			this.v32 = byteArray.read_int32();
			this.uv32 = byteArray.read_uint32();
			this.v64 = byteArray.read_int64();
			this.uv64 = byteArray.read_uint64();
			this.inte8 = byteArray.read_integer();
			this.uinte8 = byteArray.read_integer();
			this.inte16 = byteArray.read_integer();
			this.uinte16 = byteArray.read_integer();
			this.inte32 = byteArray.read_integer();
			this.uinte32 = byteArray.read_integer();
			this.inte64 = byteArray.read_integer();
			this.uinte64 = byteArray.read_integer();
			this.num8 = byteArray.read_number();
			this.unum8 = byteArray.read_number();
			this.num16 = byteArray.read_number();
			this.unum16 = byteArray.read_number();
			this.num32 = byteArray.read_number();
			this.unum32 = byteArray.read_number();
			this.num64 = byteArray.read_number();
			this.unum64 = byteArray.read_number();
			this.numfloat = byteArray.read_number();
			this.numdouble = byteArray.read_number();
			this.f32 = byteArray.read_float();
			this.f64 = byteArray.read_double();
			this.string1 = byteArray.read_string();
			this.string2 = byteArray.read_string();
			const hasuval = byteArray.read_uint8() > 0;
			if (hasuval) {
				this.uval = new union();
				this.uval.decode(byteArray);
			} else {
				this.uval = null;
			}
			this.lbool = byteArray.read_list(() => byteArray.read_bool());
			this.lint8 = byteArray.read_list(() => byteArray.read_int8());
			this.luint8 = byteArray.read_list(() => byteArray.read_uint8());
			this.lint16 = byteArray.read_list(() => byteArray.read_int16());
			this.luint16 = byteArray.read_list(() => byteArray.read_uint16());
			this.lint32 = byteArray.read_list(() => byteArray.read_int32());
			this.luint32 = byteArray.read_list(() => byteArray.read_uint32());
			this.lint64 = byteArray.read_list(() => byteArray.read_int64());
			this.luint64 = byteArray.read_list(() => byteArray.read_uint64());
			this.linte8 = byteArray.read_list(() => byteArray.read_integer());
			this.linte16 = byteArray.read_list(() => byteArray.read_integer());
			this.linte32 = byteArray.read_list(() => byteArray.read_integer());
			this.linte64 = byteArray.read_list(() => byteArray.read_integer());
			this.lnum8 = byteArray.read_list(() => byteArray.read_number());
			this.lnum16 = byteArray.read_list(() => byteArray.read_number());
			this.lnum32 = byteArray.read_list(() => byteArray.read_number());
			this.lnum64 = byteArray.read_list(() => byteArray.read_number());
			this.lnfloat32 = byteArray.read_list(() => byteArray.read_number());
			this.lnfloat64 = byteArray.read_list(() => byteArray.read_number());
			this.lfloat = byteArray.read_list(() => byteArray.read_float());
			this.ldouble = byteArray.read_list(() => byteArray.read_double());
			this.lstring = byteArray.read_list(() => byteArray.read_string());
			this.lunion = byteArray.read_list(() => {
				const item = new union();
				item.decode(byteArray);
				return item;
			});
	}
}

/**
 * 空协议：一个字段都没有，验证空 record 也能正常编解码
 */
export class testnull {
	public static readonly PROTO_ID = 36;
	public msgId: number = 36;

	public encode(byteArray: ByteArray): void {
			void byteArray;
	}

	public decode(byteArray: ByteArray): void {
			void byteArray;
	}
}

/**
 * binary：原始字节串没有长度以外的解释，两种形态都要能往返
 */
export class tbinary {
	public static readonly PROTO_ID = 37;
	public msgId: number = 37;
		public data: Uint8Array = new Uint8Array();  // 单块二进制
		public chunks: Uint8Array[] = [];            // 二进制分片列表

	public encode(byteArray: ByteArray): void {
			byteArray.write_binary(this.data);
			byteArray.write_list(this.chunks, (item) => byteArray.write_binary(item));
	}

	public decode(byteArray: ByteArray): void {
			this.data = byteArray.read_binary();
			this.chunks = byteArray.read_list(() => byteArray.read_binary());
	}
}

/**
 * map：三种键值组合，值既可以是标量也可以是 record
 */
export class tmap {
	public static readonly PROTO_ID = 38;
	public msgId: number = 38;
		public attrs: Map<string, number> | null = null;        // string -> int32
		public names: Map<number, string> | null = null;        // int32 -> string
		public phones: Map<string, phoneNumber> | null = null;  // string -> record

	public encode(byteArray: ByteArray): void {
			byteArray.write_map(this.attrs, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_int32(v);
			});
			byteArray.write_map(this.names, (k) => {
				byteArray.write_int32(k);
			}, (v) => {
				byteArray.write_string(v);
			});
			byteArray.write_map(this.phones, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				v.encode(byteArray);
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
			this.names = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_int32();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_string();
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
	}
}

/**
 * oneof：两个互斥分支组，未选中的那组不占字节
 */
export class toneof {
	public static readonly PROTO_ID = 39;
	public msgId: number = 39;
		public reason: number = 0;                  // 固定字段，用来验证 oneof 不影响前后字段偏移
		public item: [number, any] | null = null;   // 奖励一 [1=gold, 2=coupon, 3=phone]
		public item2: [number, any] | null = null;  // 奖励二 [1=gold, 2=coupon, 3=phone]
		public tip: string = "";                    // 提示语

	public encode(byteArray: ByteArray): void {
			byteArray.write_int32(this.reason);
			if (!this.item) {
				byteArray.write_uint8(0);
			} else {
				switch (this.item[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.item[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.item[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						this.item[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			if (!this.item2) {
				byteArray.write_uint8(0);
			} else {
				switch (this.item2[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.item2[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_string(this.item2[1]);
						break;
					case 3:
						byteArray.write_uint8(3);
						this.item2[1].encode(byteArray);
						break;
					default: throw new Error('invalid oneof');
				}
			}
			byteArray.write_string(this.tip);
	}

	public decode(byteArray: ByteArray): void {
			this.reason = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.item = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.item = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.item = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = new phoneNumber();
						__ov.decode(byteArray);
						this.item = [3, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.item2 = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.item2 = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_string();
						this.item2 = [2, __ov];
						break;
					}
					case 3:
					{
						let __ov: any;
						__ov = new phoneNumber();
						__ov.decode(byteArray);
						this.item2 = [3, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
			this.tip = byteArray.read_string();
	}
}

/**
 * bytes：与 binary 完全同构的原始字节串，唯一区别是长度前缀 16 位 -> 32 位
 * （上限从 65535 放宽到 4294967295），用来验证四语言对 32 位前缀的处理一致。
 */
export class tbytes {
	public static readonly PROTO_ID = 60;
	public msgId: number = 60;
		public data: Uint8Array = new Uint8Array();  // 单块原始字节，32 位长度前缀
		public chunks: Uint8Array[] = [];            // 分片列表，每个元素同样 32 位前缀

	public encode(byteArray: ByteArray): void {
			byteArray.write_bytes(this.data);
			byteArray.write_list(this.chunks, (item) => byteArray.write_bytes(item));
	}

	public decode(byteArray: ByteArray): void {
			this.data = byteArray.read_bytes();
			this.chunks = byteArray.read_list(() => byteArray.read_bytes());
	}
}

/**
 * bytes 在复合类型里的分支：map 的 value 与 oneof 的分支。
 * 这两处的代码路径跟单字段 / list 不同（map 的 K/V 走 encodeValue/decodeValue，
 * oneof 走 buildOneofEncode/Decode），此前没有协议用到，等于从没被执行过。
 */
export class tbytesmap {
	public static readonly PROTO_ID = 61;
	public msgId: number = 61;
		public blobs: Map<string, Uint8Array> | null = null;  // key 16 位前缀 / value 32 位前缀，同一 map 内两种宽度
		public code: number = 0;                              // 固定字段，验证 oneof 不影响前后字段偏移
		public payload: [number, any] | null = null;          // 1=num, 2=blob

	public encode(byteArray: ByteArray): void {
			byteArray.write_map(this.blobs, (k) => {
				byteArray.write_string(k);
			}, (v) => {
				byteArray.write_bytes(v);
			});
			byteArray.write_int32(this.code);
			if (!this.payload) {
				byteArray.write_uint8(0);
			} else {
				switch (this.payload[0]) {
					case 1:
						byteArray.write_uint8(1);
						byteArray.write_int32(this.payload[1]);
						break;
					case 2:
						byteArray.write_uint8(2);
						byteArray.write_bytes(this.payload[1]);
						break;
					default: throw new Error('invalid oneof');
				}
			}
	}

	public decode(byteArray: ByteArray): void {
			this.blobs = byteArray.read_map(() => {
				let __k: any;
				__k = byteArray.read_string();
				return __k;
			}, () => {
				let __v: any;
				__v = byteArray.read_bytes();
				return __v;
			});
			this.code = byteArray.read_int32();
			{
				const __tag = byteArray.read_uint8();
				switch (__tag) {
					case 0:
						this.payload = null;
						break;
					case 1:
					{
						let __ov: any;
						__ov = byteArray.read_int32();
						this.payload = [1, __ov];
						break;
					}
					case 2:
					{
						let __ov: any;
						__ov = byteArray.read_bytes();
						this.payload = [2, __ov];
						break;
					}
					default: throw new Error(`invalid oneof tag: ${__tag}`);
				}
			}
	}
}

export const MESSAGES: Record<number, new () => ProtoMessage> = {
	1: test,
	2: phoneNumber,
	3: person,
	4: addressBook,
	5: union,
	6: tbool,
	7: tint8,
	8: tuint8,
	9: tint16,
	10: tuint16,
	11: tint32,
	12: tuint32,
	13: tint64,
	14: tuint64,
	15: tinteger,
	16: tnumber,
	17: tfloat,
	18: tdouble,
	19: tstring,
	20: tlistbool,
	21: tlistint8,
	22: tlistuint8,
	23: tlistint16,
	24: tlistuint16,
	25: tlistint32,
	26: tlistuint32,
	27: tlistint64,
	28: tlistuint64,
	29: tlistinteger,
	30: tlistnumber,
	31: tlistfloat,
	32: tlistdouble,
	33: tliststring,
	34: tlistunion,
	35: allType,
	36: testnull,
	37: tbinary,
	38: tmap,
	39: toneof,
	60: tbytes,
	61: tbytesmap,
};
