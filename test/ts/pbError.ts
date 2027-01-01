// genProto 自动生成, 请勿手动修改 | 内容指纹 a49362d6
// 模块 1_error -> pbError：本文件由 genProto 按 mpdf 模块拆分生成
import type { ByteArray, ProtoMessage } from "./protoMsg.ts";
import { phoneNumber } from "./pbTest.ts";

/**
 * person info
 * 注释 tttttt33 辅导费
 * 1111 tttttt33 辅导费
 */
export class person1 {
	public static readonly PROTO_ID = 40;
	public msgId: number = 40;
		public name: string = "";          // 名字
		public id: number = 0;             // 错误码 其他注释辅导费
		public email: string = "";         // tttttt33 辅导费
		public phone: phoneNumber[] = [];  // list of phoneNumber，来自 0_test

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

export const MESSAGES: Record<number, new () => ProtoMessage> = {
	40: person1,
};
