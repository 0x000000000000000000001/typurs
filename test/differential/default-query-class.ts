export default class {
    static flag = true;
}
type Local = typeof default.flag;

namespace Nested {
    export default abstract class {}
}
