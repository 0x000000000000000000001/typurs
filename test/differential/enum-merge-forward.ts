enum Value { First = 2 }
enum Value { Missing = Value["Later"] }
enum Value { Later = First + 1 }
