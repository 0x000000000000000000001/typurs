enum Access { Read = 1, Write = 1 << 1, All = Read | Write }
const invalid: Access = 4;
