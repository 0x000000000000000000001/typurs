enum Permission { Read = 1 }
function localBits() {
  enum Permission { Both = Read | 2 }
  return Permission.Both;
}
