interface Small { id: number }
interface Wide { label: string }
interface Mixed extends Small extends Wide {}
interface Wrong implements Wide {}
class Base {}
class Other {}
class Dual extends Base, Other {}
class Empty extends {}
class Dangling extends Base, implements Small, {}
class Swapped implements Small extends Base { id = 2 }
class Duplicate extends Base extends Other implements Small implements Wide { id = 3 }
const nameFromIgnoredClause = new Duplicate().label;
