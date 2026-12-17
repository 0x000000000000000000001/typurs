type ReadCycle = [Readonly<[ReadCycle[0]]>];
type SubsetCycle = [Partial<SubsetCycle[0][]>];
type ArrayCycle = [Required<Array<ArrayCycle[0]>>];
type DoublyMapped = Readonly<Partial<[DoublyMapped[0]]>>;
type Peers = [Readonly<[Peers[1]]>, boolean];
type Both = [Readonly<[Both[0]]>, Required<[Both[1]]>];
type Deep = [number, [Readonly<[Deep[1][0]]>]];
type Chained = Readonly<[Readonly<[Chained[0]]>]>;
type Deferred = [Readonly<[Deferred]>];
type ArrayBoundary = [Readonly<[ArrayBoundary[0]]>[]];
type ObjectBoundary = [Readonly<{ value: ObjectBoundary[0] }>];
type Awaitable = Promise<Readonly<Awaitable>>;
type Nodes = Set<Readonly<Nodes>>;
type Children = Array<Readonly<Children>>;
interface Box<T> { value: T }
type Rec = Box<Readonly<Rec>>;
type RecField = Box<Readonly<RecField["value"]>>;
