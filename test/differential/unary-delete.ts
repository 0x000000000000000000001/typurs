type Bag = {
    required: number;
    optional?: string;
    absent: number | undefined;
    readonly locked?: string;
    [index: number]: number;
};
declare let bag: Bag;
declare let maybe: Bag | undefined;
declare let row: [number, string?];
declare let cells: readonly number[];
declare let map: { readonly [name: string]: number };
const name = "required";

delete bag;
delete (bag);
delete bag.required;
delete bag[name];
delete bag.optional;
delete bag.absent;
delete bag.locked;
delete bag[0];
delete maybe?.required;
delete maybe?.optional;
delete row[0];
delete row[1];
delete cells[0];
delete map.first;
delete (bag.required + 1);

class PrivateField {
    #index = 1;
    remove() { delete this.#index; }
}

enum State { Open, Closed }
delete State.Open;
delete State[1];
