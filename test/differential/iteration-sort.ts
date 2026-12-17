const names = [{name:"Sam"}, {name:"Anne"}];
for (const person of names.sort((a,b) => a.name.localeCompare(b.name))) {
    const s: string = person.name;
}
const result: number = "a".localeCompare("b",["fr","de"],{numeric:true,sensitivity:"accent"});
"a".localeCompare();
"a".localeCompare(1);
"a".localeCompare("b",3);
"a".localeCompare("b","en",{numeric:"yes"});
const wrong: string = "a".localeCompare("z");
