class A {
  x = arguments;
  y = () => arguments;
  m() { return arguments.length; }
  static { arguments; }
}
function create(){
  return class {
    z = { f(){ return arguments.length }, g: () => arguments };
    y = function(){ return arguments };
    static get r(){return arguments}
  }
}
