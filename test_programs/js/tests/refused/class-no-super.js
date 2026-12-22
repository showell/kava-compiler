class A {}
class B extends A {
  constructor() {
    console.log('no super');
  }
}
new B();
