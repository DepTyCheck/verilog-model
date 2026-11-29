// Seed: 8632163146329463183,6876491512310125193

module dq (output bit [3:4] a);
  and v(vykqkgnouc, tppxzkdgs, a);
  // warning: implicit conversion of port connection truncates from 2 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [3:4] a -> logic a
  
  nand p(tppxzkdgs, a, a);
  // warning: implicit conversion of port connection truncates from 2 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [3:4] a -> logic a
  //
  // warning: implicit conversion of port connection truncates from 2 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [3:4] a -> logic a
  
  xor mppyrrh(g, vykqkgnouc, a);
  // warning: implicit conversion of port connection truncates from 2 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [3:4] a -> logic a
  
  
  // Single-driven assignments
  assign a = a;
  
  // Multi-driven assignments
  assign tppxzkdgs = 'b0;
endmodule: dq

module kvtiamqrhz ();
  dq gtypmgb(.a(qk));
  // warning: implicit conversion of port connection expands from 1 to 2 bits
  // warning: implicit conversion changes possible bit states from 4-state to 2-state
  //   wire logic qk -> bit [3:4] a
  
  xor jllhqp(obxfcjmjv, elt, qk);
  
  
  // Multi-driven assignments
  assign qk = qk;
  assign qk = elt;
endmodule: kvtiamqrhz



// Seed after: 3270888739918992867,6876491512310125193
