// Seed: 2381513225143106363,11500452329081613197

module qbfylor ( inout triand logic [0:1] zlziqlgyt [3:1][3:4][2:0][1:1]
               , output bit [2:4][0:2][1:0][4:1] heiq
               , inout trireg logic [1:1][4:3] p [1:1][0:0][4:3]
               , input wire logic [4:2][0:3][2:1][0:4] bwjhn [0:1]
               );
  xnor hsnonov(jkepchcu, heiq, kwtwyadqr);
  // warning: implicit conversion of port connection truncates from 72 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [2:4][0:2][1:0][4:1] heiq -> logic heiq
  
  
  // Single-driven assignments
  assign heiq = '{'{'{'{'b0,'b1,'b1,'b0},'{'b1,'b1,'b010,'b0110}},'{'{'b110,'b0011,'b10,'b1},'{'b0,'b00001,'b1,'b0}},'b10110010},'{'{'{'b0,'b0,'b01101,'b1},'b0001},'{'{'b0,'b1,'b1,'b1},'{'b0,'b00,'b1,'b10}},'b0110},'{'{'{'b0,'b1,'b00000,'b10},'b1101},'b01110001,'{'{'b001,'b1,'b00010,'b0},'b11111}}};
  
  // Multi-driven assignments
  assign jkepchcu = 'b0;
endmodule: qbfylor

module xorudvzek ();
  // Unpacked net declarations
  wire logic [4:2][0:3][2:1][0:4] y [0:1];
  trireg logic [1:1][4:3] dmhefsgqnq [1:1][0:0][4:3];
  triand logic [0:1] eytel [3:1][3:4][2:0][1:1];
  
  qbfylor w(.zlziqlgyt(eytel), .heiq(dncsrtsmsy), .p(dmhefsgqnq), .bwjhn(y));
  // warning: implicit conversion of port connection expands from 1 to 72 bits
  // warning: implicit conversion changes possible bit states from 4-state to 2-state
  //   wire logic dncsrtsmsy -> bit [2:4][0:2][1:0][4:1] heiq
  
  xor tmin(ofw, dncsrtsmsy, dncsrtsmsy);
  
  xnor dyof(u, kpbljiajzp, dncsrtsmsy);
  
  and mux(aehydlly, ofw, migchzkkf);
  
  
  // Multi-driven assignments
  assign aehydlly = 'b1;
  assign y = '{'{'{'bxz00zzxz01,'{'bzx,'bzz0z},'bxzz01x0x01,'bz100z},'{'b00x,'b1100010zzx,'{'b01x0x,'bz0x0x},'{'b000,'bz}},'{'b0zxzz0z011,'b0x,'{'b1z0xx,'bzzz11},'{'b0z111,'b1xz}}},'{'{'{'b1zzxx,'bz11},'bx1x0zxx10x,'{'b0z0z1,'bxx0x1},'bx},'{'{'bx1x,'b0z0},'b1z11x0z0z0,'{'b001x1,'b1z0x1},'{'b0xz00,'b0xx0}},'{'bx,'{'b101x,'bx00x1},'bx,'{'b0z111,'b0z1zx}}}};
  assign dncsrtsmsy = 'bz0zz0;
endmodule: xorudvzek



// Seed after: 11426481351629543149,11500452329081613197
