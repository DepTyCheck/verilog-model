// Seed: 12259467559301212280,1994374589727783429

module up (inout trireg logic [2:1][4:2][0:0][1:2] xlwg [1:2][3:0], output bit [4:1][4:0] dnl);
  // Single-driven assignments
  assign dnl = '{'{'b0,'b01,'b1,'b1,'b1},'{'b0,'b1,'b10000,'b1,'b00000},'{'b1001,'b11,'b0011,'b0,'b1},'{'b0,'b0,'b00100,'b0100,'b1000}};
  
  // Multi-driven assignments
  assign xlwg = '{'{'{'b11xz,'bxzz0x1},'{'bxzx,'{'bz0x0,'bx0,'bzx}},'b011x1100xxx0,'bxz1z1xx1zx01},'{'{'bx0zz10,'{'b0,'bzz,'b01}},'{'bxzxz,'bz},'bzz,'{'{'bx0,'bz1z01,'b0xx},'b1z1001}}};
  assign xlwg = '{'{'{'{'bx0,'b1x,'b01},'{'b0xxz0,'bxz1x,'b11}},'{'b01z000,'{'bzzx1,'bxz,'bzxx}},'{'{'b0x,'b0x00,'b1z},'{'bzz0,'b0,'b1100x}},'{'b01,'{'b0x,'bz1,'b0z}}},'{'b01z,'{'bz0xz1z,'bz1xzx},'bz0z0zx01xx1z,'bx}};
  assign xlwg = xlwg;
  assign xlwg = '{'{'b0zzx,'b1110x1z11111,'bx1x,'bxxx},'{'{'{'b0zxxz,'b01x1,'bx0},'{'b1x1z,'b1zxz,'b00}},'b00z1x01101z1,'{'{'bx0,'bzz,'b10},'b101z1z},'{'b0z1z11,'{'b0x0,'bx1,'b10zz}}}};
endmodule: up

module natotmc ( input bit [2:4][2:1] jbdooxuppw [0:2][3:0]
               , inout tri0 logic [2:1][0:4] jwqdyj [4:2][1:3][3:2]
               , inout trireg logic [3:3][2:2] btzc
               , inout wire logic [1:4][0:3] jnmqttfm [1:1][2:0]
               );
  // Unpacked net declarations
  trireg logic [2:1][4:2][0:0][1:2] mcg [1:2][3:0];
  
  up pvuiyvxul(.xlwg(mcg), .dnl(a));
  // warning: implicit conversion of port connection expands from 1 to 20 bits
  // warning: implicit conversion changes possible bit states from 4-state to 2-state
  //   wire logic a -> bit [4:1][4:0] dnl
  
  xor twlroglgsb(a, a, a);
  
  and rai(ukui, a, a);
  
  xnor hrrpms(a, a, opnuqtfk);
  
  
  // Multi-driven assignments
  assign mcg = mcg;
  assign jnmqttfm = '{'{'bxz1x0,'{'{'b1z,'b100z,'b00xx1,'b11zz1},'{'bz,'b0,'b1,'b10},'b1zx,'{'bx,'b1,'b1,'bz0x}},'b0z1zzx1z0xxzz001}};
  assign jwqdyj = '{'{'{'{'b0x00,'bz1x10},'{'b010,'bxz0}},'{'{'bx00x0,'b1z},'{'b001z,'b0zzx}},'{'{'b1,'bzx111},'bz1x011x0z1}},'{'{'{'bxz,'b0zx},'bzxxxz111xz},'{'{'bx,'bz0zx0},'{'b1z110,'bz10x1}},'{'bz11,'bz}},'{'{'{'bz10z0,'bz},'b101x0x0001},'{'{'b0z0z,'b1x0x0},'{'bxx0zz,'bxxx1x}},'{'b1z0,'b110xz11x01}}};
  assign jwqdyj = '{'{'{'{'bxz1z,'bxxz0z},'{'b11,'bz0101}},'{'{'bzxzxz,'b11010},'bxx11x000zz},'{'{'b0,'bzz},'b11z}},'{'{'{'b1x0,'bx},'b11zxzzzx01},'{'b011zxxz1zx,'bxz1x1xxzzz},'{'b0,'{'bz011z,'b01x}}},'{'{'b01x1z0zx10,'{'bz10zx,'bxz}},'{'{'bz011,'b1zz10},'{'b0x01x,'b0z}},'{'b111z,'{'bzxzx,'bz}}}};
endmodule: natotmc

module zmixkmwnkr ( output trireg logic [0:4][0:0] wdhsbtwgdw [1:1][0:1][4:3]
                  , input tri1 logic [1:2][3:4][0:0] cqxxphqh
                  , input tri logic [2:1][0:1][4:3] gizauxr [4:2][1:3][2:4][3:0]
                  );
  // Unpacked net declarations
  wire logic [1:4][0:3] jmvyuosh [1:1][2:0];
  tri0 logic [2:1][0:4] cm [4:2][1:3][3:2];
  bit [2:4][2:1] o [0:2][3:0];
  
  xor cca(cqxxphqh, cqxxphqh, cqxxphqh);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri1 logic [1:2][3:4][0:0] cqxxphqh -> logic cqxxphqh
  //
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri1 logic [1:2][3:4][0:0] cqxxphqh -> logic cqxxphqh
  //
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri1 logic [1:2][3:4][0:0] cqxxphqh -> logic cqxxphqh
  
  natotmc pjjblmcfp(.jbdooxuppw(o), .jwqdyj(cm), .btzc(cqxxphqh), .jnmqttfm(jmvyuosh));
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri1 logic [1:2][3:4][0:0] cqxxphqh -> trireg logic [3:3][2:2] btzc
  
  not bkbkyrxuqe(swtbblswd, cqxxphqh);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri1 logic [1:2][3:4][0:0] cqxxphqh -> logic cqxxphqh
  
  
  // Multi-driven assignments
  assign jmvyuosh = '{'{'{'{'bz,'bx,'bzz11z,'bz},'{'bx,'b0x1xx,'bx,'b1},'b0zx0,'{'b1,'bxzzz1,'b1z0,'bx}},'{'{'bz1x,'bx1,'b0,'bx1xz0},'{'bx,'bx,'b1,'b1},'bzx0z,'b0z10x},'{'{'bxxz0,'bz,'bx,'b0},'b0xzx,'bx1z,'bxzz1}}};
  assign cqxxphqh = cqxxphqh;
endmodule: zmixkmwnkr

module qsmlh (inout trireg logic [0:3][2:1][4:0] hodjlqlz [4:1], input trireg logic [4:4][0:2][1:3] pj, output tri0 logic [4:1] zfoanjv);
  xnor zemshw(zfzs, loos, zfoanjv);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri0 logic [4:1] zfoanjv -> logic zfoanjv
  
  nand gogscya(a, efqtium, zfoanjv);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri0 logic [4:1] zfoanjv -> logic zfoanjv
  
  
  // Multi-driven assignments
  assign zfoanjv = 'b1;
  assign zfoanjv = '{'b1,'bx01,'bz,'b0x0x1};
  assign zfzs = zfzs;
endmodule: qsmlh



// Seed after: 16017541499437824321,1994374589727783429
