// Seed: 9097675536691016175,7106766804597300581

module hl ( output logic [4:1][2:1][2:0] fn
          , output logic [3:2][4:1] vf [1:2]
          , input supply0 logic [2:3][3:1][0:0][2:3] eyoyfq [3:1][0:1]
          , input longint ubrkrhbfr
          );
  xnor a(fn, ubrkrhbfr, fybldoq);
  // warning: implicit conversion of port connection truncates from 24 to 1 bits
  //   logic [4:1][2:1][2:0] fn -> logic fn
  //
  // warning: implicit conversion of port connection truncates from 64 to 1 bits
  // warning: implicit conversion changes signedness from signed to unsigned
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   longint ubrkrhbfr -> logic ubrkrhbfr
  
  xnor xljjlocww(fybldoq, ubrkrhbfr, uyy);
  // warning: implicit conversion of port connection truncates from 64 to 1 bits
  // warning: implicit conversion changes signedness from signed to unsigned
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   longint ubrkrhbfr -> logic ubrkrhbfr
  
  
  // Multi-driven assignments
  assign eyoyfq = eyoyfq;
  assign fybldoq = fybldoq;
  assign fybldoq = 'bx;
  assign eyoyfq = '{'{'bz,'{'b0xx01z,'b0x10xx}},'{'{'bx11x01,'{'b11,'b1z,'b0zxxz}},'b0z101},'{'{'bz0x001,'{'bx1,'bxz010,'bx010x}},'bx1z0xzx100zx}};
endmodule: hl

module ytkq ( input tri logic [2:4][0:2][0:0] cissisewi [2:2][4:3]
            , inout tri logic [1:4][0:3][4:2][0:1] plszjyykj [4:1][2:0]
            , output trior logic czimwimbh [4:2][3:0][1:1]
            , input triand logic [1:2][2:1][2:0][3:3] hvw
            );
  or teoe(hvw, yxyfd, hvw);
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  //   triand logic [1:2][2:1][2:0][3:3] hvw -> logic hvw
  //
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  //   triand logic [1:2][2:1][2:0][3:3] hvw -> logic hvw
  
  xor zmkosqdt(yxyfd, hvw, hvw);
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  //   triand logic [1:2][2:1][2:0][3:3] hvw -> logic hvw
  //
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  //   triand logic [1:2][2:1][2:0][3:3] hvw -> logic hvw
  
  xnor xxlq(hvw, kn, kn);
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  //   triand logic [1:2][2:1][2:0][3:3] hvw -> logic hvw
  
endmodule: ytkq

module urdwjfwdr ();
  // Unpacked net declarations
  supply0 logic [2:3][3:1][0:0][2:3] ih [3:1][0:1];
  logic [3:2][4:1] ls [1:2];
  trior logic wvvj [4:2][3:0][1:1];
  tri logic [1:4][0:3][4:2][0:1] ucnxcwc [4:1][2:0];
  tri logic [2:4][0:2][0:0] ownowse [2:2][4:3];
  
  not yjeyx(iqgkiof, iqgkiof);
  
  ytkq ij(.cissisewi(ownowse), .plszjyykj(ucnxcwc), .czimwimbh(wvvj), .hvw(iqgkiof));
  // warning: implicit conversion of port connection expands from 1 to 12 bits
  //   wire logic iqgkiof -> triand logic [1:2][2:1][2:0][3:3] hvw
  
  hl vmrtvgwu(.fn(iqgkiof), .vf(ls), .eyoyfq(ih), .ubrkrhbfr(sxyrg));
  // warning: implicit conversion of port connection expands from 1 to 24 bits
  //   wire logic iqgkiof -> logic [4:1][2:1][2:0] fn
  //
  // warning: implicit conversion of port connection expands from 1 to 64 bits
  // warning: implicit conversion changes signedness from unsigned to signed
  // warning: implicit conversion changes possible bit states from 4-state to 2-state
  //   wire logic sxyrg -> longint ubrkrhbfr
  
endmodule: urdwjfwdr



// Seed after: 2169403440533177693,7106766804597300581
