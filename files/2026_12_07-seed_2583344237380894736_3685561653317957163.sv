// Seed: 2583344237380894736,3685561653317957163

module xcwtmsl (inout supply0 logic [1:4][1:3][1:1][0:3] zrrv [1:1][0:1][3:2], output tri0 logic [3:0][3:2] qciafri [0:4]);
  xnor yxrjzey(cbnkpnb, cbnkpnb, uccxsducqu);
  
  xnor ffyt(fwbcjh, cbnkpnb, fwbcjh);
  
  xor zvgjrfk(uccxsducqu, fmduvz, uccxsducqu);
  
endmodule: xcwtmsl

module p ( input integer esbhuxn
         , output reg [4:2][0:3][4:0] jx
         , inout supply0 logic [0:1][0:3] pt [2:0]
         , inout supply0 logic [4:3][2:4][3:0][2:0] gmfzwp [4:4][1:4][2:2][1:4]
         );
  // Unpacked net declarations
  tri0 logic [3:0][3:2] cztwk [0:4];
  supply0 logic [1:4][1:3][1:1][0:3] iykgdacze [1:1][0:1][3:2];
  
  xnor qr(w, w, jfhmhe);
  
  xcwtmsl yskmroef(.zrrv(iykgdacze), .qciafri(cztwk));
  
  
  // Single-driven assignments
  assign jx = '{'{'{'bx,'bz,'b0,'bx,'b0z},'bz0000,'{'bxz,'b01xzx,'bx,'bz,'bz},'{'b1xz1,'bz,'b1,'bz11,'b0zx}},'{'b000zz,'{'b0zx1x,'bx01,'bz1xz,'b0z1,'b0},'{'bz,'bz0x1x,'b0x11,'b1,'bz},'{'b0z,'bx,'bz1,'bxx1x,'b0}},'{'bx,'{'b1,'b0,'bx,'bxz01x,'b0},'b1z00z,'{'b101,'b10z,'b011,'bx,'bzx}}};
  
  // Multi-driven assignments
  assign jfhmhe = 'b1z;
endmodule: p

module ijkwqvc (input tri1 logic [1:2] lgpdat, input uwire logic tlmlrplr [1:2][0:2][1:1]);
  // Unpacked net declarations
  supply0 logic [4:3][2:4][3:0][2:0] fvqlvr [4:4][1:4][2:2][1:4];
  supply0 logic [0:1][0:3] ndnit [2:0];
  
  xor cxnapuzrt(lgpdat, e, lgpdat);
  // warning: implicit conversion of port connection truncates from 2 to 1 bits
  //   tri1 logic [1:2] lgpdat -> logic lgpdat
  //
  // warning: implicit conversion of port connection truncates from 2 to 1 bits
  //   tri1 logic [1:2] lgpdat -> logic lgpdat
  
  p mqk(.esbhuxn(nypwdquop), .jx(pzenzmhqo), .pt(ndnit), .gmfzwp(fvqlvr));
  // warning: implicit conversion of port connection expands from 1 to 32 bits
  // warning: implicit conversion changes signedness from unsigned to signed
  //   wire logic nypwdquop -> integer esbhuxn
  //
  // warning: implicit conversion of port connection expands from 1 to 60 bits
  //   wire logic pzenzmhqo -> reg [4:2][0:3][4:0] jx
  
  
  // Multi-driven assignments
  assign nypwdquop = e;
endmodule: ijkwqvc



// Seed after: 322677598171339237,3685561653317957163
