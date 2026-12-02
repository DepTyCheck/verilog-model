// Seed: 11606597669024254086,927495928757358173

module dsfm ( output uwire logic [1:2][4:2][3:0][2:4] paep [0:1]
            , input logic [2:3][3:4][3:1] dmc [2:0]
            , input tri1 logic [3:4][2:4] wvlqs [4:0][4:2][1:0]
            , inout trior logic [0:3][3:4] n [0:4]
            );
  // Multi-driven assignments
  assign wvlqs = '{'{'{'bx1x0xx,'{'b00x,'b10x}},'{'{'bz0,'bz01},'bx},'{'{'b0,'bzxx},'{'b01,'bxz0}}},'{'{'b11,'bxxxx},'{'b10101z,'bz1xzzz},'{'b10xz1z,'b110101}},'{'{'{'bz11,'b01x01},'b01},'{'{'bx,'bz1z},'b1x1},'{'{'b001x,'b1x1},'{'bz1,'bz01x}}},'{'{'bz0x1z0,'bx},'{'{'b11z,'bzz1},'{'b1z00,'bz}},'{'b000110,'{'bx1x,'bzz}}},'{'{'bxx1z,'bzxzzxx},'{'{'bxzx,'bz},'bx},'{'{'bz01,'b0},'{'bz001x,'bx01}}}};
endmodule: dsfm

module kz (output trireg logic [0:3] rypwq [4:1][3:1], output shortreal l [3:1], output integer r);
  // Single-driven assignments
  assign r = r;
  assign l = l;
  
  // Multi-driven assignments
  assign rypwq = rypwq;
  assign rypwq = '{'{'bzzxx,'{'bx01,'b0x,'b1,'b000},'b1z01},'{'b0z1x,'b0010,'{'b10zxz,'bx,'b10x,'bx}},'{'b0x10,'{'bz,'bx1zx,'b1,'b0},'{'b1,'b1,'bz,'b1}},'{'{'bx1,'b1,'b11,'bz},'{'b0,'bzzz,'b0,'b1},'{'b0,'b00z,'b00,'b01}}};
  assign rypwq = '{'{'bz001,'{'b1,'bxz110,'b10x,'bz},'{'b0,'b100,'bz,'b0}},'{'{'bz,'bzzxzx,'bx,'b0},'bz001,'{'b10,'bx,'bz,'b0}},'{'{'bzz,'b1,'bx,'b1},'b00x0,'{'b0z0,'b1xxx,'bz1xz0,'bx}},'{'{'bz,'b0,'bx,'bx},'{'bx,'bx,'bz,'bx},'{'bz,'bz,'b1z10,'b0}}};
endmodule: kz

module gtlcabkfh (output reg [1:4][0:4][2:2] qgq, input bit ymimvl, input wor logic ld [1:3][2:3][4:2]);
  // Unpacked net declarations
  shortreal t [3:1];
  trireg logic [0:3] gxwolxychx [4:1][3:1];
  
  not qnh(jinxdcw, qgq);
  // warning: implicit conversion of port connection truncates from 20 to 1 bits
  //   reg [1:4][0:4][2:2] qgq -> logic qgq
  
  or k(qgq, mpugy, ymimvl);
  // warning: implicit conversion of port connection truncates from 20 to 1 bits
  //   reg [1:4][0:4][2:2] qgq -> logic qgq
  //
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit ymimvl -> logic ymimvl
  
  xor jnqbqp(jinxdcw, jinxdcw, ymimvl);
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit ymimvl -> logic ymimvl
  
  kz bwuqmd(.rypwq(gxwolxychx), .l(t), .r(bmbofme));
  // warning: implicit conversion of port connection expands from 1 to 32 bits
  // warning: implicit conversion changes signedness from unsigned to signed
  //   wire logic bmbofme -> integer r
  
  
  // Multi-driven assignments
  assign jinxdcw = 'bz1;
  assign mpugy = 'bx;
  assign bmbofme = bmbofme;
  assign ld = ld;
endmodule: gtlcabkfh



// Seed after: 1912478450565971206,927495928757358173
