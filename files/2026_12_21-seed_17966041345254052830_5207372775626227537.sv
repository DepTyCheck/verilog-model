// Seed: 17966041345254052830,5207372775626227537

module npsesj (inout trireg logic [1:1][2:2] rkz, input wire logic [1:0][3:1][2:1][2:3] afo [4:4][1:4][0:1]);
  // Multi-driven assignments
  assign afo = '{'{'{'b100z,'b01},'{'{'bx0,'bz10x},'{'b111xz1xz0zzx,'b0x1xxxxx01zx}},'{'{'b00zz00000z01,'b1z},'{'bxxzz0,'b01}},'{'b1x1011x01z11xz1xxx0xz111,'{'bz0010zz0z00z,'b1000}}}};
  assign afo = '{'{'{'{'bz,'b011xx0zxzx11},'{'bz1xx100xx1zz,'b1}},'{'bz,'{'bxz1x001xxzxz,'bz0z01x1x0xz1}},'{'{'b1,'b010zzzx01z1x},'b000z},'{'b1,'{'bxxx1xzzx011x,'b1x1}}}};
endmodule: npsesj

module gwzxgd ( input wire logic [3:2][4:0][0:2][1:3] annlsctzrk [4:1][3:3][0:3][1:4]
              , input trireg logic [4:2] gnewoknoks [3:3][3:4][0:1][2:2]
              , input supply1 logic [3:0] b
              );
  // Unpacked net declarations
  wire logic [1:0][3:1][2:1][2:3] zngy [4:4][1:4][0:1];
  
  npsesj uqdf(.rkz(b), .afo(zngy));
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   supply1 logic [3:0] b -> trireg logic [1:1][2:2] rkz
  
endmodule: gwzxgd



// Seed after: 13302621146059044019,5207372775626227537
