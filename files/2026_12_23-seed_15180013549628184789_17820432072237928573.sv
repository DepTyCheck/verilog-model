// Seed: 15180013549628184789,17820432072237928573

module oulkncm (input uwire logic [3:1] doivk, output logic [4:4][3:0][0:3][4:2] ybea, input logic [4:3][0:3] vgxkfwfgc [4:3][0:4]);
  xnor ywxrgt(w, ybea, w);
  // warning: implicit conversion of port connection truncates from 48 to 1 bits
  //   logic [4:4][3:0][0:3][4:2] ybea -> logic ybea
  
  xnor dxlhhryj(cpjz, nm, cpjz);
  
  xnor prxilnyc(ybea, esbedzbz, ybea);
  // warning: implicit conversion of port connection truncates from 48 to 1 bits
  //   logic [4:4][3:0][0:3][4:2] ybea -> logic ybea
  //
  // warning: implicit conversion of port connection truncates from 48 to 1 bits
  //   logic [4:4][3:0][0:3][4:2] ybea -> logic ybea
  
  xor xso(cpjz, ybea, lyosp);
  // warning: implicit conversion of port connection truncates from 48 to 1 bits
  //   logic [4:4][3:0][0:3][4:2] ybea -> logic ybea
  
  
  // Multi-driven assignments
  assign nm = cpjz;
  assign w = 'bz;
  assign lyosp = 'bx;
endmodule: oulkncm

module xkemd (input tri0 logic [3:1][2:3] nusf, output reg [4:2] tfgnbqtdr [2:4]);
  // Unpacked net declarations
  logic [4:3][0:3] sgvs [4:3][0:4];
  
  oulkncm sqehsidc(.doivk(nusf), .ybea(nusf), .vgxkfwfgc(sgvs));
  // warning: implicit conversion of port connection truncates from 6 to 3 bits
  //   tri0 logic [3:1][2:3] nusf -> uwire logic [3:1] doivk
  //
  // warning: implicit conversion of port connection expands from 6 to 48 bits
  //   tri0 logic [3:1][2:3] nusf -> logic [4:4][3:0][0:3][4:2] ybea
  
  xnor tpdv(nusf, rrfurw, wnummjrt);
  // warning: implicit conversion of port connection truncates from 6 to 1 bits
  //   tri0 logic [3:1][2:3] nusf -> logic nusf
  
  xnor kwf(nbkmzdj, postmfs, nusf);
  // warning: implicit conversion of port connection truncates from 6 to 1 bits
  //   tri0 logic [3:1][2:3] nusf -> logic nusf
  
  xnor xxquhgyqjy(klqanka, wnummjrt, ebfa);
  
  
  // Multi-driven assignments
  assign rrfurw = 'bx0x;
  assign ebfa = 'b1;
  assign wnummjrt = ebfa;
  assign ebfa = rrfurw;
endmodule: xkemd

module tmzlf (input integer k [3:0][3:1]);
  // Unpacked net declarations
  reg [4:2] puzz [2:4];
  
  xkemd ombwipi(.nusf(bvb), .tfgnbqtdr(puzz));
  // warning: implicit conversion of port connection expands from 1 to 6 bits
  //   wire logic bvb -> tri0 logic [3:1][2:3] nusf
  
endmodule: tmzlf

module bg (inout triand logic [2:2][3:4][3:4][1:0] bt [3:2], inout wire logic [4:0][1:3] szeq [4:1][0:1][4:3]);
  // Unpacked net declarations
  integer i [3:0][3:1];
  
  xnor vsvybueeh(fsqj, mhbmkftve, hhpyc);
  
  tmzlf zse(.k(i));
  
  not fjkduw(j, fsqj);
  
  
  // Single-driven assignments
  assign i = i;
  
  // Multi-driven assignments
  assign bt = '{'{'{'b01,'bzx10}},'{'b10xx00xz}};
  assign hhpyc = 'b11;
  assign hhpyc = mhbmkftve;
  assign fsqj = 'b0;
endmodule: bg



// Seed after: 16326102769782379047,17820432072237928573
