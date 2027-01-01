// Seed: 11784710179251264670,2166769322785256611

module emjzpsirh (output logic [0:2] ivevr, input reg [4:4][0:1][1:4] jws, input trior logic [1:4] mhbcnb [1:1]);
  // Single-driven assignments
  assign ivevr = 'bxx0;
  
  // Multi-driven assignments
  assign mhbcnb = '{'b0001};
endmodule: emjzpsirh

module oyza (input integer fxpygnb [2:1][3:4], output bit [0:3][0:1][1:0][0:3] izyhmxzhqn, input reg [1:4] ffwubwol, output time o);
  // Unpacked net declarations
  trior logic [1:4] c [1:1];
  
  emjzpsirh ccwgcfpiwz(.ivevr(o), .jws(lzufzm), .mhbcnb(c));
  // warning: implicit conversion of port connection truncates from 64 to 3 bits
  //   time o -> logic [0:2] ivevr
  //
  // warning: implicit conversion of port connection expands from 1 to 8 bits
  //   wire logic lzufzm -> reg [4:4][0:1][1:4] jws
  
  xnor kk(lzufzm, o, w);
  // warning: implicit conversion of port connection truncates from 64 to 1 bits
  //   time o -> logic o
  
  
  // Single-driven assignments
  assign izyhmxzhqn = izyhmxzhqn;
  
  // Multi-driven assignments
  assign w = lzufzm;
  assign c = c;
  assign lzufzm = lzufzm;
  assign w = lzufzm;
endmodule: oyza

module akmluon (output bit [4:1][3:1] vc);
  // Unpacked net declarations
  trior logic [1:4] ofhkyiij [1:1];
  trior logic [1:4] jjbgxvf [1:1];
  
  emjzpsirh pe(.ivevr(fewdjibeyn), .jws(uutsgc), .mhbcnb(jjbgxvf));
  // warning: implicit conversion of port connection expands from 1 to 3 bits
  //   wire logic fewdjibeyn -> logic [0:2] ivevr
  //
  // warning: implicit conversion of port connection expands from 1 to 8 bits
  //   wire logic uutsgc -> reg [4:4][0:1][1:4] jws
  
  emjzpsirh ocawljwq(.ivevr(ebkgqeorg), .jws(vc), .mhbcnb(ofhkyiij));
  // warning: implicit conversion of port connection expands from 1 to 3 bits
  //   wire logic ebkgqeorg -> logic [0:2] ivevr
  //
  // warning: implicit conversion of port connection truncates from 12 to 8 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [4:1][3:1] vc -> reg [4:4][0:1][1:4] jws
  
  or klhmicssbg(ffff, ffff, vc);
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [4:1][3:1] vc -> logic vc
  
  
  // Single-driven assignments
  assign vc = '{'{'b0011,'b1,'b0},'{'b0101,'b1,'b111},'{'b01,'b10010,'b1010},'b1001};
  
  // Multi-driven assignments
  assign ofhkyiij = jjbgxvf;
  assign uutsgc = 'b0;
  assign ofhkyiij = '{'{'bx0,'bzx,'b1,'b1}};
  assign fewdjibeyn = fewdjibeyn;
endmodule: akmluon

module mkw (output logic [1:1][4:2] f [3:4], input reg [0:2][4:3] pqthp);
  akmluon flcj(.vc(mlwirfkui));
  // warning: implicit conversion of port connection expands from 1 to 12 bits
  // warning: implicit conversion changes possible bit states from 4-state to 2-state
  //   wire logic mlwirfkui -> bit [4:1][3:1] vc
  
  or eogfyvj(vqfmguy, mlwirfkui, mlwirfkui);
  
  xnor yqrsd(vqfmguy, mlwirfkui, pqthp);
  // warning: implicit conversion of port connection truncates from 6 to 1 bits
  //   reg [0:2][4:3] pqthp -> logic pqthp
  
  nand mfkhag(hqaoch, mlwirfkui, o);
  
  
  // Single-driven assignments
  assign f = '{'{'b0x0},'{'bzxz}};
  
  // Multi-driven assignments
  assign mlwirfkui = hqaoch;
  assign vqfmguy = 'b00z1;
endmodule: mkw



// Seed after: 1778047240770892040,2166769322785256611
