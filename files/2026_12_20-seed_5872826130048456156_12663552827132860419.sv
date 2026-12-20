// Seed: 5872826130048456156,12663552827132860419

module da (inout wire logic [1:1][0:4] krqt [0:0][2:0], input tri logic [1:3] pfnetvs, output tri1 logic [1:2][0:1] ee, input bit g);
  or zlunwmjhlb(ee, vk, g);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri1 logic [1:2][0:1] ee -> logic ee
  //
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit g -> logic g
  
  xnor hlon(pozgwmo, pfnetvs, nsobr);
  // warning: implicit conversion of port connection truncates from 3 to 1 bits
  //   tri logic [1:3] pfnetvs -> logic pfnetvs
  
  
  // Multi-driven assignments
  assign ee = ee;
  assign ee = '{'{'bz,'b1},'{'b1x,'b0}};
  assign nsobr = pozgwmo;
  assign ee = '{'{'bx,'b1zz1},'{'bx,'bx01xx}};
endmodule: da

module iziva ();
  // Unpacked net declarations
  wire logic [1:1][0:4] vrldvy [0:0][2:0];
  
  da ihckuz(.krqt(vrldvy), .pfnetvs(iqw), .ee(iqw), .g(iqw));
  // warning: implicit conversion of port connection expands from 1 to 3 bits
  //   wire logic iqw -> tri logic [1:3] pfnetvs
  //
  // warning: implicit conversion of port connection expands from 1 to 4 bits
  //   wire logic iqw -> tri1 logic [1:2][0:1] ee
  //
  // warning: implicit conversion changes possible bit states from 4-state to 2-state
  //   wire logic iqw -> bit g
  
  
  // Multi-driven assignments
  assign vrldvy = vrldvy;
endmodule: iziva



// Seed after: 97449825630709022,12663552827132860419
