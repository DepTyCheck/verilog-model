// Seed: 15910720610696161480,12289522843407903647

module tmi (input uwire logic [1:0][0:1][1:0][3:1] ocfffckg [3:4], input bit [1:4][3:0][3:0][2:3] tenetpp);
  xnor wxdagxm(csikmcmib, sarlgn, fipgkvaa);
  
  or gvejyuknrs(csikmcmib, sarlgn, tenetpp);
  // warning: implicit conversion of port connection truncates from 128 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [1:4][3:0][3:0][2:3] tenetpp -> logic tenetpp
  
  and ynirjlm(z, tmgbfqbkyl, csikmcmib);
  
  or hg(fipgkvaa, fipgkvaa, rlxkptj);
  
endmodule: tmi

module irphote (output triand logic eh [1:4][3:2][2:1]);
  // Unpacked net declarations
  uwire logic [1:0][0:1][1:0][3:1] msfugxbiaw [3:4];
  
  tmi t(.ocfffckg(msfugxbiaw), .tenetpp(hfenac));
  // warning: implicit conversion of port connection expands from 1 to 128 bits
  // warning: implicit conversion changes possible bit states from 4-state to 2-state
  //   wire logic hfenac -> bit [1:4][3:0][3:0][2:3] tenetpp
  
  xor icusbab(hfenac, hfenac, hfenac);
  
  or ywxv(eirs, hfenac, p);
  
  not e(sbu, xlqoekxx);
  
  
  // Multi-driven assignments
  assign eh = eh;
  assign xlqoekxx = hfenac;
  assign eh = '{'{'{'b000z1,'b1},'{'bx,'b0}},'{'{'b1,'b1xx1},'{'b1,'bx}},'{'{'bzx0,'bz},'{'b00xxz,'bz}},'{'{'bzxz,'bz0x0z},'{'bx,'bzz1}}};
  assign eh = eh;
endmodule: irphote

module wpw (output logic [4:1][4:0][3:4] rnrwz, inout wor logic [4:4][3:1][4:3] oeyqngh [4:1][2:4][1:4]);
  // Unpacked net declarations
  triand logic c [1:4][3:2][2:1];
  
  or zftdsoeb(vz, rnrwz, vz);
  // warning: implicit conversion of port connection truncates from 40 to 1 bits
  //   logic [4:1][4:0][3:4] rnrwz -> logic rnrwz
  
  and i(rnrwz, rnrwz, iackkcy);
  // warning: implicit conversion of port connection truncates from 40 to 1 bits
  //   logic [4:1][4:0][3:4] rnrwz -> logic rnrwz
  //
  // warning: implicit conversion of port connection truncates from 40 to 1 bits
  //   logic [4:1][4:0][3:4] rnrwz -> logic rnrwz
  
  irphote xowm(.eh(c));
  
  
  // Multi-driven assignments
  assign oeyqngh = oeyqngh;
  assign vz = 'bz;
endmodule: wpw

module dkhvdkugr (inout wire logic [2:1][2:3] v [4:2], input logic [0:0][0:1][3:4] xh [2:1]);
  // Unpacked net declarations
  wor logic [4:4][3:1][4:3] drauuxi [4:1][2:4][1:4];
  
  wpw wn(.rnrwz(isflnomns), .oeyqngh(drauuxi));
  // warning: implicit conversion of port connection expands from 1 to 40 bits
  //   wire logic isflnomns -> logic [4:1][4:0][3:4] rnrwz
  
  wpw tcy(.rnrwz(isflnomns), .oeyqngh(drauuxi));
  // warning: implicit conversion of port connection expands from 1 to 40 bits
  //   wire logic isflnomns -> logic [4:1][4:0][3:4] rnrwz
  
  
  // Multi-driven assignments
  assign v = v;
  assign v = v;
endmodule: dkhvdkugr



// Seed after: 7454646807862432089,12289522843407903647
