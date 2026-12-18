// Seed: 31486180732154797,1156991403416479137

module ubbml (input supply1 logic [4:3][3:2] e);
  xnor aplxkrtj(e, fi, wzhsjovvfp);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   supply1 logic [4:3][3:2] e -> logic e
  
  xor hnlluwvspl(fi, wzhsjovvfp, e);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   supply1 logic [4:3][3:2] e -> logic e
  
  and fceyaqp(e, wzhsjovvfp, e);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   supply1 logic [4:3][3:2] e -> logic e
  //
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   supply1 logic [4:3][3:2] e -> logic e
  
  xnor kdwasqt(vxvvgpyv, e, vxvvgpyv);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   supply1 logic [4:3][3:2] e -> logic e
  
  
  // Multi-driven assignments
  assign vxvvgpyv = fi;
  assign wzhsjovvfp = 'b1;
  assign e = '{'bzx,'b00};
  assign e = '{'b1x,'bz1};
endmodule: ubbml

module md ();
  xnor xsuwzsd(hszwyvjpq, xaio, txkk);
  
  not whi(hszwyvjpq, hszwyvjpq);
  
  
  // Multi-driven assignments
  assign hszwyvjpq = 'bx1z;
  assign txkk = hszwyvjpq;
  assign txkk = 'bzzx11;
  assign hszwyvjpq = hszwyvjpq;
endmodule: md

module zc (output logic [4:2] yqsvski, inout supply1 logic [4:3] bllex [3:2][0:1][2:0], input bit [4:1][4:4] entxm);
  not u(yqsvski, s);
  // warning: implicit conversion of port connection truncates from 3 to 1 bits
  //   logic [4:2] yqsvski -> logic yqsvski
  
  or euscorfvvg(s, didynphepj, msteqxsawa);
  
  ubbml yt(.e(s));
  // warning: implicit conversion of port connection expands from 1 to 4 bits
  //   wire logic s -> supply1 logic [4:3][3:2] e
  
  or fgqmjic(ytugsfppu, sxwrpkud, entxm);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  // warning: implicit conversion changes possible bit states from 2-state to 4-state
  //   bit [4:1][4:4] entxm -> logic entxm
  
  
  // Multi-driven assignments
  assign bllex = '{'{'{'{'bx,'b0},'{'b00z,'bx},'{'b1,'bxx0x}},'{'bz00,'{'b0,'b1},'{'bz,'bz}}},'{'{'bxxz11,'b01,'b0z},'{'bzz1,'bxz,'{'b100x1,'bx0}}}};
  assign sxwrpkud = s;
  assign msteqxsawa = msteqxsawa;
endmodule: zc



// Seed after: 1633540065028567560,1156991403416479137
