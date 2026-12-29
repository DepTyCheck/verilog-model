-- Seed: 9174404078223737612,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity hjv is
  port ( dcqovdrmf : buffer std_logic_vector(2 to 0)
  ; vdoqcukabo : inout std_logic_vector(1 to 2)
  ; szjjns : inout real_vector(3 downto 3)
  ; mkrtfn : in time
  );
end hjv;

architecture brywofaxlc of hjv is
  
begin
  -- Single-driven assignments
  szjjns <= (others => 4.0);
end brywofaxlc;

entity tj is
  port (zqflac : buffer real; m : out boolean_vector(3 downto 0); qeukll : out bit);
end tj;

library ieee;
use ieee.std_logic_1164.all;

architecture ktzdik of tj is
  signal yyqwseq : time;
  signal fzisorwya : real_vector(3 downto 3);
  signal mpxobpru : std_logic_vector(1 to 2);
  signal koaamfplqi : real_vector(3 downto 3);
  signal twbdvt : std_logic_vector(1 to 2);
  signal euigmmet : std_logic_vector(2 to 0);
  signal ivanrxik : real_vector(3 downto 3);
  signal uexfobvtk : std_logic_vector(2 to 0);
  signal gxz : time;
  signal ogmzjmjv : real_vector(3 downto 3);
  signal ndjr : std_logic_vector(1 to 2);
  signal imagf : std_logic_vector(2 to 0);
begin
  gahuqbrnpx : entity work.hjv
    port map (dcqovdrmf => imagf, vdoqcukabo => ndjr, szjjns => ogmzjmjv, mkrtfn => gxz);
  vadyg : entity work.hjv
    port map (dcqovdrmf => uexfobvtk, vdoqcukabo => ndjr, szjjns => ivanrxik, mkrtfn => gxz);
  xgmtm : entity work.hjv
    port map (dcqovdrmf => euigmmet, vdoqcukabo => twbdvt, szjjns => koaamfplqi, mkrtfn => gxz);
  xzlzoftspe : entity work.hjv
    port map (dcqovdrmf => imagf, vdoqcukabo => mpxobpru, szjjns => fzisorwya, mkrtfn => yyqwseq);
  
  -- Single-driven assignments
  m <= m;
  yyqwseq <= gxz;
  qeukll <= '0';
end ktzdik;

entity x is
  port (umnprx : inout real; kxpm : out real);
end x;

library ieee;
use ieee.std_logic_1164.all;

architecture ws of x is
  signal sudnqjnj : time;
  signal yfwdolsak : real_vector(3 downto 3);
  signal i : std_logic_vector(1 to 2);
  signal fu : std_logic_vector(2 to 0);
begin
  ktzif : entity work.hjv
    port map (dcqovdrmf => fu, vdoqcukabo => i, szjjns => yfwdolsak, mkrtfn => sudnqjnj);
end ws;

entity icrai is
  port (pssujop : inout integer_vector(2 downto 2); zuw : linkage time; bkebafetj : in integer; r : linkage integer);
end icrai;

library ieee;
use ieee.std_logic_1164.all;

architecture bnagresw of icrai is
  signal galtakwolt : time;
  signal shgbk : real_vector(3 downto 3);
  signal vtzot : std_logic_vector(1 to 2);
  signal xtwowe : std_logic_vector(2 to 0);
  signal uhkeh : bit;
  signal cdbs : boolean_vector(3 downto 0);
  signal gsjpeco : real;
  signal uwfhmzg : time;
  signal cdwegjpx : real_vector(3 downto 3);
  signal hiastzmh : std_logic_vector(1 to 2);
  signal kjke : std_logic_vector(2 to 0);
begin
  ljjrjpm : entity work.hjv
    port map (dcqovdrmf => kjke, vdoqcukabo => hiastzmh, szjjns => cdwegjpx, mkrtfn => uwfhmzg);
  gwyloasm : entity work.tj
    port map (zqflac => gsjpeco, m => cdbs, qeukll => uhkeh);
  obcsympub : entity work.hjv
    port map (dcqovdrmf => xtwowe, vdoqcukabo => vtzot, szjjns => shgbk, mkrtfn => galtakwolt);
  
  -- Single-driven assignments
  uwfhmzg <= uwfhmzg;
  galtakwolt <= 0_2_2_4_3.02443 fs;
  pssujop <= pssujop;
  
  -- Multi-driven assignments
  kjke <= kjke;
end bnagresw;



-- Seed after: 5953980272457100901,12666732293717370003
