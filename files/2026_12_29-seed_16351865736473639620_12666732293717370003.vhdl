-- Seed: 16351865736473639620,12666732293717370003

entity xnrac is
  port (bapkvr : in bit);
end xnrac;

architecture uykxnr of xnrac is
  
begin
  
end uykxnr;

library ieee;
use ieee.std_logic_1164.all;

entity fbtym is
  port (ushlal : buffer std_logic_vector(2 to 1));
end fbtym;

architecture ru of fbtym is
  signal jiy : bit;
  signal dctaqdp : bit;
  signal lhnnlk : bit;
begin
  lb : entity work.xnrac
    port map (bapkvr => lhnnlk);
  ivffc : entity work.xnrac
    port map (bapkvr => dctaqdp);
  onurrst : entity work.xnrac
    port map (bapkvr => lhnnlk);
  niuxl : entity work.xnrac
    port map (bapkvr => jiy);
  
  -- Single-driven assignments
  dctaqdp <= '0';
  jiy <= '1';
  lhnnlk <= lhnnlk;
  
  -- Multi-driven assignments
  ushlal <= ushlal;
  ushlal <= "";
  ushlal <= (others => '0');
end ru;

library ieee;
use ieee.std_logic_1164.all;

entity eg is
  port (hskujyrszz : linkage std_logic; bqzxg : inout integer; wuactb : in time_vector(3 downto 3));
end eg;

library ieee;
use ieee.std_logic_1164.all;

architecture cdg of eg is
  signal tm : bit;
  signal wcgkostxhg : bit;
  signal mg : std_logic_vector(2 to 1);
begin
  edv : entity work.fbtym
    port map (ushlal => mg);
  p : entity work.xnrac
    port map (bapkvr => wcgkostxhg);
  hox : entity work.xnrac
    port map (bapkvr => tm);
  glihtoa : entity work.fbtym
    port map (ushlal => mg);
  
  -- Single-driven assignments
  tm <= wcgkostxhg;
  wcgkostxhg <= wcgkostxhg;
  bqzxg <= bqzxg;
  
  -- Multi-driven assignments
  mg <= mg;
end cdg;

entity dgfukodv is
  port (uqx : in real; xw : inout time);
end dgfukodv;

library ieee;
use ieee.std_logic_1164.all;

architecture diw of dgfukodv is
  signal irwp : time_vector(3 downto 3);
  signal uajdaroig : integer;
  signal vtdxwc : time_vector(3 downto 3);
  signal jthwrja : integer;
  signal adlepn : std_logic;
begin
  iiuvihvyn : entity work.eg
    port map (hskujyrszz => adlepn, bqzxg => jthwrja, wuactb => vtdxwc);
  fpklqi : entity work.eg
    port map (hskujyrszz => adlepn, bqzxg => uajdaroig, wuactb => irwp);
  
  -- Single-driven assignments
  irwp <= vtdxwc;
  vtdxwc <= vtdxwc;
  xw <= xw;
  
  -- Multi-driven assignments
  adlepn <= '-';
  adlepn <= 'W';
  adlepn <= '-';
  adlepn <= adlepn;
end diw;



-- Seed after: 7504887254020933232,12666732293717370003
