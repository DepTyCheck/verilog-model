-- Seed: 14540412667705692607,4264563900916752515

entity spzm is
  port (seqwoqbky : buffer time; umxxycynd : out time; xq : out real_vector(0 downto 1));
end spzm;

architecture mpkoqwyalb of spzm is
  
begin
  -- Single-driven assignments
  seqwoqbky <= umxxycynd;
  umxxycynd <= umxxycynd;
  xq <= xq;
end mpkoqwyalb;

library ieee;
use ieee.std_logic_1164.all;

entity xwawkgnt is
  port (xcoyisj : out integer_vector(1 downto 1); lx : buffer std_logic; o : buffer character);
end xwawkgnt;

architecture cs of xwawkgnt is
  signal ygdbldct : real_vector(0 downto 1);
  signal imrlty : time;
  signal spmdoj : time;
  signal hotxdwzx : real_vector(0 downto 1);
  signal scaoodh : time;
  signal w : time;
begin
  yjlketx : entity work.spzm
    port map (seqwoqbky => w, umxxycynd => scaoodh, xq => hotxdwzx);
  hoakvjhh : entity work.spzm
    port map (seqwoqbky => spmdoj, umxxycynd => imrlty, xq => ygdbldct);
  
  -- Single-driven assignments
  o <= 'l';
  xcoyisj <= xcoyisj;
  
  -- Multi-driven assignments
  lx <= lx;
end cs;

entity f is
  port (offjxt : out time_vector(3 downto 2));
end f;

library ieee;
use ieee.std_logic_1164.all;

architecture qderr of f is
  signal xx : character;
  signal crmret : std_logic;
  signal xdbamn : integer_vector(1 downto 1);
  signal gdi : character;
  signal lcpg : std_logic;
  signal jhxl : integer_vector(1 downto 1);
  signal hvkzqe : real_vector(0 downto 1);
  signal tmproknfl : time;
  signal gjb : time;
  signal utwfvcmclc : real_vector(0 downto 1);
  signal oqtfno : time;
  signal lmzhcs : time;
begin
  cyzk : entity work.spzm
    port map (seqwoqbky => lmzhcs, umxxycynd => oqtfno, xq => utwfvcmclc);
  xw : entity work.spzm
    port map (seqwoqbky => gjb, umxxycynd => tmproknfl, xq => hvkzqe);
  lfrn : entity work.xwawkgnt
    port map (xcoyisj => jhxl, lx => lcpg, o => gdi);
  ppj : entity work.xwawkgnt
    port map (xcoyisj => xdbamn, lx => crmret, o => xx);
  
  -- Single-driven assignments
  offjxt <= (2_4_0_2_3.0313 ms, 2#1# us);
  
  -- Multi-driven assignments
  crmret <= '1';
end qderr;



-- Seed after: 13972796279101193002,4264563900916752515
