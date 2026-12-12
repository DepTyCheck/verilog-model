-- Seed: 12312439630264857759,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity yjjxnxj is
  port (ptmru : buffer integer; hxurkx : linkage std_logic_vector(0 to 4); dwnlimgk : inout integer);
end yjjxnxj;

architecture ksix of yjjxnxj is
  
begin
  -- Single-driven assignments
  ptmru <= dwnlimgk;
  dwnlimgk <= dwnlimgk;
end ksix;

library ieee;
use ieee.std_logic_1164.all;

entity gn is
  port (djof : inout real; w : buffer std_logic; mychh : inout integer);
end gn;

library ieee;
use ieee.std_logic_1164.all;

architecture icdmikb of gn is
  signal lms : std_logic_vector(0 to 4);
  signal kj : integer;
begin
  zmaipfbp : entity work.yjjxnxj
    port map (ptmru => kj, hxurkx => lms, dwnlimgk => mychh);
  
  -- Multi-driven assignments
  w <= '1';
  lms <= lms;
  w <= w;
end icdmikb;

entity lpdqdt is
  port (suoccqwfsu : inout integer);
end lpdqdt;

library ieee;
use ieee.std_logic_1164.all;

architecture fd of lpdqdt is
  signal gxvzd : std_logic_vector(0 to 4);
  signal uqkihxbieo : integer;
  signal gnqezyzel : integer;
  signal ee : std_logic_vector(0 to 4);
  signal evkfkejk : integer;
begin
  l : entity work.yjjxnxj
    port map (ptmru => evkfkejk, hxurkx => ee, dwnlimgk => gnqezyzel);
  grt : entity work.yjjxnxj
    port map (ptmru => uqkihxbieo, hxurkx => gxvzd, dwnlimgk => suoccqwfsu);
end fd;



-- Seed after: 9655897856433839766,17697310114287463407
