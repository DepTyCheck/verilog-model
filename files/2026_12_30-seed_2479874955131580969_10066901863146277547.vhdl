-- Seed: 2479874955131580969,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity kbpn is
  port (a : in std_logic; tcjrthrt : out string(1 to 2); eemgaps : buffer std_logic);
end kbpn;

architecture qov of kbpn is
  
begin
  -- Single-driven assignments
  tcjrthrt <= ('z', 'i');
  
  -- Multi-driven assignments
  eemgaps <= 'Z';
  eemgaps <= eemgaps;
  eemgaps <= '-';
  eemgaps <= '-';
end qov;

entity hf is
  port (v : inout time; wwjc : buffer integer; tuxcyhi : linkage bit; lu : out time);
end hf;

library ieee;
use ieee.std_logic_1164.all;

architecture xugdzhxqg of hf is
  signal bk : string(1 to 2);
  signal rxoywb : string(1 to 2);
  signal wijctktj : std_logic;
  signal wbuyjwfjmb : string(1 to 2);
  signal hmbkfl : std_logic;
begin
  irvwaoz : entity work.kbpn
    port map (a => hmbkfl, tcjrthrt => wbuyjwfjmb, eemgaps => hmbkfl);
  irjyu : entity work.kbpn
    port map (a => wijctktj, tcjrthrt => rxoywb, eemgaps => hmbkfl);
  rmh : entity work.kbpn
    port map (a => hmbkfl, tcjrthrt => bk, eemgaps => hmbkfl);
  
  -- Single-driven assignments
  v <= v;
  wwjc <= 16#FDD#;
  lu <= 2#1_0# ns;
  
  -- Multi-driven assignments
  hmbkfl <= wijctktj;
  hmbkfl <= hmbkfl;
  hmbkfl <= hmbkfl;
  hmbkfl <= hmbkfl;
end xugdzhxqg;

entity mrhe is
  port (ysdopjoeyn : in real_vector(1 downto 3));
end mrhe;

architecture eb of mrhe is
  
begin
  
end eb;



-- Seed after: 6635822158902600473,10066901863146277547
