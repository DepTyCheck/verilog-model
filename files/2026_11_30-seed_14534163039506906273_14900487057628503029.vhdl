-- Seed: 14534163039506906273,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity kkt is
  port (vgfzllhr : buffer std_logic_vector(0 to 1));
end kkt;

architecture donvr of kkt is
  
begin
  -- Multi-driven assignments
  vgfzllhr <= ('W', 'Z');
end donvr;

library ieee;
use ieee.std_logic_1164.all;

entity ixwzkuz is
  port (tbysvr : in integer; olpqieebxx : inout std_logic_vector(2 to 2); ea : inout std_logic; wffxmctm : inout integer);
end ixwzkuz;

architecture psxaen of ixwzkuz is
  
begin
  -- Single-driven assignments
  wffxmctm <= wffxmctm;
end psxaen;

library ieee;
use ieee.std_logic_1164.all;

entity bfdqdztgr is
  port (zx : inout std_logic_vector(4 to 2));
end bfdqdztgr;

library ieee;
use ieee.std_logic_1164.all;

architecture cebktded of bfdqdztgr is
  signal mjebnkzmd : std_logic_vector(0 to 1);
  signal lawodlnh : std_logic_vector(0 to 1);
  signal aefeslns : std_logic_vector(0 to 1);
  signal hsdkcif : integer;
  signal p : std_logic;
  signal bmtnawvyfs : std_logic_vector(2 to 2);
  signal qde : integer;
begin
  ut : entity work.ixwzkuz
    port map (tbysvr => qde, olpqieebxx => bmtnawvyfs, ea => p, wffxmctm => hsdkcif);
  gct : entity work.kkt
    port map (vgfzllhr => aefeslns);
  qqxakfvwxt : entity work.kkt
    port map (vgfzllhr => lawodlnh);
  eiojnitfqz : entity work.kkt
    port map (vgfzllhr => mjebnkzmd);
  
  -- Single-driven assignments
  qde <= 1_3_0;
  
  -- Multi-driven assignments
  lawodlnh <= ('U', '0');
end cebktded;



-- Seed after: 17677828120016387571,14900487057628503029
