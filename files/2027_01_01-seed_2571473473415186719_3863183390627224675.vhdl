-- Seed: 2571473473415186719,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity oosp is
  port (xtti : in time; klqxwzlb : buffer std_logic_vector(2 to 2));
end oosp;

architecture lqomnzojk of oosp is
  
begin
  -- Multi-driven assignments
  klqxwzlb <= "H";
  klqxwzlb <= klqxwzlb;
end lqomnzojk;

library ieee;
use ieee.std_logic_1164.all;

entity ppsukvzlo is
  port (izmzrqt : out std_logic_vector(0 to 1); tt : linkage std_logic_vector(4 to 0); sfqbpquaa : in time);
end ppsukvzlo;

library ieee;
use ieee.std_logic_1164.all;

architecture qpjufvs of ppsukvzlo is
  signal rkjfllsut : time;
  signal fhuquqkcz : time;
  signal rzk : std_logic_vector(2 to 2);
  signal ssve : time;
begin
  kxpakvjwf : entity work.oosp
    port map (xtti => ssve, klqxwzlb => rzk);
  cylixstirb : entity work.oosp
    port map (xtti => fhuquqkcz, klqxwzlb => rzk);
  fusrqq : entity work.oosp
    port map (xtti => rkjfllsut, klqxwzlb => rzk);
  
  -- Single-driven assignments
  rkjfllsut <= 16#38265.3_6# fs;
  fhuquqkcz <= 3214 ms;
  ssve <= sfqbpquaa;
  
  -- Multi-driven assignments
  izmzrqt <= "HX";
end qpjufvs;

entity yhtjhkxmrx is
  port (vifzn : linkage character);
end yhtjhkxmrx;

library ieee;
use ieee.std_logic_1164.all;

architecture qvcomjph of yhtjhkxmrx is
  signal oviq : std_logic_vector(2 to 2);
  signal bbfoieuovm : time;
begin
  z : entity work.oosp
    port map (xtti => bbfoieuovm, klqxwzlb => oviq);
  
  -- Single-driven assignments
  bbfoieuovm <= 16#C7176# us;
end qvcomjph;



-- Seed after: 7201444767122031968,3863183390627224675
