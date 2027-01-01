-- Seed: 7538319637072892187,3863183390627224675

entity cwh is
  port (hv : linkage integer_vector(2 downto 1); acxuwdgzc : in integer; tuunrkkvq : out time);
end cwh;

architecture s of cwh is
  
begin
  
end s;

library ieee;
use ieee.std_logic_1164.all;

entity abx is
  port (ycop : out integer; srnwaq : buffer std_logic_vector(4 to 1); dehttgc : buffer time; zwio : inout std_logic);
end abx;

architecture fbbznohfro of abx is
  signal gewhgj : integer;
  signal jffxhhcht : integer_vector(2 downto 1);
  signal ixgsexp : time;
  signal kbryzt : integer;
  signal scrdaoh : integer_vector(2 downto 1);
  signal ucinyqqfq : time;
  signal asqjobjv : integer;
  signal bfz : integer_vector(2 downto 1);
begin
  zosrh : entity work.cwh
    port map (hv => bfz, acxuwdgzc => asqjobjv, tuunrkkvq => ucinyqqfq);
  ootcrlupy : entity work.cwh
    port map (hv => scrdaoh, acxuwdgzc => kbryzt, tuunrkkvq => ixgsexp);
  isqkwdxklj : entity work.cwh
    port map (hv => jffxhhcht, acxuwdgzc => gewhgj, tuunrkkvq => dehttgc);
  
  -- Single-driven assignments
  ycop <= ycop;
  kbryzt <= ycop;
  asqjobjv <= 314;
end fbbznohfro;

library ieee;
use ieee.std_logic_1164.all;

entity zevg is
  port (vhenevazn : buffer std_logic_vector(2 downto 0); xbkrdnnyu : buffer std_logic_vector(3 to 2); pzzktgmn : buffer bit; ery : buffer std_logic);
end zevg;

architecture vfhwfdkws of zevg is
  signal bmhsyqc : time;
  signal iesmsmvqc : integer;
  signal iqzvnfwsos : integer_vector(2 downto 1);
  signal u : time;
  signal ab : integer;
begin
  uofa : entity work.abx
    port map (ycop => ab, srnwaq => xbkrdnnyu, dehttgc => u, zwio => ery);
  igbgtedpu : entity work.cwh
    port map (hv => iqzvnfwsos, acxuwdgzc => iesmsmvqc, tuunrkkvq => bmhsyqc);
  
  -- Single-driven assignments
  pzzktgmn <= pzzktgmn;
  iesmsmvqc <= 8#2254#;
  
  -- Multi-driven assignments
  ery <= 'U';
end vfhwfdkws;



-- Seed after: 1290242142798276508,3863183390627224675
