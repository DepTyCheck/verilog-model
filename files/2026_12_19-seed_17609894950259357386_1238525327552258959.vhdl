-- Seed: 17609894950259357386,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity ctntagwums is
  port (zgexywt : in std_logic_vector(0 to 2); wr : inout real; hl : linkage character; leuui : buffer std_logic_vector(0 to 4));
end ctntagwums;

architecture t of ctntagwums is
  
begin
  -- Multi-driven assignments
  leuui <= "0UWLZ";
  leuui <= ('Z', '1', 'W', 'W', 'Z');
  leuui <= ('X', '1', 'H', 'X', 'Z');
end t;

library ieee;
use ieee.std_logic_1164.all;

entity ifzfeh is
  port (sqhbimhl : out real; cfoxpxpkl : buffer std_logic; l : out time; rc : buffer std_logic_vector(4 downto 2));
end ifzfeh;

library ieee;
use ieee.std_logic_1164.all;

architecture dbt of ifzfeh is
  signal fdwio : character;
  signal ysdbiajbz : real;
  signal dcfz : character;
  signal sb : character;
  signal fuxnbu : real;
  signal r : std_logic_vector(0 to 4);
  signal mijadnmrx : character;
  signal ncvl : real;
  signal yuprlcfxu : std_logic_vector(0 to 2);
begin
  ujkr : entity work.ctntagwums
    port map (zgexywt => yuprlcfxu, wr => ncvl, hl => mijadnmrx, leuui => r);
  bxcw : entity work.ctntagwums
    port map (zgexywt => rc, wr => fuxnbu, hl => sb, leuui => r);
  jffgzftg : entity work.ctntagwums
    port map (zgexywt => rc, wr => sqhbimhl, hl => dcfz, leuui => r);
  emjk : entity work.ctntagwums
    port map (zgexywt => rc, wr => ysdbiajbz, hl => fdwio, leuui => r);
  
  -- Single-driven assignments
  l <= l;
end dbt;



-- Seed after: 5180142863553127387,1238525327552258959
