-- Seed: 8836969736580316466,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity qhltik is
  port (qgubatatte : inout std_logic_vector(3 to 3); sami : out real; spop : buffer time; kchcastzq : out std_logic_vector(4 to 1));
end qhltik;

architecture ts of qhltik is
  
begin
  -- Single-driven assignments
  spop <= 2#0_1_1_0.1# ns;
  sami <= 8#6_0_1.243#;
  
  -- Multi-driven assignments
  kchcastzq <= kchcastzq;
  kchcastzq <= kchcastzq;
end ts;

library ieee;
use ieee.std_logic_1164.all;

entity dkwk is
  port ( lyfytbgeax : linkage std_logic_vector(0 downto 0)
  ; yubjo : out string(4 downto 5)
  ; qcmxrojx : buffer std_logic_vector(1 downto 0)
  ; wfmvfr : buffer bit
  );
end dkwk;

library ieee;
use ieee.std_logic_1164.all;

architecture kevgnmm of dkwk is
  signal ugolqusq : std_logic_vector(4 to 1);
  signal ggmf : time;
  signal wbhq : real;
  signal bhm : std_logic_vector(4 to 1);
  signal l : time;
  signal mgrbgja : real;
  signal s : std_logic_vector(3 to 3);
begin
  xtckf : entity work.qhltik
    port map (qgubatatte => s, sami => mgrbgja, spop => l, kchcastzq => bhm);
  huutuc : entity work.qhltik
    port map (qgubatatte => s, sami => wbhq, spop => ggmf, kchcastzq => ugolqusq);
  
  -- Multi-driven assignments
  qcmxrojx <= qcmxrojx;
  s <= "H";
end kevgnmm;



-- Seed after: 10268945137496457557,14388069477362555709
