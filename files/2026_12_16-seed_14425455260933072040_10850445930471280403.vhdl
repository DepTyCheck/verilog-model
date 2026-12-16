-- Seed: 14425455260933072040,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity nwykmx is
  port (xzooaonzi : in real; ryueoyizyk : out std_logic_vector(3 downto 3); bhzr : inout real; r : out severity_level);
end nwykmx;

architecture wwo of nwykmx is
  
begin
  -- Single-driven assignments
  r <= FAILURE;
  bhzr <= 16#D_7.39F#;
end wwo;

entity igllofov is
  port (doaqtlku : inout integer);
end igllofov;

library ieee;
use ieee.std_logic_1164.all;

architecture ctuotmvakc of igllofov is
  signal yfkjilqg : severity_level;
  signal meuvkyfbgc : real;
  signal ixqnqs : std_logic_vector(3 downto 3);
  signal oghwzuqpp : severity_level;
  signal txaml : real;
  signal buepmhdrxm : std_logic_vector(3 downto 3);
  signal cymivmy : real;
begin
  qtygee : entity work.nwykmx
    port map (xzooaonzi => cymivmy, ryueoyizyk => buepmhdrxm, bhzr => txaml, r => oghwzuqpp);
  q : entity work.nwykmx
    port map (xzooaonzi => cymivmy, ryueoyizyk => ixqnqs, bhzr => meuvkyfbgc, r => yfkjilqg);
  
  -- Multi-driven assignments
  ixqnqs <= buepmhdrxm;
  buepmhdrxm <= "0";
  buepmhdrxm <= buepmhdrxm;
  ixqnqs <= (others => '-');
end ctuotmvakc;

library ieee;
use ieee.std_logic_1164.all;

entity azdr is
  port (cmyudbuo : out integer; jxthcft : in bit_vector(0 to 4); voorkeipoz : buffer std_logic_vector(4 to 0); nvvl : inout std_logic_vector(4 to 1));
end azdr;

architecture lughjkdvpx of azdr is
  signal oyeyzrhrmc : integer;
begin
  jbzhen : entity work.igllofov
    port map (doaqtlku => oyeyzrhrmc);
  
  -- Single-driven assignments
  cmyudbuo <= 2040;
  
  -- Multi-driven assignments
  nvvl <= nvvl;
  nvvl <= nvvl;
end lughjkdvpx;



-- Seed after: 13436426372594049517,10850445930471280403
