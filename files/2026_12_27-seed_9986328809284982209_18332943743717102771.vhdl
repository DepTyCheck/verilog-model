-- Seed: 9986328809284982209,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity obfprdkq is
  port (ezexevrsb : out bit_vector(3 to 4); fcjqpra : in integer_vector(2 to 4); ozubmfjhrz : buffer std_logic_vector(2 to 4));
end obfprdkq;

architecture ezybeebdnd of obfprdkq is
  
begin
  -- Single-driven assignments
  ezexevrsb <= ezexevrsb;
  
  -- Multi-driven assignments
  ozubmfjhrz <= ozubmfjhrz;
end ezybeebdnd;

library ieee;
use ieee.std_logic_1164.all;

entity gq is
  port (asw : buffer time; gdqsjavzt : buffer std_logic_vector(4 downto 2); qufwdnt : inout time);
end gq;

library ieee;
use ieee.std_logic_1164.all;

architecture zxxpntq of gq is
  signal crukcxleim : std_logic_vector(2 to 4);
  signal ap : integer_vector(2 to 4);
  signal ul : bit_vector(3 to 4);
  signal kgei : std_logic_vector(2 to 4);
  signal fyeehtffit : bit_vector(3 to 4);
  signal llvqe : integer_vector(2 to 4);
  signal ldotghisa : bit_vector(3 to 4);
begin
  nkingtg : entity work.obfprdkq
    port map (ezexevrsb => ldotghisa, fcjqpra => llvqe, ozubmfjhrz => gdqsjavzt);
  lfdj : entity work.obfprdkq
    port map (ezexevrsb => fyeehtffit, fcjqpra => llvqe, ozubmfjhrz => kgei);
  jgxlp : entity work.obfprdkq
    port map (ezexevrsb => ul, fcjqpra => ap, ozubmfjhrz => crukcxleim);
  
  -- Single-driven assignments
  asw <= 4 min;
  llvqe <= (2#0_1_0_0_0#, 2#1_1_1_1_1#, 144);
  qufwdnt <= qufwdnt;
end zxxpntq;



-- Seed after: 15417880877064664562,18332943743717102771
