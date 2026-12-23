-- Seed: 4548561105237104154,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity nvau is
  port (dptfgnqqw : in time; doxft : out std_logic_vector(1 downto 0); jvdiuns : buffer bit_vector(2 to 2));
end nvau;

architecture shv of nvau is
  
begin
  -- Single-driven assignments
  jvdiuns <= jvdiuns;
  
  -- Multi-driven assignments
  doxft <= ('L', '0');
  doxft <= ('U', '1');
  doxft <= doxft;
end shv;

entity zeosum is
  port (mvqbxop : in real; umch : inout real);
end zeosum;

library ieee;
use ieee.std_logic_1164.all;

architecture tntod of zeosum is
  signal ptdvrpu : bit_vector(2 to 2);
  signal ctteodm : std_logic_vector(1 downto 0);
  signal uhnc : bit_vector(2 to 2);
  signal xjlgthvdic : bit_vector(2 to 2);
  signal mazib : time;
  signal rabqnsikg : bit_vector(2 to 2);
  signal gygaunn : std_logic_vector(1 downto 0);
  signal xgbvl : time;
begin
  coxolufg : entity work.nvau
    port map (dptfgnqqw => xgbvl, doxft => gygaunn, jvdiuns => rabqnsikg);
  zbpujc : entity work.nvau
    port map (dptfgnqqw => mazib, doxft => gygaunn, jvdiuns => xjlgthvdic);
  kjenxvfd : entity work.nvau
    port map (dptfgnqqw => mazib, doxft => gygaunn, jvdiuns => uhnc);
  aeshcqdhxx : entity work.nvau
    port map (dptfgnqqw => xgbvl, doxft => ctteodm, jvdiuns => ptdvrpu);
  
  -- Single-driven assignments
  xgbvl <= 2#0.1_0_0# fs;
  umch <= 41031.2_3_4_2;
end tntod;



-- Seed after: 9379975976019831301,4264563900916752515
