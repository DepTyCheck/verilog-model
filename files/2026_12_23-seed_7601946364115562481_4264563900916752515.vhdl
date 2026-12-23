-- Seed: 7601946364115562481,4264563900916752515

entity ddsben is
  port (oz : out string(4 downto 3); suff : out integer; uwpsmrvght : linkage real; sbvabaxyvd : buffer bit);
end ddsben;

architecture yfgcersbky of ddsben is
  
begin
  -- Single-driven assignments
  sbvabaxyvd <= sbvabaxyvd;
  suff <= suff;
end yfgcersbky;

library ieee;
use ieee.std_logic_1164.all;

entity ypwenvvcyz is
  port (kbtikafddi : inout real; e : buffer std_logic_vector(0 downto 2));
end ypwenvvcyz;

architecture yjzguukpxi of ypwenvvcyz is
  signal l : bit;
  signal d : real;
  signal eyt : integer;
  signal smqqyxrg : string(4 downto 3);
  signal jj : bit;
  signal jdggl : real;
  signal slsmkh : integer;
  signal aokeayz : string(4 downto 3);
begin
  dhg : entity work.ddsben
    port map (oz => aokeayz, suff => slsmkh, uwpsmrvght => jdggl, sbvabaxyvd => jj);
  xudb : entity work.ddsben
    port map (oz => smqqyxrg, suff => eyt, uwpsmrvght => d, sbvabaxyvd => l);
  
  -- Single-driven assignments
  kbtikafddi <= d;
  
  -- Multi-driven assignments
  e <= (others => '0');
  e <= "";
  e <= e;
  e <= "";
end yjzguukpxi;

library ieee;
use ieee.std_logic_1164.all;

entity bghfveyo is
  port (nmzgp : linkage std_logic_vector(3 to 4); lpmcmzc : in time; de : buffer time);
end bghfveyo;

architecture lmherpp of bghfveyo is
  signal cmgtdff : bit;
  signal umwyfy : real;
  signal ubvecjewkn : integer;
  signal obeglxx : string(4 downto 3);
begin
  yyuxg : entity work.ddsben
    port map (oz => obeglxx, suff => ubvecjewkn, uwpsmrvght => umwyfy, sbvabaxyvd => cmgtdff);
  
  -- Single-driven assignments
  de <= 1 hr;
end lmherpp;



-- Seed after: 5776008768110696711,4264563900916752515
