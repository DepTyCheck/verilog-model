-- Seed: 7175389075728511849,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity ilgc is
  port (m : inout std_logic_vector(2 to 2); lll : in bit_vector(2 to 1); uaa : inout integer; hqwua : inout boolean);
end ilgc;

architecture opqak of ilgc is
  
begin
  -- Single-driven assignments
  hqwua <= hqwua;
  uaa <= 3_3_4_4_3;
  
  -- Multi-driven assignments
  m <= (others => 'H');
  m <= "L";
  m <= m;
  m <= "H";
end opqak;

entity tuy is
  port (tthrew : linkage severity_level);
end tuy;

library ieee;
use ieee.std_logic_1164.all;

architecture kkjzqfi of tuy is
  signal kxyoxchtc : boolean;
  signal yugvmmzifd : integer;
  signal osyi : boolean;
  signal moga : integer;
  signal l : boolean;
  signal oomaljrm : integer;
  signal m : bit_vector(2 to 1);
  signal udfgu : std_logic_vector(2 to 2);
begin
  azcrqiomf : entity work.ilgc
    port map (m => udfgu, lll => m, uaa => oomaljrm, hqwua => l);
  juggadtc : entity work.ilgc
    port map (m => udfgu, lll => m, uaa => moga, hqwua => osyi);
  nkim : entity work.ilgc
    port map (m => udfgu, lll => m, uaa => yugvmmzifd, hqwua => kxyoxchtc);
  
  -- Single-driven assignments
  m <= (others => '0');
  
  -- Multi-driven assignments
  udfgu <= udfgu;
  udfgu <= udfgu;
  udfgu <= (others => 'X');
end kkjzqfi;

entity pcnfvwpokg is
  port (vktjbbc : inout real_vector(4 to 1); jaisyd : out time; m : buffer integer; ijlovjmyfl : out integer_vector(0 to 3));
end pcnfvwpokg;

library ieee;
use ieee.std_logic_1164.all;

architecture tovg of pcnfvwpokg is
  signal agixsld : boolean;
  signal dlmirtu : bit_vector(2 to 1);
  signal ypyrd : boolean;
  signal umiwj : integer;
  signal neulraubt : std_logic_vector(2 to 2);
  signal r : boolean;
  signal ppzscnuer : integer;
  signal leenu : bit_vector(2 to 1);
  signal mdlkzin : std_logic_vector(2 to 2);
begin
  ftsgsnhw : entity work.ilgc
    port map (m => mdlkzin, lll => leenu, uaa => ppzscnuer, hqwua => r);
  efpi : entity work.ilgc
    port map (m => neulraubt, lll => leenu, uaa => umiwj, hqwua => ypyrd);
  tddjzme : entity work.ilgc
    port map (m => mdlkzin, lll => dlmirtu, uaa => m, hqwua => agixsld);
  
  -- Single-driven assignments
  vktjbbc <= (others => 0.0);
  leenu <= (others => '0');
  jaisyd <= jaisyd;
  ijlovjmyfl <= (4_0_0_3, 3, 2_1_3_2_1, 16#A33#);
  dlmirtu <= dlmirtu;
  
  -- Multi-driven assignments
  mdlkzin <= "L";
  mdlkzin <= "1";
  mdlkzin <= mdlkzin;
  mdlkzin <= neulraubt;
end tovg;

library ieee;
use ieee.std_logic_1164.all;

entity quihptbsvp is
  port (xvwjr : buffer std_logic_vector(4 downto 2); ntimtgjd : out real; arvwhemtlz : linkage boolean; gteplptp : in real);
end quihptbsvp;

library ieee;
use ieee.std_logic_1164.all;

architecture lpmsvqn of quihptbsvp is
  signal dncr : severity_level;
  signal seuxw : severity_level;
  signal qiqtf : boolean;
  signal uve : integer;
  signal mhrrgii : bit_vector(2 to 1);
  signal ocruvxn : std_logic_vector(2 to 2);
  signal b : integer_vector(0 to 3);
  signal cmeloazqg : integer;
  signal u : time;
  signal hwfrftq : real_vector(4 to 1);
begin
  fzccxsid : entity work.pcnfvwpokg
    port map (vktjbbc => hwfrftq, jaisyd => u, m => cmeloazqg, ijlovjmyfl => b);
  n : entity work.ilgc
    port map (m => ocruvxn, lll => mhrrgii, uaa => uve, hqwua => qiqtf);
  jyzfwikaqx : entity work.tuy
    port map (tthrew => seuxw);
  rphyiljv : entity work.tuy
    port map (tthrew => dncr);
  
  -- Single-driven assignments
  ntimtgjd <= gteplptp;
  mhrrgii <= (others => '0');
end lpmsvqn;



-- Seed after: 13506421610074489201,5146137579538277371
