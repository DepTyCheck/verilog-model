-- Seed: 16681278601861626860,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity sf is
  port (yku : linkage std_logic; xntwjlyu : buffer std_logic; bvob : inout boolean; bjcgsmz : inout std_logic);
end sf;

architecture ncrgzjheh of sf is
  
begin
  -- Single-driven assignments
  bvob <= bvob;
  
  -- Multi-driven assignments
  bjcgsmz <= bjcgsmz;
  bjcgsmz <= 'H';
  bjcgsmz <= 'L';
end ncrgzjheh;

library ieee;
use ieee.std_logic_1164.all;

entity bnkc is
  port (hdipxhc : buffer std_logic; dspewwq : out time);
end bnkc;

library ieee;
use ieee.std_logic_1164.all;

architecture zd of bnkc is
  signal kfy : std_logic;
  signal bpzih : boolean;
  signal nxylg : std_logic;
  signal ow : std_logic;
  signal euwcbejq : boolean;
  signal jjgqvyz : std_logic;
  signal sz : std_logic;
  signal ra : boolean;
  signal slkljdyr : std_logic;
  signal uzfekzlzzc : boolean;
begin
  zs : entity work.sf
    port map (yku => hdipxhc, xntwjlyu => hdipxhc, bvob => uzfekzlzzc, bjcgsmz => slkljdyr);
  jqsutkp : entity work.sf
    port map (yku => slkljdyr, xntwjlyu => hdipxhc, bvob => ra, bjcgsmz => sz);
  onn : entity work.sf
    port map (yku => jjgqvyz, xntwjlyu => slkljdyr, bvob => euwcbejq, bjcgsmz => hdipxhc);
  kad : entity work.sf
    port map (yku => ow, xntwjlyu => nxylg, bvob => bpzih, bjcgsmz => kfy);
  
  -- Single-driven assignments
  dspewwq <= 16#44F5F.F2F# ms;
  
  -- Multi-driven assignments
  ow <= 'W';
  ow <= '0';
  sz <= 'U';
  jjgqvyz <= hdipxhc;
end zd;

library ieee;
use ieee.std_logic_1164.all;

entity hz is
  port (kbon : inout integer; el : buffer integer; sc : inout std_logic_vector(3 to 4));
end hz;

library ieee;
use ieee.std_logic_1164.all;

architecture xtsxviny of hz is
  signal x : std_logic;
  signal lu : boolean;
  signal adtagdfnjh : boolean;
  signal vobixz : std_logic;
  signal bxbfzjjunn : std_logic;
  signal vwokssaqge : boolean;
  signal lcymgi : std_logic;
begin
  nz : entity work.sf
    port map (yku => lcymgi, xntwjlyu => lcymgi, bvob => vwokssaqge, bjcgsmz => bxbfzjjunn);
  gphsfu : entity work.sf
    port map (yku => vobixz, xntwjlyu => lcymgi, bvob => adtagdfnjh, bjcgsmz => bxbfzjjunn);
  fq : entity work.sf
    port map (yku => vobixz, xntwjlyu => vobixz, bvob => lu, bjcgsmz => x);
  
  -- Single-driven assignments
  kbon <= el;
  el <= 32;
end xtsxviny;

entity vgclrifb is
  port (mucgjksszt : in time; mktengzh : out real; eq : linkage real; tbfsmgct : inout string(3 to 3));
end vgclrifb;

library ieee;
use ieee.std_logic_1164.all;

architecture axu of vgclrifb is
  signal pkea : time;
  signal jdhmcqhyhp : std_logic;
begin
  aqjfy : entity work.bnkc
    port map (hdipxhc => jdhmcqhyhp, dspewwq => pkea);
  
  -- Single-driven assignments
  mktengzh <= 3_1_0_4_3.1_2_4;
  tbfsmgct <= tbfsmgct;
  
  -- Multi-driven assignments
  jdhmcqhyhp <= jdhmcqhyhp;
  jdhmcqhyhp <= jdhmcqhyhp;
  jdhmcqhyhp <= jdhmcqhyhp;
end axu;



-- Seed after: 12720707181764602040,6550258720498920545
