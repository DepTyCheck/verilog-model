-- Seed: 3962456939516500046,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity fkzikaosdr is
  port (uhw : in std_logic; ylig : out bit; tkht : in time);
end fkzikaosdr;

architecture vshsh of fkzikaosdr is
  
begin
  
end vshsh;

entity fbgcrtuex is
  port (fpp : out time_vector(2 downto 1); gfqqimytm : inout real_vector(1 downto 3); slqh : buffer time);
end fbgcrtuex;

library ieee;
use ieee.std_logic_1164.all;

architecture warjvrtmny of fbgcrtuex is
  signal zlcpzlyfch : time;
  signal aanpqahesl : bit;
  signal pfg : time;
  signal qzgnk : bit;
  signal mew : bit;
  signal tlnfvyuwiv : std_logic;
  signal onsf : bit;
  signal imw : std_logic;
begin
  ktosdcvgs : entity work.fkzikaosdr
    port map (uhw => imw, ylig => onsf, tkht => slqh);
  yohhr : entity work.fkzikaosdr
    port map (uhw => tlnfvyuwiv, ylig => mew, tkht => slqh);
  jxg : entity work.fkzikaosdr
    port map (uhw => imw, ylig => qzgnk, tkht => pfg);
  tf : entity work.fkzikaosdr
    port map (uhw => imw, ylig => aanpqahesl, tkht => zlcpzlyfch);
  
  -- Single-driven assignments
  gfqqimytm <= (others => 0.0);
  fpp <= (2.3002 us, 2#0_1_1.00# fs);
  slqh <= slqh;
  
  -- Multi-driven assignments
  imw <= '-';
  imw <= imw;
  imw <= 'L';
end warjvrtmny;

library ieee;
use ieee.std_logic_1164.all;

entity odlwhmq is
  port (pnm : buffer real; zyucx : in real; dlks : buffer std_logic; kuo : in std_logic);
end odlwhmq;

library ieee;
use ieee.std_logic_1164.all;

architecture abkas of odlwhmq is
  signal dddu : bit;
  signal vskgycl : time;
  signal yltcbfntb : real_vector(1 downto 3);
  signal zl : time_vector(2 downto 1);
  signal uwuk : time;
  signal dwedktmu : bit;
  signal yhjha : std_logic;
begin
  ndhfmclmzw : entity work.fkzikaosdr
    port map (uhw => yhjha, ylig => dwedktmu, tkht => uwuk);
  n : entity work.fbgcrtuex
    port map (fpp => zl, gfqqimytm => yltcbfntb, slqh => vskgycl);
  djabvygw : entity work.fkzikaosdr
    port map (uhw => kuo, ylig => dddu, tkht => vskgycl);
  
  -- Single-driven assignments
  pnm <= zyucx;
  uwuk <= 2 ns;
end abkas;

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (vzldp : out integer_vector(4 to 3); utyedjx : out std_logic_vector(4 to 4));
end s;

library ieee;
use ieee.std_logic_1164.all;

architecture ycgpc of s is
  signal c : real;
  signal huxtuznv : std_logic;
  signal q : std_logic;
  signal dausea : real;
  signal ghtj : real;
begin
  embrd : entity work.odlwhmq
    port map (pnm => ghtj, zyucx => dausea, dlks => q, kuo => huxtuznv);
  bgc : entity work.odlwhmq
    port map (pnm => c, zyucx => dausea, dlks => huxtuznv, kuo => q);
  
  -- Single-driven assignments
  vzldp <= vzldp;
  dausea <= ghtj;
  
  -- Multi-driven assignments
  huxtuznv <= q;
  utyedjx <= (others => '1');
  utyedjx <= utyedjx;
  utyedjx <= (others => 'U');
end ycgpc;



-- Seed after: 2801991493737887570,3863183390627224675
