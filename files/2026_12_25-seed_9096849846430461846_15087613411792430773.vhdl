-- Seed: 9096849846430461846,15087613411792430773

entity hksgy is
  port (znoroay : in time; x : linkage severity_level);
end hksgy;

architecture ucnjndczax of hksgy is
  
begin
  
end ucnjndczax;

entity wmf is
  port (sxkiie : buffer time);
end wmf;

architecture xrzyly of wmf is
  signal iwnfoqr : severity_level;
  signal iouzw : time;
  signal zfmgea : severity_level;
  signal t : severity_level;
  signal lt : time;
begin
  qyjlqx : entity work.hksgy
    port map (znoroay => lt, x => t);
  yffmnbewmz : entity work.hksgy
    port map (znoroay => sxkiie, x => zfmgea);
  yctnfwnwxe : entity work.hksgy
    port map (znoroay => iouzw, x => iwnfoqr);
  
  -- Single-driven assignments
  sxkiie <= lt;
  lt <= 2#00.1_1_1# fs;
end xrzyly;

library ieee;
use ieee.std_logic_1164.all;

entity ibchqgxh is
  port (sese : buffer std_logic; zfdw : buffer bit_vector(4 downto 0); ngomu : buffer integer_vector(2 to 1); ayinndw : out time_vector(4 to 3));
end ibchqgxh;

architecture scq of ibchqgxh is
  signal hw : severity_level;
  signal mnfm : severity_level;
  signal zc : time;
begin
  nq : entity work.hksgy
    port map (znoroay => zc, x => mnfm);
  qeuwzmwhe : entity work.hksgy
    port map (znoroay => zc, x => hw);
  
  -- Single-driven assignments
  ayinndw <= (others => 0 ns);
  zfdw <= ('1', '0', '0', '0', '1');
  ngomu <= ngomu;
  
  -- Multi-driven assignments
  sese <= sese;
  sese <= sese;
  sese <= 'Z';
end scq;

entity tjuxgamr is
  port (cyo : buffer real);
end tjuxgamr;

library ieee;
use ieee.std_logic_1164.all;

architecture jkafep of tjuxgamr is
  signal aqxdbj : severity_level;
  signal ifubi : severity_level;
  signal xpkodchubu : time;
  signal brv : time_vector(4 to 3);
  signal y : integer_vector(2 to 1);
  signal emhwlbom : bit_vector(4 downto 0);
  signal kbuyjvtmg : std_logic;
begin
  qfjzuncrf : entity work.ibchqgxh
    port map (sese => kbuyjvtmg, zfdw => emhwlbom, ngomu => y, ayinndw => brv);
  jqlyal : entity work.hksgy
    port map (znoroay => xpkodchubu, x => ifubi);
  tihzm : entity work.hksgy
    port map (znoroay => xpkodchubu, x => aqxdbj);
  
  -- Single-driven assignments
  cyo <= 16#F_B_3_A.638D#;
  xpkodchubu <= xpkodchubu;
end jkafep;



-- Seed after: 1171369796168670811,15087613411792430773
