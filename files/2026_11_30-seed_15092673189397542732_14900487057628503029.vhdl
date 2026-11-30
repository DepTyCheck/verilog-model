-- Seed: 15092673189397542732,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity vhy is
  port (su : in bit; xqbgj : in real; cjmsshpqbc : out real; ghuatsxv : inout std_logic);
end vhy;

architecture ltfdanqy of vhy is
  
begin
  -- Single-driven assignments
  cjmsshpqbc <= 8#5_1_0_7_6.2_7_1_5#;
end ltfdanqy;

library ieee;
use ieee.std_logic_1164.all;

entity ryf is
  port (ajwztmzt : inout real; rnwgvdi : inout bit; vwvn : buffer integer; dmqwvciyn : out std_logic_vector(0 to 3));
end ryf;

library ieee;
use ieee.std_logic_1164.all;

architecture vapebpmf of ryf is
  signal vxhsnc : std_logic;
  signal tsggbjm : bit;
  signal nbqc : std_logic;
  signal xeqygfi : real;
  signal imc : real;
  signal glsydoafyp : bit;
begin
  cmbf : entity work.vhy
    port map (su => glsydoafyp, xqbgj => imc, cjmsshpqbc => xeqygfi, ghuatsxv => nbqc);
  lod : entity work.vhy
    port map (su => tsggbjm, xqbgj => xeqygfi, cjmsshpqbc => ajwztmzt, ghuatsxv => nbqc);
  j : entity work.vhy
    port map (su => rnwgvdi, xqbgj => ajwztmzt, cjmsshpqbc => imc, ghuatsxv => vxhsnc);
  
  -- Single-driven assignments
  vwvn <= vwvn;
  tsggbjm <= '0';
  rnwgvdi <= rnwgvdi;
  
  -- Multi-driven assignments
  dmqwvciyn <= "HXUU";
end vapebpmf;

entity ov is
  port (azpzb : in time);
end ov;

library ieee;
use ieee.std_logic_1164.all;

architecture orna of ov is
  signal rjj : std_logic;
  signal smttbzpev : real;
  signal wygumlilkz : real;
  signal dsyunkb : bit;
  signal jncqt : std_logic;
  signal xx : real;
  signal skrkjxupqq : bit;
  signal bqqsptg : std_logic;
  signal cyakhar : real;
  signal f : real;
  signal sotscgjf : bit;
  signal fya : std_logic_vector(0 to 3);
  signal wqbjiv : integer;
  signal bhimwb : bit;
  signal ub : real;
begin
  mjbwqwlpi : entity work.ryf
    port map (ajwztmzt => ub, rnwgvdi => bhimwb, vwvn => wqbjiv, dmqwvciyn => fya);
  ezbbsik : entity work.vhy
    port map (su => sotscgjf, xqbgj => f, cjmsshpqbc => cyakhar, ghuatsxv => bqqsptg);
  z : entity work.vhy
    port map (su => skrkjxupqq, xqbgj => ub, cjmsshpqbc => xx, ghuatsxv => jncqt);
  hmsoqm : entity work.vhy
    port map (su => dsyunkb, xqbgj => wygumlilkz, cjmsshpqbc => smttbzpev, ghuatsxv => rjj);
  
  -- Single-driven assignments
  sotscgjf <= bhimwb;
  
  -- Multi-driven assignments
  fya <= "1LXW";
  bqqsptg <= bqqsptg;
  bqqsptg <= '-';
  rjj <= bqqsptg;
end orna;



-- Seed after: 6450749188538497870,14900487057628503029
