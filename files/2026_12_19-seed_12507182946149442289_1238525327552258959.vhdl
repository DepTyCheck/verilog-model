-- Seed: 12507182946149442289,1238525327552258959

entity ryfur is
  port (lps : inout boolean; hcyk : inout boolean_vector(1 to 4); j : inout integer);
end ryfur;

architecture zpaxmikjft of ryfur is
  
begin
  
end zpaxmikjft;

library ieee;
use ieee.std_logic_1164.all;

entity hgfawyf is
  port (fni : in std_logic_vector(3 downto 0));
end hgfawyf;

architecture syck of hgfawyf is
  signal gbdn : integer;
  signal tlxkgdl : boolean_vector(1 to 4);
  signal ojd : boolean;
  signal y : integer;
  signal rxurddbpw : boolean_vector(1 to 4);
  signal buarzsqusy : boolean;
  signal t : integer;
  signal bnojkjvay : boolean_vector(1 to 4);
  signal clowqxm : boolean;
  signal eqdkmuktft : integer;
  signal x : boolean_vector(1 to 4);
  signal zieulac : boolean;
begin
  snqmrl : entity work.ryfur
    port map (lps => zieulac, hcyk => x, j => eqdkmuktft);
  qcz : entity work.ryfur
    port map (lps => clowqxm, hcyk => bnojkjvay, j => t);
  si : entity work.ryfur
    port map (lps => buarzsqusy, hcyk => rxurddbpw, j => y);
  v : entity work.ryfur
    port map (lps => ojd, hcyk => tlxkgdl, j => gbdn);
end syck;

entity j is
  port (q : out bit_vector(3 downto 1));
end j;

library ieee;
use ieee.std_logic_1164.all;

architecture wy of j is
  signal tcym : std_logic_vector(3 downto 0);
  signal ibmhn : integer;
  signal mrbfq : boolean_vector(1 to 4);
  signal cdfjoakjtd : boolean;
begin
  tvj : entity work.ryfur
    port map (lps => cdfjoakjtd, hcyk => mrbfq, j => ibmhn);
  pnp : entity work.hgfawyf
    port map (fni => tcym);
  
  -- Single-driven assignments
  q <= q;
  
  -- Multi-driven assignments
  tcym <= tcym;
  tcym <= tcym;
  tcym <= "0WZ1";
end wy;



-- Seed after: 3544175954846856726,1238525327552258959
