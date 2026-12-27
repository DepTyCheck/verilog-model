-- Seed: 12089005280121940366,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity hgweklrx is
  port (jnlcrusku : out boolean_vector(0 downto 1); kcyad : inout time; sq : in std_logic_vector(3 to 1));
end hgweklrx;

architecture x of hgweklrx is
  
begin
  -- Single-driven assignments
  kcyad <= 1 hr;
end x;

entity wg is
  port ( bqftno : inout boolean_vector(0 downto 4)
  ; slylce : buffer time_vector(3 downto 0)
  ; lzdcp : out severity_level
  ; hc : out bit_vector(3 downto 2)
  );
end wg;

library ieee;
use ieee.std_logic_1164.all;

architecture jhtapur of wg is
  signal vimb : std_logic_vector(3 to 1);
  signal waorvsq : time;
  signal rrk : std_logic_vector(3 to 1);
  signal jpnlp : time;
  signal snkceqll : boolean_vector(0 downto 1);
  signal votdbxvre : time;
  signal pqvobkuxkw : boolean_vector(0 downto 1);
  signal abezkfysap : std_logic_vector(3 to 1);
  signal g : time;
  signal qukbu : boolean_vector(0 downto 1);
begin
  bkbsjm : entity work.hgweklrx
    port map (jnlcrusku => qukbu, kcyad => g, sq => abezkfysap);
  rbexjfxh : entity work.hgweklrx
    port map (jnlcrusku => pqvobkuxkw, kcyad => votdbxvre, sq => abezkfysap);
  qusw : entity work.hgweklrx
    port map (jnlcrusku => snkceqll, kcyad => jpnlp, sq => rrk);
  kqwimt : entity work.hgweklrx
    port map (jnlcrusku => bqftno, kcyad => waorvsq, sq => vimb);
  
  -- Single-driven assignments
  slylce <= slylce;
  lzdcp <= NOTE;
  hc <= ('1', '1');
end jhtapur;



-- Seed after: 12282847987584914264,18332943743717102771
