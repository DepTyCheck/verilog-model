-- Seed: 14629735742108491308,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity ccqasczgd is
  port (pbbx : linkage integer; ykqyzb : linkage integer_vector(0 to 2); iomr : out real_vector(3 to 1); dmbljycdox : out std_logic_vector(2 to 0));
end ccqasczgd;

architecture bc of ccqasczgd is
  
begin
  -- Single-driven assignments
  iomr <= (others => 0.0);
  
  -- Multi-driven assignments
  dmbljycdox <= dmbljycdox;
  dmbljycdox <= (others => '0');
  dmbljycdox <= dmbljycdox;
  dmbljycdox <= (others => '0');
end bc;

entity wcqo is
  port (c : out boolean_vector(1 downto 2));
end wcqo;

library ieee;
use ieee.std_logic_1164.all;

architecture z of wcqo is
  signal nsuldlt : std_logic_vector(2 to 0);
  signal nphblsnsbc : real_vector(3 to 1);
  signal dxrzgil : integer_vector(0 to 2);
  signal gxpz : integer;
  signal kqnlltrek : std_logic_vector(2 to 0);
  signal ativgtbe : real_vector(3 to 1);
  signal owvyki : integer_vector(0 to 2);
  signal mugp : integer;
begin
  defr : entity work.ccqasczgd
    port map (pbbx => mugp, ykqyzb => owvyki, iomr => ativgtbe, dmbljycdox => kqnlltrek);
  jqhadrdbko : entity work.ccqasczgd
    port map (pbbx => gxpz, ykqyzb => dxrzgil, iomr => nphblsnsbc, dmbljycdox => nsuldlt);
  
  -- Single-driven assignments
  c <= (others => TRUE);
  
  -- Multi-driven assignments
  kqnlltrek <= "";
  kqnlltrek <= nsuldlt;
end z;

entity twg is
  port (ovcxsts : out real; zs : linkage time; ilz : buffer bit; yamtd : buffer integer);
end twg;

library ieee;
use ieee.std_logic_1164.all;

architecture gtpss of twg is
  signal ianejebfi : std_logic_vector(2 to 0);
  signal inxfmm : real_vector(3 to 1);
  signal l : integer_vector(0 to 2);
  signal ukturpwab : integer;
  signal uwshubmle : real_vector(3 to 1);
  signal yeclfprdr : integer_vector(0 to 2);
  signal nmyfl : std_logic_vector(2 to 0);
  signal ag : real_vector(3 to 1);
  signal vwnj : integer_vector(0 to 2);
  signal f : integer;
begin
  ylewwxp : entity work.ccqasczgd
    port map (pbbx => f, ykqyzb => vwnj, iomr => ag, dmbljycdox => nmyfl);
  vc : entity work.ccqasczgd
    port map (pbbx => yamtd, ykqyzb => yeclfprdr, iomr => uwshubmle, dmbljycdox => nmyfl);
  ywhmqxvw : entity work.ccqasczgd
    port map (pbbx => ukturpwab, ykqyzb => l, iomr => inxfmm, dmbljycdox => ianejebfi);
  
  -- Single-driven assignments
  ovcxsts <= 2313.44400;
  ilz <= ilz;
end gtpss;



-- Seed after: 12338649709910575666,5146137579538277371
