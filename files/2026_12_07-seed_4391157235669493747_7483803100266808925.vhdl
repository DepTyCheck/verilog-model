-- Seed: 4391157235669493747,7483803100266808925

entity mu is
  port (hidmih : in time_vector(4 to 1); k : linkage integer_vector(2 downto 4); ybb : linkage integer);
end mu;

architecture jxa of mu is
  
begin
  
end jxa;

entity v is
  port (vwakfbfv : linkage integer; lo : inout integer_vector(0 downto 2));
end v;

architecture jwxysjyrqo of v is
  signal vfcuhqpvxm : integer;
  signal f : time_vector(4 to 1);
begin
  zmvwmnfwfn : entity work.mu
    port map (hidmih => f, k => lo, ybb => vfcuhqpvxm);
end jwxysjyrqo;

entity aiuicp is
  port (aseylbj : inout real; fvmdhxk : buffer integer; d : buffer integer; lphvhks : linkage integer);
end aiuicp;

architecture uvnnbibtlt of aiuicp is
  signal osiq : integer_vector(0 downto 2);
  signal aey : integer;
begin
  tinorox : entity work.v
    port map (vwakfbfv => aey, lo => osiq);
  
  -- Single-driven assignments
  aseylbj <= 2#1.01110#;
  fvmdhxk <= d;
  d <= d;
end uvnnbibtlt;



-- Seed after: 6323895311549525569,7483803100266808925
