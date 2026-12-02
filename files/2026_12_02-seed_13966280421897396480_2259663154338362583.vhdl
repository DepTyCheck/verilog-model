-- Seed: 13966280421897396480,2259663154338362583

entity tbfrsi is
  port (xvvijl : out real; zzqttec : inout real);
end tbfrsi;

architecture v of tbfrsi is
  
begin
  -- Single-driven assignments
  zzqttec <= 16#D15D.1_F_5_5_2#;
  xvvijl <= zzqttec;
end v;

entity chazgsvtg is
  port (sogqhor : buffer bit; gzfbnn : in time; bukxjn : inout time; u : in string(2 to 5));
end chazgsvtg;

architecture qua of chazgsvtg is
  
begin
  -- Single-driven assignments
  bukxjn <= 0 hr;
  sogqhor <= sogqhor;
end qua;

entity stdwas is
  port (cdi : inout real; qrqbnp : buffer integer);
end stdwas;

architecture iscir of stdwas is
  signal db : real;
  signal snlljsvwm : real;
  signal xomgs : real;
  signal tvw : string(2 to 5);
  signal ek : time;
  signal unhpoukgw : time;
  signal g : bit;
begin
  eixfnxcau : entity work.chazgsvtg
    port map (sogqhor => g, gzfbnn => unhpoukgw, bukxjn => ek, u => tvw);
  qe : entity work.tbfrsi
    port map (xvvijl => xomgs, zzqttec => snlljsvwm);
  sf : entity work.tbfrsi
    port map (xvvijl => db, zzqttec => cdi);
  
  -- Single-driven assignments
  qrqbnp <= qrqbnp;
  tvw <= tvw;
  unhpoukgw <= 0 min;
end iscir;



-- Seed after: 4833038256556743598,2259663154338362583
