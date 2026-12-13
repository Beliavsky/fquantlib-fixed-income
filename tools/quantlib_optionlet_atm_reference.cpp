// QuantLib 1.44 direct OptionletStripper2 fixture. Build with a matching QuantLib library.
#include <ql/settings.hpp>
#include <ql/indexes/iborindex.hpp>
#include <ql/currencies/america.hpp>
#include <ql/termstructures/yield/discountcurve.hpp>
#include <ql/termstructures/volatility/capfloor/capfloortermvolcurve.hpp>
#include <ql/termstructures/volatility/capfloor/capfloortermvolsurface.hpp>
#include <ql/termstructures/volatility/optionlet/optionletstripper1.hpp>
#include <ql/termstructures/volatility/optionlet/optionletstripper2.hpp>
#include <ql/time/calendars/nullcalendar.hpp>
#include <ql/time/daycounters/actual365fixed.hpp>
#include <ql/time/daycounters/actual360.hpp>
#include <iomanip>
#include <iostream>

using namespace QuantLib;
int main() {
    const Date ref(15, January, 2027);
    Settings::instance().evaluationDate() = ref;
    const NullCalendar cal;
    const Actual365Fixed dc;
    const Actual360 accr;
    const std::vector<Date> nodes{ref, ref+Period(9,Months), ref+Period(18,Months), ref+Period(36,Months)};
    const std::vector<Period> tenors{Period(6,Months),Period(9,Months),Period(12,Months),
         Period(15,Months),Period(18,Months),Period(21,Months),Period(24,Months)};
    const std::vector<Period> atmTenors{tenors[1],tenors[3],tenors[6]};
    const std::vector<unsigned> counts{2,4,7};
    std::cout << std::setprecision(17) << "4 7 5 3 4\n";
    for (auto model : {ShiftedLognormal, Normal}) {
        for (bool neg : {false,true}) {
            const Real r0=neg ? -.018 : .025, r1=r0+.006, r2=r1+.005;
            const Real shift=model==ShiftedLognormal && neg ? .055 : 0.;
            const std::vector<DiscountFactor> dfs{1.,std::exp(-r0*dc.yearFraction(nodes[0],nodes[1])),
                std::exp(-r1*dc.yearFraction(nodes[0],nodes[2])),std::exp(-r2*dc.yearFraction(nodes[0],nodes[3]))};
            auto curve=Handle<YieldTermStructure>(ext::make_shared<DiscountCurve>(nodes,dfs,dc));
            auto index=ext::make_shared<IborIndex>("TEST3M",Period(3,Months),0,USDCurrency(),
                                  cal,Unadjusted,false,accr,curve);
            const Real center=r0+.007, v=model==Normal ? .009 : .28;
            const std::vector<Rate> strikes{center-.012,center-.005,center,center+.005,center+.015};
            const Matrix vol(tenors.size(),strikes.size(),v);
            auto surf=ext::make_shared<CapFloorTermVolSurface>(0,cal,Unadjusted,tenors,strikes,vol,dc);
            auto s1=ext::make_shared<OptionletStripper1>(surf,index,Null<Real>(),1.e-13,500,curve,model,shift);
            const std::vector<Volatility> atmv{1.04*v,.96*v,1.09*v};
            auto atm=ext::make_shared<CapFloorTermVolCurve>(0,cal,Unadjusted,atmTenors,atmv,dc);
            OptionletStripper2 s2(s1,Handle<CapFloorTermVolCurve>(atm));
            const auto cuts=s2.atmCapFloorStrikes(), spreads=s2.spreadsVol(), prices=s2.atmCapFloorPrices();
            std::cout << (model==Normal ? 2 : 1) << ' ' << shift << '\n';
            for (Size i=0;i<nodes.size();++i) std::cout << io::iso_date(nodes[i]) << ' ' << dfs[i] << '\n';
            for (auto k : strikes) std::cout << k << ' ';
            std::cout << '\n';
            for (Size j=0;j<counts.size();++j)
                std::cout << counts[j] << ' ' << atmv[j] << ' ' << cuts[j] << ' ' << spreads[j] << ' ' << prices[j] << '\n';
            for (Size i=0;i<tenors.size();++i) {
                const Date d=s1->optionletFixingDates()[i], pay=index->maturityDate(index->valueDate(d));
                std::cout << io::iso_date(d) << ' ' << io::iso_date(pay) << ' ' << accr.yearFraction(d,pay)
                    << ' ' << s1->atmOptionletRates()[i] << ' ' << s1->optionletFixingTimes()[i] << '\n';
                for (auto vol : s1->optionletVolatilities(i)) std::cout << vol << ' ';
                std::cout << '\n';
                auto x=s2.optionletStrikes(i), y=s2.optionletVolatilities(i);
                std::cout << x.size() << '\n';
                for (Size q=0;q<x.size();++q) std::cout << x[q] << ' ' << y[q] << '\n';
            }
        }
    }
}
