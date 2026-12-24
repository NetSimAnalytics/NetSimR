# Hosting an actuarial tool on your own server: what it changes under DORA

**In short:** a tool on your own server still belongs in your DORA
register. But its supplier never holds your data and can’t switch the
service off, which shortens the answers on location, incidents and exit.
In return, your own team has to run it.

## What DORA asks

The Digital Operational Resilience Act, [Regulation (EU)
2022/2554](https://eur-lex.europa.eu/eli/reg/2022/2554/oj/eng), has
applied since 17 January 2025. It covers insurers and reinsurers in the
European Union, except those small enough to be outside Solvency II. For
the technology they buy, it asks for:

- **a register** of the contracts for ICT services (Article 28(3))
- **certain terms in each contract**, such as where data is processed,
  security, help with incidents and how it ends (Article 30(2))
- **more where the service supports a critical or important function**:
  audit rights, service levels and a tested exit plan (Articles 28(8)
  and 30(3))

## “It runs on our server, so it’s out of scope”

Not so. The register’s own list of service types includes software
licences for programs run on your premises, and software development
(types 13 and 2 in Annex III of [Implementing Regulation (EU)
2024/2956](https://eur-lex.europa.eu/eli/reg_impl/2024/2956/oj/eng)).
Plan for an entry in the register either way.

Whether a particular contract counts, for example a one-off licence
without support, is a question for your compliance team.

## What changes with where it runs

| Question | The supplier hosts it | You host it |
|:---|:---|:---|
| Where is our data? | At the supplier and its cloud provider | On your server |
| Who else is in the chain? | The cloud provider, and perhaps others | Whoever already runs your servers |
| What if the supplier has a security incident? | Your data may be affected | The tool’s code may be affected, not data the supplier never had |
| What if the supplier closes? | The service stops, and the exit plan is needed | It keeps running, without updates |
| How do we audit it? | Reports and visits | You see the server and its logs yourself |

## What you take on

- Updates of the operating system, R and its packages
- Sign-in, access rights and logs
- Backups, and a test that they restore
- Someone to call when it doesn’t start

If nobody can do these, a well-run hosted service is the safer choice.
**An unpatched server of your own is worse than a good one run by
someone else.**

## What to ask any supplier of an actuarial tool

These apply to us as to anyone else:

1.  Does the tool work with no connection to the supplier? How was that
    checked?
2.  Do we get the source code, or access to it if you stop trading?
3.  How are updates delivered, and can we test one before using it?
4.  Which other packages does it contain, and who watches them for
    security problems?
5.  If we part ways, what do we keep, and in what format?
6.  Can someone else maintain it from the documentation?

For NetSimR’s free tools, the [IT and security fact
sheet](https://netsimr.netsimanalytics.com/articles/it-security.md)
answers the ones that apply. A [custom
tool](https://netsimr.netsimanalytics.com/articles/custom-tools.md) can
run on your own server, on each actuary’s computer, or hosted.

*General information from the texts linked above, as read in December
2026, not legal advice.*
