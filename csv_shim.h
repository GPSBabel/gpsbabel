#ifndef CSV_SHIM_H
#define CSV_SHIM_H

#include "csv_util.h"
#include <QString>
#include <QStringList>

inline QString shim_csv_stringclean(const QString& source, const QString& to_nuke) {
    return QString::fromStdString(csv_stringclean(gb::string(source.toStdString()), gb::string(to_nuke.toStdString())));
}

inline QString shim_csv_stringclean(std::string_view source, const QString& to_nuke) {
    return QString::fromStdString(csv_stringclean(gb::string(source), gb::string(to_nuke.toStdString())));
}

inline QString shim_csv_stringtrim(const QString& string, const QString& enclosure, int strip_max) {
    return QString::fromStdString(csv_stringtrim(gb::string(string.toStdString()), gb::string(enclosure.toStdString()), strip_max));
}

inline QString shim_csv_enquote(const QString& str, const QString& enclosure) {
    return QString::fromStdString(csv_enquote(gb::string(str.toStdString()), gb::string(enclosure.toStdString())));
}

inline QString shim_csv_dequote(const QString& string, const QString& enclosure) {
    return QString::fromStdString(csv_dequote(gb::string(string.toStdString()), gb::string(enclosure.toStdString())));
}

inline QStringList shim_csv_linesplit(const QString& string, const QString& delimited_by, const QString& enclosed_in, int line_no, CsvQuoteMethod method = CsvQuoteMethod::historic, bool* delimiter_detected = nullptr) {
    auto vec = csv_linesplit(gb::string(string.toStdString()), gb::string(delimited_by.toStdString()), gb::string(enclosed_in.toStdString()), line_no, method, delimiter_detected);
    QStringList ql;
    for(const auto& s : vec) ql.append(QString::fromStdString(s));
    return ql;
}

inline void shim_human_to_dec(const QString& instr, double* outlat, double* outlon, int which) {
    human_to_dec(gb::string(instr.toStdString()), outlat, outlon, which);
}

inline QString shim_dec_to_human(const char* format, const char* dirs, double val) {
    return QString::fromStdString(dec_to_human(format, dirs, val));
}

#endif
